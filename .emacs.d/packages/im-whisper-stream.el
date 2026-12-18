;;; im-whisper-stream.el --- Background Whisper dictation -*- lexical-binding: t; -*-

;;; Commentary:

;; Completely vibe coded.

;; Basically a faster version of whisper.el for long recordings (10+
;; seconds).  It simply tries to transcribe chunks instead of waiting
;; the whole speech but to not loose the accuracy it also feeds the
;; already transcribed text as input and also does some more tricks
;; like starting the new chunk from a few moments earlier (already
;; transcribed part) and runs a basic merging algorithm on those
;; chunks to get the full text.  Still outputs everything after the
;; recording is done but instead of waiting for example 10 seconds for
;; a really long speech to appear, you simply wait 1-2 seconds because
;; most of it already transcribed while you are speaking.
;;
;; * LLM extras
;;
;; Use `whisper-run' to install whisper.cpp and the desired model first.
;; We reuse whisper.el's command builders and local server, but handle the
;; queue and final insertion here instead of inserting each chunk separately.
;;
;; FFmpeg writes 16 kHz mono PCM to a private temporary directory and
;; reports the RMS of each 100 ms frame via astats.  Emacs queues
;; ranges of that file at pauses.  One asynchronous curl (local
;; whisper-server) or whisper-cli request at a time keeps the model
;; context in order.  The worker replays 3 seconds across boundaries
;; to revise punctuation.  Stop drains the queue, inserts once at the
;; saved marker and removes the temporary audio.  No helper
;; interpreter or Lisp threads needed.
;;
;; ---
;;
;; Optional Vulkan build (from the whisper.cpp source root, with Vulkan
;; drivers, headers, glslc and SPIRV-Headers available):
;;
;;   cmake -S . -B build-vulkan -DCMAKE_BUILD_TYPE=Release -DGGML_VULKAN=ON
;;   cmake --build build-vulkan --target whisper-cli whisper-server --parallel
;;
;; whisper.el looks in build/bin/.  For a side-by-side build, keep the
;; Vulkan libraries in place and link the executables there.  From the
;; source root, once after building the stock CPU version:
;;
;;   for bin in whisper-cli whisper-server; do
;;     mv -n "build/bin/$bin" "build/bin/$bin.cpu" &&
;;       ln -s "../../build-vulkan/bin/$bin" "build/bin/$bin"
;;   done
;;
;; Rebuilding the CPU targets can replace the links.

;;; Code:

(require 'cl-lib)
(require 'bindat)
(require 'seq)
(require 'subr-x)
(require 'whisper)

(defvar im-whisper-stream-model nil
  "Installed model for streaming only, or nil to inherit `whisper-model'.")

(defvar im-whisper-stream-initial-prompt nil
  "Vocabulary hint before the recent transcript on each chunk, or nil.")

(defvar im-whisper-stream-silence-rms 0.006
  "Normalized RMS below which the microphone frame counts as quiet.")

(defvar im-whisper-stream-log-transcripts nil
  "If non-nil, log decoded speech and boundary edits in *whisper-stream-log*.
The log is cleared when starting the next recording.")

(defvar im-whisper-stream-use-server t
  "Reuse whisper.el's loopback server for dictation when available.
Set to nil to run whisper-cli separately for each chunk instead.")

(cl-defstruct (im-whisper-stream-session (:conc-name im-ws-))
  ;; Recording lifetime; the shared server outlives the session.
  capture worker target dir pcm wav (started (float-time)) stopped
  port cli-command language translate hint threshold
  ;; Capture state: frame offsets in the raw PCM file, levels in dBFS.
  (partial "") pending (frame 0) (cut 0) begin voiced (levels (make-vector 20 0))
  ;; FIFO of (begin end queued-time); results are newest first.
  queue (count 0) replay results)

(defvar im-whisper-stream--session nil)
(defvar im-whisper-stream--server nil)

(defun im-whisper-stream--show-transcript (text)
  (with-output-to-temp-buffer "*whisper-dictation*" (princ text)))

(defun im-whisper-stream--insert (marker text)
  (with-current-buffer (marker-buffer marker)
    (save-excursion
      (save-restriction
        (widen)
        (goto-char marker)
        (atomic-change-group
          (unless (or (bobp) (memq (char-before) '(?\s ?\t ?\n)))
            (insert " "))
          (insert text))))))

(defun im-whisper-stream--log (fmt &rest args)
  (with-current-buffer (get-buffer-create "*whisper-stream-log*")
    (let ((inhibit-read-only t))
      (save-excursion
        (goto-char (point-max))
        (insert (apply #'format fmt args) "\n")))))

(defun im-whisper-stream--process (name command filter sentinel)
  "Run COMMAND with separate diagnostics, without Emacs's stderr exit notices."
  (make-process :name name :command command :filter filter :sentinel sentinel
                :connection-type 'pipe :coding 'utf-8-unix :noquery t
                :stderr (make-pipe-process :name (concat name "-stderr")
                                           :buffer "*whisper-stream-log*"
                                           :noquery t :sentinel #'ignore)))

(defun im-whisper-stream--cleanup ()
  ;; Invalidate callbacks before deleting processes: this may run sentinels.
  (when-let* ((s im-whisper-stream--session))
    (setq im-whisper-stream--session nil)
    (dolist (proc (list (im-ws-capture s) (im-ws-worker s)))
      (when (process-live-p proc) (delete-process proc)))
    (when-let* ((buffer (marker-buffer (im-ws-target s))))
      (with-current-buffer buffer
        (remove-hook 'kill-buffer-hook #'im-whisper-stream--stop t)))
    (set-marker (im-ws-target s) nil)
    (delete-directory (im-ws-dir s) t)))

(add-hook 'kill-emacs-hook #'im-whisper-stream--cleanup)

(defun im-whisper-stream--finish (s &optional failure)
  (let ((text (string-join (reverse (im-ws-results s)) " "))
        (target (im-ws-target s)))
    (unwind-protect
        (progn
          (when (im-ws-stopped s)
            (im-whisper-stream--log "Recorded %.2fs; after stop: %.2fs"
                                    (- (im-ws-stopped s) (im-ws-started s))
                                    (- (float-time) (im-ws-stopped s))))
          (cond
           (failure
            (unless (string-empty-p text) (im-whisper-stream--show-transcript text))
            (im-whisper-stream--log "%s" failure)
            (message "Whisper: %s; see *whisper-stream-log*" failure))
           ((string-empty-p text) (message "Whisper dictation: no speech recognized"))
           ((not (marker-buffer target)) (im-whisper-stream--show-transcript text))
           (t (condition-case err
                  (progn (im-whisper-stream--insert target text)
                         (message "Whisper dictation finished"))
                (error (im-whisper-stream--show-transcript text)
                       (message "Whisper saved to *whisper-dictation*: %s"
                                (error-message-string err)))))))
      (im-whisper-stream--cleanup))))

(defmacro im-whisper-stream--with-session (s &rest body)
  "Ignore stale callbacks and clean up S if an asynchronous operation fails."
  (declare (indent 1))
  `(when (eq ,s im-whisper-stream--session)
     (condition-case err (progn ,@body)
       (error (im-whisper-stream--finish ,s (error-message-string err))))))

(defun im-whisper-stream--stop ()
  (when-let* ((s im-whisper-stream--session))
    (if (or (im-ws-stopped s) (not (process-live-p (im-ws-capture s))))
        (message "Whisper dictation: still finishing…")
      (setf (im-ws-stopped s) (float-time))
      ;; FFmpeg flushes its last frame.  Only its sentinel can mark EOF.
      (interrupt-process (im-ws-capture s))
      (message "Whisper dictation: finishing…"))))

;;; Capture.  All offsets are exclusive-end frame counts, not wall time.

(defconst im-whisper-stream--overlap 30 "Number of 100 ms frames to replay.")
(defconst im-whisper-stream--max-gap 24
  "Extra pause frames to replay, besides 300 ms retained on either side.")

(defconst im-whisper-stream--audio-filter
  (concat "aformat=sample_fmts=s16:sample_rates=16000:channel_layouts=mono,"
          "asetnsamples=n=1600:p=1,"
          "astats=metadata=1:reset=1:measure_perchannel=none:measure_overall=RMS_level,"
          "ametadata=print:key=lavfi.astats.Overall.RMS_level:file=-:direct=1"))

(defun im-whisper-stream--enqueue (s end)
  (setf (im-ws-queue s) (nconc (im-ws-queue s)
                               (list (list (im-ws-begin s) end (float-time))))
        (im-ws-cut s) end
        (im-ws-begin s) nil))

(defun im-whisper-stream--frame (s db)
  "Account for one 100 ms frame at DB dBFS.  Retain 300 ms around speech."
  (let ((n (cl-incf (im-ws-frame s))))
    (aset (im-ws-levels s) (% n 20) db)
    (when (> db (im-ws-threshold s))
      (setf (im-ws-voiced s) n)
      (unless (im-ws-begin s)
        (setf (im-ws-begin s) (max (im-ws-cut s) (- n 4)))))
    (when (im-ws-begin s)
      (let ((size (- n (im-ws-begin s))) (quiet (- n (im-ws-voiced s))))
        (cond
         ((and (>= size 60) (>= quiet (if (>= size 120) 6 9)))
          (im-whisper-stream--enqueue s (+ (im-ws-voiced s) 3)))
         ((>= size 180)
          ;; At 18 s, cut after the quietest of the last 20 frames.  Break
          ;; ties in favor of the latest frame and carry the rest forward.
          (let ((cut n))
            (dotimes (i 20)
              (when (< (aref (im-ws-levels s) (% (- n i) 20))
                       (aref (im-ws-levels s) (% cut 20)))
                (setq cut (- n i))))
            (im-whisper-stream--enqueue s cut)
            (when (< cut (im-ws-voiced s)) (setf (im-ws-begin s) cut)))))))))

(defun im-whisper-stream--levels (s data)
  ;; Process filters need not receive whole lines.  FFmpeg emits metadata
  ;; just before writing PCM, so wait one frame before using that offset.
  (let ((lines (split-string (concat (im-ws-partial s) data) "\n")))
    (setf (im-ws-partial s) (car (last lines)))
    (dolist (line (butlast lines))
      (when (string-match "^lavfi\\.astats\\.Overall\\.RMS_level=\\(.+\\)" line)
        (let ((level (match-string 1 line)))
          (when (im-ws-pending s) (im-whisper-stream--frame s (im-ws-pending s)))
          (setf (im-ws-pending s) (if (equal level "-inf") -1.0e+INF
                                    (string-to-number level))))))))

(defun im-whisper-stream--capture-ended (s proc)
  (unless (or (zerop (process-exit-status proc))
              (and (im-ws-stopped s)
                   (= (process-exit-status proc) (if (eq (process-status proc) 'signal) 2 255))))
    (error "FFmpeg exited with status %d" (process-exit-status proc)))
  (when (im-ws-pending s) (im-whisper-stream--frame s (im-ws-pending s)))
  (when (im-ws-begin s)
    (im-whisper-stream--enqueue s (min (im-ws-frame s) (+ (im-ws-voiced s) 3))))
  (setf (im-ws-capture s) nil)
  (im-whisper-stream--pump s))

;;; Overlap reconciliation

(defun im-whisper-stream--normalize (word)
  (downcase (replace-regexp-in-string "[^[:alnum:]_]" "" word)))

(defun im-whisper-stream--alignment (old new)
  "Return (END . CORRECT) for a unique overlap, preferring exact matches."
  (let ((left (mapcar #'im-whisper-stream--normalize (last old 16)))
        (right (mapcar #'im-whisper-stream--normalize (seq-take new 16)))
        exact corrections)
    ;; Replay may start mid-word.  Skip up to two unreliable leading words.
    (dotimes (start 3)
      (cl-loop for end from (+ start 2) to (min (+ start (length left)) (length right))
               for match = (seq-subseq right start end)
               for tail = (last left (length match))
               for anchor = (butlast match)
               do (cond
                   ((equal match tail)
                    (when (>= (length (delete-dups (remove "" match))) 2)
                      (cl-pushnew end exact)))
                   ((and (>= (length anchor) 3) (equal anchor (butlast tail))
                         (not (member "" anchor)) (>= (length (delete-dups anchor)) 3))
                    (let ((a (car (last tail))) (b (car (last match))))
                      (when (and (>= (min (length a) (length b)) 3)
                                 (>= (max (length a) (length b)) 4)
                                 (= (string-distance a b) 1))
                        (cl-pushnew end corrections)))))))
    (let ((ends (or exact corrections)))
      (when (and (length= ends 1) (< (car ends) (length new)))
        (cons (car ends) (null exact))))))

(defun im-whisper-stream--merge (previous current)
  "Return (REVISED . FRESH) or nil if we should retry without the replay."
  (let* ((old (split-string previous)) (new (split-string current))
         (join (im-whisper-stream--alignment old new)))
    (when join
      (let* ((rest (nthcdr (car join) new))
             (before (car (last old))) (after (nth (1- (car join)) new))
             (punct "[.,!?;:…]+")
             (stem (string-trim-right before punct))
             (replacement (string-trim-right after punct))
             (suffix (substring after (length replacement)))
             (original (substring before (length stem))))
        (when (or (not (cdr join))
                  (and (string-match-p "\\`[[:alpha:]]+\\'" stem)
                       (string-match-p "\\`[[:alpha:]]+\\'" replacement)))
          (when (cdr join)
            (when im-whisper-stream-log-transcripts
              (im-whisper-stream--log "  Terminal correction: %s -> %s" stem replacement))
            (setq stem replacement))
          ;; Missing punctuation only overrides a period before lowercase.
          (when (and (string-empty-p suffix)
                     (not (and (equal original ".")
                               (let ((case-fold-search nil))
                                 (string-match-p "\\`[[:lower:]]" (car rest))))))
            (setq suffix original))
          (setcar (last old) (concat stem suffix))
          (when im-whisper-stream-log-transcripts
            (im-whisper-stream--log "  Boundary: %s -> %s | %s"
                                    before (car (last old)) (car rest)))
          (cons (string-join old " ") (string-join rest " ")))))))

(defun im-whisper-stream--prompt (s replay)
  (let* ((results (im-ws-results s))
         (words (split-string (or (car results) ""))))
    (when replay
      ;; Estimate words in the replay from the last chunk's speaking rate.
      (let* ((duration (- (cdr replay) (car replay)))
             (skip (+ 2 (ceiling (* im-whisper-stream--overlap (length words)) duration))))
        (setq words (append (split-string (or (cadr results) ""))
                            (butlast words skip)))))
    (string-trim (concat (im-ws-hint s) " " (string-join (last words 35) " ")))))

;;; One asynchronous request at a time; the queue contains file offsets only.

(defun im-whisper-stream--write-wav (s begin end replay)
  "Copy fresh audio and optional REPLAY to the session's single WAV file."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (cl-flet ((copy-frames (from to)
                (let ((size (* 3200 (- to from)))) ; 1600 signed 16-bit samples
                  (unless (= size (cadr (insert-file-contents-literally
                                         (im-ws-pcm s) nil (* 3200 from) (* 3200 to))))
                    (error "Incomplete audio from FFmpeg"))
                  (goto-char (point-max))))
              (le32 (n) (bindat-pack (bindat-type uint 32 t) n)))
      (when replay
        (let ((cut (cdr replay)))
          (copy-frames (max (car replay) (- cut im-whisper-stream--overlap)) cut)
          ;; Both chunks already have 300 ms of silence at a pause split.
          (setq begin (max cut (- begin im-whisper-stream--max-gap)))))
      (copy-frames begin end)
      (let ((size (buffer-size)) (coding-system-for-write 'no-conversion))
        (goto-char (point-min))
        ;; PCM, mono, 16 kHz, 32000 bytes/s, two bytes per 16-bit sample.
        (insert "RIFF" (le32 (+ 36 size)) "WAVEfmt " (le32 16)
                (unibyte-string 1 0 1 0) (le32 16000) (le32 32000)
                (unibyte-string 2 0 16 0) "data" (le32 size))
        (write-region nil nil (im-ws-wav s) nil 'silent)))))

(defun im-whisper-stream--command (s prompt)
  (if (im-ws-port s)
      (list "curl" "-q" "--silent" "--show-error" "--fail" "--noproxy" "*"
            "--max-time" "60" "-F" "file=@chunk.wav" "-F" "response_format=json"
            "-F" "beam_size=5" "--form-string" (concat "language=" (im-ws-language s))
            "--form-string" (if (im-ws-translate s) "translate=true" "translate=false")
            "--form-string" (concat "prompt=" prompt)
            (format "http://127.0.0.1:%s/inference" (im-ws-port s)))
    (append (im-ws-cli-command s) '("--no-prints")
            (unless (string-empty-p prompt) (list "--prompt" prompt)))))

(defun im-whisper-stream--clean (text)
  (string-join (seq-remove (lambda (line)
                             (member (downcase line) '("" "[blank_audio]" "[silence]" "(silence)")))
                           (mapcar #'string-trim (split-string text "\n"))) " "))

(defun im-whisper-stream--response (s proc output)
  "Return transcript text, including an empty transcript, or nil on failure."
  (when (and (eq (process-status proc) 'exit) (zerop (process-exit-status proc)))
    (let ((text (if (im-ws-port s)
                    (ignore-errors (gethash "text" (json-parse-string output)))
                  output)))
      (when (stringp text) (im-whisper-stream--clean text)))))

(defun im-whisper-stream--request (s prompt callback)
  "Decode the current WAV, retrying locally if the server fails."
  (let ((default-directory (im-ws-dir s)) (output ""))
    (setf (im-ws-worker s)
          (im-whisper-stream--process
           "whisper-chunk" (im-whisper-stream--command s prompt)
           (lambda (_proc data) (setq output (concat output data)))
           (lambda (proc _event)
             (when (memq (process-status proc) '(exit signal failed))
               (im-whisper-stream--with-session s
                 (let ((text (im-whisper-stream--response s proc output)))
                   (cond
                    (text (funcall callback text))
                    ((im-ws-port s)
                     (im-whisper-stream--log "Server unavailable; switching to whisper-cli")
                     (setf (im-ws-port s) nil)
                     (im-whisper-stream--request s prompt callback))
                    (t (error "whisper-cli failed (%d)" (process-exit-status proc))))))))))))

(defun im-whisper-stream--decode (s chunk started replay)
  (pcase-let ((`(,begin ,end ,queued) chunk))
    (when (and replay im-whisper-stream-log-transcripts)
      (im-whisper-stream--log "Chunk %d (extra pause: %.2fs)"
                              (1+ (im-ws-count s))
                              (/ (min im-whisper-stream--max-gap (- begin (cdr replay))) 10.0)))
    (im-whisper-stream--write-wav s begin end replay)
    (im-whisper-stream--request
     s (im-whisper-stream--prompt s replay)
     (lambda (text)
       (when im-whisper-stream-log-transcripts
         (im-whisper-stream--log "  %s before merge: %s" (if replay "Replay" "Fresh") text))
       (let ((merged (and replay (im-whisper-stream--merge (car (im-ws-results s)) text))))
         (if (and replay (not merged))
             (progn
               (im-whisper-stream--log "Uncertain overlap; retrying only fresh audio")
               (im-whisper-stream--decode s chunk started nil))
           (when merged
             (setcar (im-ws-results s) (car merged))
             (setq text (cdr merged)))
           (unless (string-empty-p text) (push text (im-ws-results s)))
           (setf (im-ws-replay s) (unless (string-empty-p text) (cons begin end))
                 (im-ws-worker s) nil)
           (im-whisper-stream--log
            (concat "Chunk %d (%s): %.2fs audio, queued at +%.2fs, "
                    "waited %.2fs, processed in %.2fs")
            (cl-incf (im-ws-count s)) (if (im-ws-port s) "server" "cli")
            (/ (- end begin) 10.0) (- queued (im-ws-started s))
            (- started queued) (- (float-time) started))
           (im-whisper-stream--pump s)))))))

(defun im-whisper-stream--pump (s)
  ;; An exited process is still busy until its sentinel consumes its output.
  (unless (im-ws-worker s)
    (cond
     ((im-ws-queue s)
      (im-whisper-stream--decode s (pop (im-ws-queue s)) (float-time) (im-ws-replay s)))
     ((not (im-ws-capture s)) (im-whisper-stream--finish s)))))

(defun im-whisper-stream--server-port (model)
  "Return the port for a local server running MODEL, or nil for CLI."
  (when (and im-whisper-stream-use-server
             (fboundp 'whisper--ensure-server)
             (fboundp 'whisper--server-host)
             (equal (whisper--server-host) "127.0.0.1")
             (file-executable-p (whisper--find-whispercpp-server))
             (executable-find "curl"))
    (condition-case err
        (progn
          (unless (process-live-p whisper--server-process)
            (message "Whisper dictation: loading model before recording…"))
          (whisper--ensure-server)
          ;; A running server may predate a change to `whisper-model'.
          (let ((command (process-command whisper--server-process)))
            (when (and (member model command)
                       (member "127.0.0.1" command))
              (cadr (member "--port" command)))))
      (error
       (message "Whisper server unavailable, using CLI: %s" (error-message-string err))
       nil))))

(defun im-whisper-stream--model-port (model)
  "Keep a model override separate from whisper.el's regular local server."
  (when (and (process-live-p im-whisper-stream--server)
             (not (and im-whisper-stream-model im-whisper-stream-use-server
                       (member model (process-command im-whisper-stream--server)))))
    (delete-process im-whisper-stream--server))
  (if (not im-whisper-stream-model)
      (im-whisper-stream--server-port model)
    (when (and im-whisper-stream-use-server (fboundp 'whisper--server-port))
      (let* ((port (1+ (whisper--server-port)))
             (whisper-server-baseurl (format "http://127.0.0.1:%d" port))
             (whisper--server-process im-whisper-stream--server)
             (active-port (im-whisper-stream--server-port model)))
        (setq im-whisper-stream--server whisper--server-process)
        (when (process-live-p im-whisper-stream--server)
          (set-process-query-on-exit-flag im-whisper-stream--server nil))
        active-port))))

(defun im-whisper-stream--capture-command (pcm)
  "Use whisper.el's microphone command, adding frame analysis before PCM."
  (let* ((whisper--ffmpeg-input-file nil) ; Never reuse a previous file request.
         (whisper-recording-timeout nil) ; Streaming runs until explicitly stopped.
         (whisper--ffmpeg-input-device
          (or whisper--ffmpeg-input-device
              (pcase whisper--ffmpeg-input-format
                ((or "pulse" "alsa") "default")
                ("avfoundation" ":0"))))
         (cmd (whisper--record-command pcm)))
    `(,(car cmd) "-hide_banner" "-loglevel" "error" "-nostdin"
      ,@(butlast (cdr cmd)) "-af" ,im-whisper-stream--audio-filter
      "-flush_packets" "1" "-f" "s16le" ,pcm)))

(defun im-whisper-stream--start ()
  (barf-if-buffer-read-only)
  (let* ((whisper-model (or im-whisper-stream-model whisper-model))
         (model (whisper--model-file whisper-quantize)))
    ;; whisper.el's asynchronous installer also starts a regular recording.
    ;; Keep setup explicit, especially when using a streaming-only override.
    (unless (and (file-executable-p (whisper--find-whispercpp-main))
                 (file-readable-p model))
      (user-error "Run M-x whisper-run first with whisper-model set to %S" whisper-model))
    (im-whisper-stream--record model)))

(defun im-whisper-stream--record (model)
  (let* ((default-directory temporary-file-directory)
         (port (im-whisper-stream--model-port model))
         ;; Snapshot the CLI fallback while the model override is in scope.
         (whisper-show-progress-in-mode-line nil)
         (s (make-im-whisper-stream-session
             :target (copy-marker (point) t) :port port
             :cli-command (whisper-command "chunk.wav")
             :language whisper-language :translate whisper-translate
             :hint (string-trim (or im-whisper-stream-initial-prompt ""))
             :threshold (* 20 (log im-whisper-stream-silence-rms 10))
             :dir (file-name-as-directory (make-temp-file "emacs-whisper-" t)))))
    (setq im-whisper-stream--session s)
    (im-whisper-stream--with-session s
      (with-current-buffer (get-buffer-create "*whisper-stream-log*") (erase-buffer))
      (im-whisper-stream--log "Model: %s" (file-name-nondirectory model))
      (setf (im-ws-pcm s) (expand-file-name "capture.pcm" (im-ws-dir s))
            (im-ws-wav s) (expand-file-name "chunk.wav" (im-ws-dir s))
            (im-ws-capture s)
            (im-whisper-stream--process
             "whisper-capture" (im-whisper-stream--capture-command (im-ws-pcm s))
             (lambda (_proc data)
               (im-whisper-stream--with-session s
                 (im-whisper-stream--levels s data)
                 (im-whisper-stream--pump s)))
             (lambda (proc _event)
               (when (memq (process-status proc) '(exit signal failed))
                 (im-whisper-stream--with-session s
                   (im-whisper-stream--capture-ended s proc))))))
      (add-hook 'kill-buffer-hook #'im-whisper-stream--stop nil t)
      (message "Whisper dictation: recording (toggle again to finish)"))))

;;;###autoload
(defun im-whisper-stream-toggle ()
  "Stop either active recorder, or start background dictation."
  (interactive)
  (cond
   (im-whisper-stream--session (im-whisper-stream--stop))
   ((whisper-recording-p) (whisper-run))
   (t (im-whisper-stream--start))))

(defun im-whisper-stream--around-whisper-run (run &optional arg)
  "Let plain `whisper-run' finish streaming, leaving file requests alone."
  (if (and (null arg) im-whisper-stream--session)
      (im-whisper-stream-toggle)
    (funcall run arg)))

(advice-add 'whisper-run :around #'im-whisper-stream--around-whisper-run)

(provide 'im-whisper-stream)
;;; im-whisper-stream.el ends here
