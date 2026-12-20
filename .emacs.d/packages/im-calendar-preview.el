;;; im-calendar-preview.el --- Day's entries beside the calendar -*- lexical-binding: t; -*-

;;; Commentary:
;; Enable `im-calendar-preview-mode' in `calendar-mode-hook'.  The preview
;; uses the existing calendar rows, leaving the grid and point untouched.

;;; Code:

(require 'calendar)
(require 'cl-lib)
(require 'diary-lib)
(eval-when-compile (require 'org-agenda))
(require 'seq)
(require 'subr-x)

(declare-function org-agenda-files "org")
(declare-function org-compile-prefix-format "org-agenda")
(declare-function org-agenda-get-day-entries "org-agenda")
(declare-function org-link-display-format "ol")

(defgroup im-calendar-preview nil
  "Day preview in Calendar."
  :group 'calendar)

(defcustom im-calendar-preview-sources '(diary org)
  "Sources to show, in order.  Toggle commands override this per calendar."
  :type '(set (const diary) (const org)))

(defcustom im-calendar-preview-delay 0.05
  "Idle seconds before looking up an uncached date."
  :type 'number)

(defface im-calendar-preview-date
  '((t :inherit font-lock-function-name-face :weight bold))
  "Selected date in the preview.")

(defface im-calendar-preview-time
  '((t :inherit font-lock-type-face :weight bold))
  "Times and time ranges in the preview.")

(defface im-calendar-preview-diary
  '((t :inherit font-lock-constant-face))
  "Marker for diary entries.")

(defface im-calendar-preview-org
  '((t :inherit font-lock-keyword-face))
  "Marker for Org entries.")

(defvar im-calendar-preview-mode)
(defvar-local im-calendar-preview--cache nil)
(defvar-local im-calendar-preview--timer nil)
(defvar-local im-calendar-preview--state nil)

(defun im-calendar-preview--diary (date)
  "Return the first line of each diary entry for DATE, including #includes."
  (when (file-readable-p diary-file)
    (let ((diary-list-include-blanks nil)
          (org-disable-agenda-to-diary t))
      (cl-loop for (_ text) in (diary-list-entries date 1 t)
               collect (substring text 0 (string-search "\n" text))))))

(defun im-calendar-preview--org (date)
  "Collect Org entries for DATE without building or changing an agenda view."
  (require 'org-agenda)
  ;; Org's formatter normally stores its compiled prefix and markers globally.
  (let ((org-agenda-files (if (listp org-agenda-files)
                              (seq-remove #'file-remote-p org-agenda-files)
                            org-agenda-files))
        (org-agenda-prefix-format "%?t ")
        (org-agenda-time-grid '(nil nil "" ""))
        org-prefix-format-compiled org-prefix-has-time org-prefix-has-tag
        org-prefix-category-length org-prefix-category-max-length
        org-prefix-has-effort org-prefix-has-breadcrumbs
        org-agenda-markers org-agenda-buffer org-agenda-current-date
        org-agenda-contributing-files entries)
    (org-compile-prefix-format 'agenda)
    (dolist (file (org-agenda-files t))
      ;; Yield between files rather than finish a scan for a day being skipped.
      (when (input-pending-p) (throw 'im-calendar-preview--interrupted :interrupted))
      (when (and (not (file-remote-p file)) (file-readable-p file))
        (dolist (entry (org-agenda-get-day-entries file date))
          (push (org-link-display-format entry) entries))))
    (nreverse entries)))

(defun im-calendar-preview--clean (item)
  "Return a plain, single-line ITEM or nil for blank entries."
  (let ((text (string-clean-whitespace (substring-no-properties item))))
    (unless (string-empty-p text) text)))

(defun im-calendar-preview--items (source date)
  "Cache plain strings, including empty results, by SOURCE and DATE."
  (let* ((key (cons source date))
         (hit (assoc key im-calendar-preview--cache)))
    (if hit (cdr hit)
      (condition-case err
          (let* ((raw (pcase source
                        ('diary (im-calendar-preview--diary date))
                        ('org (im-calendar-preview--org date))))
                 (items (delq nil (mapcar #'im-calendar-preview--clean raw))))
            (setq im-calendar-preview--cache
                  (ntake 64 (cons (cons key items) im-calendar-preview--cache)))
            items)
        (error (list (format "%s: %s" source (error-message-string err))))))))

(defun im-calendar-preview--overlays ()
  "Find preview rows in display order, even after buffer locals were reset."
  (sort (seq-filter (lambda (ov) (overlay-get ov 'im-calendar-preview))
                    (overlays-in (point-min) (point-max)))
        :key #'overlay-end))

(defun im-calendar-preview--cancel ()
  "Invalidate pending work without blanking the displayed preview."
  (when im-calendar-preview--timer
    (cancel-timer im-calendar-preview--timer)
    (setq im-calendar-preview--timer nil))
  (setq im-calendar-preview--state nil))

(defun im-calendar-preview--clear ()
  "Cancel pending work and remove preview text."
  (im-calendar-preview--cancel)
  (remove-overlays nil nil 'im-calendar-preview t))

(defconst im-calendar-preview--time-regexp
  (rx-let ((clock (seq (repeat 1 2 digit) ":" (= 2 digit)
                       (opt (opt space) (or "am" "pm")))))
    (rx string-start (group clock (opt (* space) (any "–-") (* space) clock))
        (or space string-end))))

(defun im-calendar-preview--entry (source text)
  "Split TEXT from SOURCE into a marker, optional time and title."
  (let ((marker (if (eq source 'diary)
                    (propertize "●" 'face 'im-calendar-preview-diary)
                  (propertize "◆" 'face 'im-calendar-preview-org))))
    (if (string-match im-calendar-preview--time-regexp text)
        (list marker (propertize (match-string 1 text) 'face 'im-calendar-preview-time)
              (substring text (match-end 0)))
      (list marker "" text))))

(defun im-calendar-preview--heading (date count width)
  "Format DATE and an item COUNT when it fits within WIDTH."
  (let* ((day (format "%s, %d %s" (calendar-day-name date t) (cadr date)
                      (calendar-month-name (car date) t)))
         (summary (format "  ·  %d %s" count (if (= count 1) "item" "items"))))
    (concat (propertize day 'face 'im-calendar-preview-date)
            (when (<= (+ (string-width day) (string-width summary)) width)
              (propertize summary 'face 'shadow)))))

(defun im-calendar-preview--lines (date items rows width)
  "Format DATE and ITEMS for ROWS calendar lines of WIDTH columns."
  (let* ((count (length items))
         (lines (list (im-calendar-preview--heading date count width)))
         ;; Reserve the last row for the overflow count only when needed.
         (shown (if (< count rows) items (take (- rows 2) items)))
         (hidden (- count (length shown)))
         (time-width (cl-loop for entry in shown maximize (string-width (cadr entry))))
         ;; Allow three columns for the marker, two for spacing and twelve for text.
         (align (and time-width (> time-width 0) (>= width (+ time-width 17)))))
    (pcase-dolist (`(,marker ,time ,title) shown)
      (push (concat marker "  "
                    (cond (align (string-pad time (+ time-width 2)))
                          ((not (string-empty-p time)) (concat time " ")))
                    title)
            lines))
    (when (> rows 1)
      (cond ((null items) (push (propertize "No entries" 'face 'shadow) lines))
            ((> hidden 0) (push (propertize (format "+%d more" hidden) 'face 'shadow) lines))))
    (nreverse lines)))

(defun im-calendar-preview--draw (date items column width)
  "Draw DATE and ITEMS at COLUMN within WIDTH, reusing existing overlays."
  (save-excursion
    (goto-char (point-min))
    (let* ((rows (count-lines (point-min) (point-max)))
           (existing (im-calendar-preview--overlays))
           (separator (propertize "│  " 'face 'shadow))
           (available (- width (string-width separator))))
      (dolist (line (im-calendar-preview--lines date items rows available))
        (end-of-line)
        ;; Anchor to the last character so erasing the grid also removes
        ;; the preview before Calendar measures the new window height.
        (let* ((start (max (point-min) (1- (point))))
               (ov (or (pop existing) (make-overlay start (point)))))
          (unless (= (overlay-end ov) (point))
            (move-overlay ov start (point)))
          (overlay-put ov 'im-calendar-preview t)
          (overlay-put ov 'evaporate t)
          (overlay-put ov 'after-string
                       (concat (make-string (max 0 (- column (current-column))) ?\s)
                               separator
                               (truncate-string-to-width line available nil nil "…"))))
        (forward-line 1))
      (mapc #'delete-overlay existing))))

(defun im-calendar-preview--collect (date sources)
  "Return entries for DATE in SOURCES order, or :interrupted on new input."
  (let ((inhibit-message t) (message-log-max nil) entries)
    (catch 'im-calendar-preview--interrupted
      (dolist (source sources (nreverse entries))
        (dolist (text (im-calendar-preview--items source date))
          (push (im-calendar-preview--entry source text) entries))))))

(defun im-calendar-preview--show (buffer state)
  "Show entries in BUFFER if STATE is still current."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (eq state im-calendar-preview--state)
        (setq im-calendar-preview--timer nil)
        (pcase-let* ((`(,date ,sources ,column ,width ,_) state)
                     (items (im-calendar-preview--collect date sources)))
          ;; Loading agenda files can run hooks that invalidate this request.
          (when (eq state im-calendar-preview--state)
            (if (eq items :interrupted)
                ;; Retry on the next command, retaining the current layout.
                (setq im-calendar-preview--state (cons :retry (cdr state)))
              (im-calendar-preview--draw date items column width))))))))

(defun im-calendar-preview--update (&optional window)
  "Follow point and layout changes in the calendar WINDOW."
  (when (and im-calendar-preview-mode calendar-right-margin)
    (let* ((date (calendar-cursor-to-date))
           (sources im-calendar-preview-sources)
           (column (+ calendar-right-margin 3))
           (width (- (window-body-width window) column 1))
           (visible (and date sources (>= width 8)))
           (state (list date sources column width (buffer-chars-modified-tick))))
      (unless (equal state im-calendar-preview--state)
        ;; Keep the previous dated panel until its replacement is ready,
        ;; except when the grid or available space has changed.
        (if (and visible (equal (cdr state) (cdr im-calendar-preview--state)))
            (im-calendar-preview--cancel)
          (im-calendar-preview--clear))
        (setq im-calendar-preview--state state)
        (when visible
          (if (seq-every-p (lambda (source)
                             (assoc (cons source date) im-calendar-preview--cache))
                           sources)
              (im-calendar-preview--show (current-buffer) state)
            (setq im-calendar-preview--timer
                  (run-with-idle-timer im-calendar-preview-delay nil
                                       #'im-calendar-preview--show
                                       (current-buffer) state))))))))

(defun im-calendar-preview-refresh ()
  "Forget cached days and read the selected day again."
  (interactive nil calendar-mode)
  (im-calendar-preview--clear)
  (setq im-calendar-preview--cache nil)
  (im-calendar-preview--update))

(defun im-calendar-preview--toggle (source)
  "Toggle SOURCE in this calendar only."
  (setq-local im-calendar-preview-sources
              (if (memq source im-calendar-preview-sources)
                  (remq source im-calendar-preview-sources)
                (append im-calendar-preview-sources (list source))))
  (if im-calendar-preview-mode
      (im-calendar-preview--update)
    (im-calendar-preview-mode 1))
  (message "Day preview: %s" (or im-calendar-preview-sources "off")))

(defun im-calendar-preview-toggle-diary ()
  "Toggle diary entries beside the calendar."
  (interactive nil calendar-mode)
  (im-calendar-preview--toggle 'diary))

(defun im-calendar-preview-toggle-org ()
  "Toggle Org entries beside the calendar."
  (interactive nil calendar-mode)
  (im-calendar-preview--toggle 'org))

;;;###autoload
(define-minor-mode im-calendar-preview-mode
  "Preview diary and Org items to the right of the calendar."
  :lighter nil
  (unless (derived-mode-p 'calendar-mode)
    (setq im-calendar-preview-mode nil)
    (user-error "Day preview requires Calendar mode"))
  (pcase-dolist (`(,hook . ,fn)
                 '((post-command-hook . im-calendar-preview--update)
                   (window-size-change-functions . im-calendar-preview--update)
                   (calendar-initial-window-hook . im-calendar-preview-refresh)
                   (quit-window-hook . im-calendar-preview--clear)
                   (change-major-mode-hook . im-calendar-preview--clear)
                   (kill-buffer-hook . im-calendar-preview--clear)))
    (if im-calendar-preview-mode
        (add-hook hook fn nil t)
      (remove-hook hook fn t)))
  (if im-calendar-preview-mode
      (im-calendar-preview-refresh)
    (im-calendar-preview--clear)
    (setq im-calendar-preview--cache nil)))

(provide 'im-calendar-preview)
;;; im-calendar-preview.el ends here
