;;; im.el --- my utils  -*- lexical-binding: t; -*-

;; Copyright (C) 2025 Isa Mert Gurbuz

;; Author: Isa Mert Gurbuz <isamertgurbuz@gmail.com>
;; URL: https://github.com/isamert/dotfiles
;; Version: 0.0.1
;; Package-Requires: ((emacs "29.1") (dash "2.19.1") (s "1.13.1") (f "0.20.0") (parse-csv "0.3"))
;; Keywords: utils

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; TODO ....

;;; Code:

(require 's)
(require 'f)
(require 'dash)
(require 'parse-csv)
(require 'map)
(require 'seq)
(require 'json)
(require 'dom)
(require 'color)
(eval-when-compile (require 'subr-x))

;;;; Variables

;; TODO ...

;;;; Project utils

(defconst im-projects-root "~/Projects")
(defconst im-temp-dir "~/Workspace/Temp/")

(defvar im-project-name-transformers '()
  "List of functions to do transformations on the function name.
Like shortening it in some form etc.")

(defvar-local im-current-project-root nil)
(defsubst im-current-project-root ()
  "Return the root path of current project."
  (interactive)
  ;; The following is possible more correct but slower.
  ;; (ignore-errors
  ;;   (expand-file-name (project-root (project-current))))

  ;; This simply finds the .git folder and 99% of the time it's the
  ;; right directory.
  (or im-current-project-root
      (when-let* ((path (locate-dominating-file default-directory ".git")))
        (setq im-current-project-root (expand-file-name path)))))

(defun im-kill-project-buffers (&optional project-dir)
  "Kill all buffers belongs to PROJECT-DIR."
  (interactive)
  (let ((dir (expand-file-name (or project-dir (im-current-project-root))))
        (buffers-to-kill '())
        (failed-kills '()))
    (dolist (buffer (buffer-list))
      (let ((buffer-dir (expand-file-name (buffer-local-value 'default-directory buffer))))
        (when (and buffer-dir (string-prefix-p dir (expand-file-name buffer-dir)))
          (push buffer buffers-to-kill))))
    (when (and buffers-to-kill (y-or-n-p (format "Kill %d buffer(s) under %s? " (length buffers-to-kill) dir)))
      (dolist (buffer buffers-to-kill)
        (condition-case err
            (kill-buffer buffer)
          (error (push (cons (buffer-name buffer) (error-message-string err)) failed-kills))))
      (when failed-kills
        (message "im-kill-project-buffers: failed to kill %d buffer(s): %s"
                 (length failed-kills)
                 (mapconcat (lambda (f) (format "%s (%s)" (car f) (cdr f))) failed-kills ", ")))
      t)))

(defsubst im-is-git-dir (dir)
  (file-directory-p (concat dir "/.git")))

(defun im-current-project-name ()
  "Return current projects name."
  (seq-reduce
   (lambda (acc it) (funcall it acc))
   im-project-name-transformers
   (if-let* ((curr-proj (im-current-project-root))
             (projects-root (expand-file-name im-projects-root)))
       (if (string-prefix-p projects-root curr-proj)
           (string-trim (string-remove-prefix projects-root curr-proj) "/" "/")
         (file-name-nondirectory (directory-file-name curr-proj)))
     (file-name-nondirectory (directory-file-name default-directory)))))

(defun im-all-project-roots ()
  "Find every project dir under `im-projects-root'.
It simply checks for folders with `.git' under them."
  (->>
   (expand-file-name im-projects-root)
   (format "fd . '%s' --type directory --maxdepth 8 --absolute-path")
   (shell-command-to-string)
   (s-trim)
   (s-split "\n")
   (--filter (im-is-git-dir it))
   (--map (abbreviate-file-name (f-full it)))))

;;;; OS Utils

(defun im-ssh-host-list ()
  "Return all host names defined in ~/.ssh/config."
  (->>
   (f-read-text "~/.ssh/config")
   (s-lines)
   (--map (nth 1 (s-match "^Host \\(.*\\)" it)))
   (-filter #'identity)
   (-remove-item "*")))

(defmacro im-when-on (&rest args)
  "Conditionally expand based on the current operating system.
ARGS is a plist with the following optional keys:

  :linux   Form to use on GNU/Linux.
  :darwin  Form to use on macOS/Darwin.
  :android Form to use on Android.
  :rest    Fallback form when no matching key is provided.

If a platform key is explicitly provided, its value is used even
if nil.  If the platform key is absent, falls back to :rest."
  (let* ((has-linux   (plist-member args :linux))
         (has-darwin  (plist-member args :darwin))
         (has-android (plist-member args :android))
         (linux-val   (plist-get args :linux))
         (darwin-val  (plist-get args :darwin))
         (android-val (plist-get args :android))
         (rest-val    (plist-get args :rest)))
    (pcase system-type
      ('darwin                (if has-darwin  darwin-val  rest-val))
      ((or 'gnu/linux 'linux) (if has-linux   linux-val   rest-val))
      ('android               (if has-android android-val rest-val))
      (_                      rest-val))))

(defun im-port-in-use? (port)
  "Check if PORT is in use."
  (let ((process nil)
        (port-in-use nil))
    (condition-case nil
        (progn
          (setq process (make-network-process :name "test-port"
                                              :server t
                                              :host 'local
                                              :service port))
          (delete-process process))
      (file-error
       (setq port-in-use t)))
    port-in-use))

(declare-function system-packages-install "system-packages" (pack &optional args))

(cl-defun im-ensure-binary (command &key package installer instructions)
  "Return COMMAND if its binary is available.
COMMAND can be a string or a list; its first word or element is the
binary name.  PACKAGE defaults to that name.

If the binary is missing, offer to install PACKAGE with
`system-packages-install' and quit the current command so it can be
retried after installation.  If INSTALLER is supplied, copy it with
PACKAGE appended and ask the user to run it manually instead.
Use INSTRUCTIONS to display manual installation advice."
  (let ((binary (cond
                 ((stringp command) (car (split-string command)))
                 ((listp command) (car command))
                 (t (error ">> Invalid command: '%s'" command)))))
    (unless (executable-find binary)
      (let ((package (or package binary)))
        (cond
         (instructions
          (user-error "Binary '%s' not found.  %s" binary instructions))
         (installer
          (let ((install-cmd (format "%s %s" installer (shell-quote-argument package))))
            (kill-new install-cmd)
            (user-error "Binary '%s' not found.  Run `%s' (copied to kill ring)" binary install-cmd)))
         ((and (not noninteractive)
               (y-or-n-p (format "Binary '%s' not found.  Install '%s'? " binary package)))
          (system-packages-install package)
          (signal 'quit (list (format "Installing '%s'.  Retry when installation finishes" package))))
         (t (user-error "Binary '%s' not found" binary)))))
    command))

(defun im-screen-sharing-now? ()
  "Check if screen is being shared by Zoom or Google Chrome.
Return a `promise', meant to be used in a async- function.
Only works for OSX right now."
  (im-when-on
   :linux
   (progn
     ;; (warn ">> im-screen-sharing-now? is not implemented for gnu/linux system-type")
     nil)
   :darwin
   (let ((script "
tell application \"System Events\"
    set listOfProcesses to every process whose visible is true
    set output to \"\"
    repeat with aProcess in listOfProcesses
        tell aProcess
            set windowList to every window where its name is not \"\"
            repeat with aWindow in windowList
                set windowName to name of aWindow
                if windowName contains \"zoom share\" or windowName contains \"is sharing your screen\" then
                    return true
                end if
            end repeat
        end tell
    end repeat
    return false
end tell"))
     (promise-new
      (lambda (resolve _reject)
        (make-process :name "check-screen-sharing"
                      :command `("osascript" "-e" ,script)
                      :noquery t
                      :filter
                      (lambda (_proc string)
                        (funcall resolve (equal "true" (s-trim string))))))))))

;;;; General utilities

(defun im-mkdir-if-not (dir)
  "Create the DIR if it does not exist return DIR."
  (unless (file-exists-p dir)
    (make-directory dir))
  dir)

(defun im-font-exists-p (font)
  "Check if FONT exists, return FONT if exists otherwise nil."
  (when (and (fboundp 'x-list-fonts) (x-list-fonts font))
    font))

(defun im-assoc-regexp (key list &optional fn)
  "Like `assoc` but uses `string-match (car pair) KEY` for comparison.
Returns all the matching pairs.  FN is applied to the keys before
matching, if present."
  (seq-filter
   (lambda (pair)
     (when (string-match-p (if fn (funcall fn (car pair)) (car pair)) key)
       pair))
   list))

(defun im-region-or (what &optional alternative)
  "Return currently selected string or WHAT-at-point string.
WHAT can be \\='symbol \\='word or a function that returns string
etc.

If WHAT is \\='string, then when no region is found user is
prompted with `read-string'.

If WHAT is a literal string, then it's treated as an argument to
`skip-chars-forward' and `skip-chars-forward'.

If ALTERNATIVE is non-nil, then if the result of WHAT returns nil
then `im-region-or' is called with ALTERNATIVE.  A useful example
would be providing \\='string as ALTERNATIVE so that if a match
not found with WHAT, then it is requested from the user."
  (let ((result (cond
                 ((use-region-p) (buffer-substring-no-properties (region-beginning) (region-end)))
                 ((equal what 'string) (read-string "Enter value: "))
                 ((functionp what) (funcall what))
                 ((symbolp what) (thing-at-point what t))
                 ((stringp what)
                  (save-excursion
                    (let* ((start (progn (skip-chars-backward "0-9") (point)))
                           (end (progn (skip-chars-forward "0-9") (point)))
                           (x (buffer-substring-no-properties start end)))
                      (if (s-blank? x) nil x))))
                 (t what))))
    (if result
        result
      (if alternative
          (im-region-or alternative)
        result))))

(declare-function evil-inner-back-quote "evil-commands")

(defun im-inner-back-quote-at-point ()
  "Return text inside the back quotes at point."
  (let ((bounds (evil-inner-back-quote)))
    (buffer-substring-no-properties
     (nth 0 bounds)
     (nth 1 bounds))))

(defun im-shell-command-to-string (cmd)
  "Like `shell-command-to-string' but only stdout is returned."
  (string-trim
   (with-output-to-string
     (with-current-buffer standard-output
       (process-file
        shell-file-name nil '(t nil)  nil shell-command-switch
        cmd)))))

(defun im-serialize-into-file (file data)
  (unless (f-exists? (f-dirname file))
    (f-mkdir-full-path (f-dirname file)))
  (with-temp-file (expand-file-name file)
    (let ((print-length nil)
          (print-level nil))
      (prin1 data (current-buffer)))))

(defun im-deserialize-from-file (file)
  (let ((fpath (expand-file-name file)))
    (when (and (file-exists-p fpath))
      (with-temp-buffer
        (insert-file-contents fpath)
        (goto-char (point-min))
        (read (current-buffer))))))

;; TODO Add a way to invalidate the file after given date
(defmacro defmemoizefile (name arglist file &rest body)
  "Like a normal memoize function but persist the memoize cache to a file.
This way, when Emacs is opened freshly, it'll continue using the memoize
cache."
  (declare (indent 3) (doc-string 4))
  `(let ((cache (if (file-exists-p (expand-file-name ,file))
                    (im-deserialize-from-file ,file)
                  (make-hash-table :test 'equal))))
     (defun ,name ,arglist
       (let ((key (list ,@(seq-remove
                           (lambda (x) (memq x '(&optional &rest)))
                           arglist))))
         (with-memoization (gethash key cache)
           (prog1 (progn ,@body)
             (im-serialize-into-file ,file cache)))))))

(defun im-sync-async-command-to-string (command &rest args)
  "Run async command and wait until it's finished.
This may seem stupid but I had to use it."
  (with-temp-buffer
    (let ((process (apply 'start-process `("sync-async-proc" ,(current-buffer) ,command ,@args))))
      (while (process-live-p process)
        (sit-for 0.1))
      (buffer-string))))

(defun im-plist-to-alist (plist)
  "Convert PLIST to an alist.
Taken from transient.el."
  (let (alist)
    (while plist
      (push (cons (let* ((symbol (pop plist))
                         (name (symbol-name symbol)))
                    (if (eq (aref name 0) ?:)
                        (intern (substring name 1))
                      symbol))
                  (pop plist))
            alist))
    (nreverse alist)))

(defmacro let-plist (plist &rest form)
  "Like `let-alist' but for plists."
  (declare (indent 1))
  `(let-alist (im-plist-to-alist ,plist)
     ,@form))

(defun im-mimetype (path)
  "Return mimetype of given file at PATH."
  (string-trim (shell-command-to-string (format "file --brief --mime-type '%s'" path))))

(defun im-to-keyword (it)
  "Convert given string or symbol to a :keyword."
  (thread-last
    (cond
     ((stringp it) it)
     ((symbolp it) (symbol-name it))
     (t (error "Trying to convert %s to symbol" it)))
    (string-remove-prefix ":")
    (concat ":")
    (downcase)
    (intern)))

(defun im-alist-to-plist (alist)
  "Convert association list ALIST into the equivalent property-list form.
The plist is returned.  This converts from

\((a . 1) (b . 2) (c . 3))

into

\(:a 1 :b 2 :c 3)

The original alist is not modified.

This function is taken from `mm-decode.el' and modified."
  (let (plist)
    (while alist
      (let ((el (car alist)))
        (setq plist (cons (cdr el) (cons (im-to-keyword (car el)) plist))))
      (setq alist (cdr alist)))
    (nreverse plist)))

(defmacro λ-interactive (&rest body)
  "Useful for defining keybindings."
  `(lambda () (interactive) ,@body))

(defun im-kill (x &optional replace)
  (kill-new x replace)
  x)

(defun im-force-focus-emacs (&optional force)
  "Focus Emacs frame if not focused already.
If FORCE is non-nil, then try to focus even if already focused."
  (when (or force (not (frame-focus-state)))
    (im-when-on
     :darwin
      (start-process
       "osascript" nil "osascript" "-e"
       "tell application \"System Events\" to click UI element \"Emacs\" of list 1 of application process \"Dock\"")
     :linux
     (message "Implement this: im-force-focus-emacs"))))

(defun im-line-count-below-cursor ()
  "Return the number of lines displayed below the cursor in the current window."
  (let ((line (line-number-at-pos)))
    (save-excursion
      (move-to-window-line 0)
      (- (window-height) (- line (line-number-at-pos))))))

;;;; Elisp utils

(defmacro im-tap (form)
  "Evaluate FORM and return its result.
Additionally, print a message to the *Messages* buffer showing
the form and its result.

This macro is useful for debugging and inspecting the intermediate
results of Elisp code without changing your code structure.  Just wrap
the form with `im-tap' that you want to see it's output without
introducing an intermediate let-form."
  `(let ((result ,form)
         (print-length nil)
         (print-level nil))
     (message "[im-tap :: %s] → %s" ,(prin1-to-string form) result)
     result))

(defun im-inspect (thing)
  "Like `im-tap' but use `pp-display-expression' to display the THING."
  (let ((print-length nil)
        (print-level nil))
    (pp-display-expression thing "*im-inspect*"))
  thing)

(defmacro im-append! (lst item)
  "Append ITEM to end of the LST, removing it first if already present.
Modifies LST.  Only meant to be used in configuration.
Uses `equal' for comparison."
  `(progn
     (setq ,lst (remove ,item ,lst))
     (setq ,lst (append ,lst (list ,item)))))

(defmacro im-insert-at! (lst n item)
  "Insert ITEM at position N in LST, removing it first if already present.
Modifies LST.  Only meant to be used in configuration.
Uses `equal' for comparison."
  `(progn
     (setq ,lst (remove ,item ,lst))
     (let ((pos (min ,n (length ,lst))))
       (setq ,lst (append (seq-take ,lst pos)
                          (list ,item)
                          (seq-drop ,lst pos))))))


(defun im-elisp-find-file-prefix ()
  "Extract prefix from defgroup statement in current buffer.
I use this in my `defun' snippet via yasnippet."
  (or (save-excursion
        (goto-char (point-min))
        (when (search-forward-regexp ":prefix \"\\(.*\\)\"" nil t)
          (match-string 1)))
      "im-"))

(declare-function json-pretty-print-buffer "json")

(defun im-major-mode-at-point ()
  "Get the major mode at point, treats `org-mode' and `markdown-mode' differently.
This is a convenience function that returns the buffer's major mode in
string format, but if buffer is currently in org-mode or markdown-mode,
then checks if cursor is at a source block and if so, returns the
major-mode of that block.  Useful for language-aware functionality."
  (cond
   ((and (derived-mode-p 'org-mode) (org-in-src-block-p))
    (concat
     (org-element-property :language (org-element-at-point))
     "-mode"))
   ((and (derived-mode-p 'markdown-mode) (markdown-code-block-at-point-p))
    (save-excursion (concat (markdown-code-block-lang) "-mode")))
   (t (symbol-name major-mode))))

(defun im-set-env-at-point ()
  "Set the environment variable from an 'export VAR=value' statement on the current line."
  (interactive)
  (save-excursion
    (beginning-of-line)
    (when (looking-at "export \\([^= ]+\\)=[\"']?\\([^'\"]*\\)[\"']?")
      (let ((var (match-string 1))
            (value (match-string 2)))
        (setenv var value t)
        (when (equal var "PATH")
          (setq exec-path
                ;; This may alter the ordering but let's hope not.
                (-union (s-split ":" (getenv "PATH")) exec-path)))
        (message "Set environment variable: %s=%s" var value)))))

(defmacro im-run-deferred (&rest body)
  `(run-with-timer
    0.1 nil
    (lambda ()
      ,@body)))

(defmacro im-defhook (hook spec &rest body)
  "Define a named function with BODY and add it to HOOK.
SPEC is (NAME &rest ARGLIST), where NAME is a keyword or symbol.

Kind of like `define-advice' function but for hooks."
  (declare (indent 2))
  (let* ((name (car spec))
         (suffix (if (keywordp name)
                     (substring (symbol-name name) 1)
                   (symbol-name name)))
         (function-name (intern (format "%s--%s" hook suffix))))
    `(progn
       (defun ,function-name ,(cdr spec)
         ,@body)
       (add-hook ',hook #',function-name))))

;;;; Windows & buffers

(declare-function aw-select "ace-window")

(defun im-select-window-with-buffer (buffer-name)
  "Select the visible window that matches given BUFFER-NAME.
If more than one buffer is matched, then let user interactively
select the right window using `aw-select'."
  (declare (indent 1))
  (let* ((curr (buffer-name (current-buffer)))
         (windows (--filter
                   (-as-> (window-buffer it) buffer
                          (buffer-name buffer)
                          (and (string-match buffer-name buffer) (not (equal curr buffer))))
                   (window-list))))
    (select-window
     (if (= 1 (length windows))
         (car windows)
       (cl-letf (((symbol-function 'aw-window-list)
                  (lambda () (sort `(,@windows ,(selected-window)) 'aw-window<))))
         (aw-select nil))))))

(defmacro im-with-visible-buffer (buffer-name &rest body)
  "Evaluate BODY within the BUFFER-NAME that is currently visible."
  (declare (indent 1))
  `(with-selected-window (selected-window)
     (when (im-select-window-with-buffer ,buffer-name)
       ,@body)))

(defun im-open-region-in-temp-buffer (content &optional majormode)
  "Open CONTENT in a temporary buffer with MAJORMODE.
When called interactively, CONTENT selected region or given string."
  (interactive (list
      (im-region-or 'string)
      (completing-read
       "Select major mode: " obarray
       (lambda (x)
         (and (fboundp x)
              (commandp x)
              (string-match "-mode$" (symbol-name x))))

       t nil nil (let ((mm (im-major-mode-at-point)))
                   (cond
                    ((provided-mode-derived-p (intern mm) 'special-mode) "prog-mode")
                    (t mm))))))
  (switch-to-buffer (generate-new-buffer "*temp-region*"))
  (insert content)
  (switch-to-buffer (current-buffer))
  (when majormode
    (if (fboundp (intern majormode))
        (funcall (intern majormode))
      (message ">> %s not found, falling back to prog-mode!" majormode)
      (prog-mode))
    (pcase majormode
      ((or "json-ts-mode" "json-mode") (json-pretty-print-buffer)))))

(defun im-temp-buffer ()
  "Open a freshly generated temp buffer."
  (interactive)
  (im-open-region-in-temp-buffer (im-region-or 'string) "prog-mode"))

(defun im-split-window-below ()
  "Split window below and focus."
  (interactive)
  (split-window-below)
  (other-window 1))

(defun im-split-window-right ()
  "Split window right and focus."
  (interactive)
  (split-window-right)
  (other-window 1))

(defun im-kill-this-buffer (&optional force)
  "Kill current buffer.
Function `kill-this-buffer' does not work reliably.  See
documentation of it.

With prefix arg (non-nil FORCE) it force-kills the buffer.

This also calls `im-quit' if the current buffer is the last buffer in
the windows buffer history."  (interactive "P")
  (let ((buff (current-buffer)))
    (when (null (window-prev-buffers))
      (condition-case nil
          (im-quit)
        (user-error nil)))
    (when (buffer-live-p buff)
      (if force
          (with-current-buffer buff
            (let ((kill-buffer-query-functions nil)
                  (kill-buffer-hook nil)
                  (was-modified (buffer-modified-p)))
              (unwind-protect
                  (progn
                    (set-buffer-modified-p nil)
                    (kill-buffer buff))
                (when (buffer-live-p buff)
                  (with-current-buffer buff
                    (set-buffer-modified-p was-modified))))))
        (kill-buffer buff)))))

(defun im-add-to-path (path)
  "Add given PATH to PATH variable.
Useful for adding something to Emacs' PATH without restarting it."
  (interactive "sPath: ")
  (add-to-list 'exec-path (expand-file-name path))
  (setenv "PATH" (concat (getenv "PATH") ":" (expand-file-name path))))

(defun im-get-reset-buffer (buffer)
  "Create BUFFER and return it.
If it exists, it's killed first and return a new buffer."
  (ignore-errors (kill-buffer buffer))
  (get-buffer-create buffer))

(defvar im-popup-frame-name "emacs-popup"
  "Name used for popup frames.")

(defvar im-temp-frame-name "emacs-temp"
  "Name used for temp Emacs frames.
I have only one frame open most of the time.  Sometimes I open an Emacs
frame to do something quickly via a global binding, which sets the frame
name to this along with some other parameters (like disabling tab-bar
etc.)")

(defun im-popup-frame (text &rest args)
  "Show TEXT in a small centered floating-like frame, editable and copyable.

Optional named params (keywords in ARGS):
  :width       Frame width in characters (default 120)
  :height      Frame height in characters (default 30)
  :buffer-name Name of buffer to show/edit TEXT in
  :file-name   Visit FILE-NAME in buffer and insert TEXT
  :tab-bar     If non-nil, show tab bar; if nil, hide (default nil)

I have this in my Aerospace config so that the buffer becomes floating:

  [[on-window-detected]]
    if.app-id = \"org.gnu.Emacs\"
    if.window-title-regex-substring = \"emacs-popup\"
    check-further-callbacks = true
    run = [\"layout floating\"]"
  (interactive "sText: ")
  (let* ((width      (or (plist-get args :width) 120))
         (height     (or (plist-get args :height) 30))
         (show-tab   (plist-get args :tab-bar))
         ;; base frame to center on
         (parent (selected-frame))
         (pos (frame-position parent))
         (px (car pos))
         (py (cdr pos))
         (pw (frame-pixel-width parent))
         (ph (frame-pixel-height parent))
         ;; estimate char size from current frame
         (cw (max 1 (/ pw (frame-width parent))))
         (ch (max 1 (/ ph (frame-height parent))))
         (fw (* cw width))
         (fh (* ch height))
         ;; center in pixels
         (left (+ px (/ (- pw fw) 2)))
         (top  (+ py (/ (- ph fh) 2)))
         (buf-name   (or (plist-get args :buffer-name)
                         "*my-popup*"))
         (buf-arg (plist-get args :buffer))
         (buf (or buf-arg (get-buffer-create buf-name)))
         (frame (make-frame
                 `((name . ,im-popup-frame-name)
                   (undecorated . t)
                   (internal-border-width . 5)
                   (left-fringe . 0)
                   (right-fringe . 0)
                   (width . ,width)
                   (height . ,height)
                   (left . ,left)
                   (top . ,top)
                   (menu-bar-lines . 0)
                   (tool-bar-lines . 0)
                   (vertical-scroll-bars . nil)
                   (horizontal-scroll-bars . nil)
                   (tab-bar-lines . ,(if show-tab 1 0))))))
    (when (and text (not buf-arg))
      (with-current-buffer buf
        (erase-buffer)
        (insert text)
        (goto-char (point-min))
        (text-mode)
        (setq-local mode-line-format nil)))
    (set-window-buffer (frame-selected-window frame) buf)
    (select-frame-set-input-focus frame)))

(defun im-quit ()
  "Quit current window or buffer.
If in a popup frame, delete the frame if there is only one window left.
Otherwise:
- delete window if it's a side window or if there is another
  non-side window on this frame;
- else switch to the previous buffer, or error when at the last one."
  (interactive)
  (let ((temp? (equal (frame-parameter nil 'name) im-temp-frame-name))
        (popup? (equal (frame-parameter nil 'name) im-popup-frame-name)))
    (if (and (or temp? popup?)
             (= (length (window-list)) 1))
        (progn
          (delete-frame)
          (when popup?
            (im-force-focus-emacs 'force)))
      (if (or
           (window-parameter (selected-window) 'window-side)
           (> (seq-length
               (seq-filter
                (lambda (it)
                  (not (window-parameter it 'window-side)))
                (window-list (selected-frame))))
              1))
          (delete-window)
        (if (window-prev-buffers)
            (previous-buffer)
          (user-error "Already at the last buffer"))))))

(defun im-display-buffer-other-frame (&optional buffer)
  "Like `display-buffer-other-frame' but with some sensible defaults."
  (interactive)
  (im-popup-frame nil :buffer (or buffer (current-buffer))))

(defun im-switch-to-buffer-in-tab (buffer &optional switch-fn)
  "Switch to BUFFER, checking tabs first if `tab-bar-mode' is enabled.
If BUFFER is visible in a tab, switch to that tab and select the window.
Otherwise, use SWITCH-FN (defaults to `switch-to-buffer') to display BUFFER."
  (let ((switch-fn (or switch-fn #'switch-to-buffer))
        (buffer (get-buffer buffer)))
    (if (and (bound-and-true-p tab-bar-mode)
             (when-let* ((tab (tab-bar-get-buffer-tab buffer)))
               (tab-bar-switch-to-tab (alist-get 'name tab))
               (when-let* ((window (get-buffer-window buffer)))
                 (select-window window))
               t))
        buffer
      (funcall switch-fn buffer))))

;;;; Clipboard functions

(defun im-clipboard-contains-image-p ()
  "Check whether the clipboard has image or not."
  (cond
   ((locate-file "wl-paste" exec-path)
    (s-contains? "image/" (shell-command-to-string "wl-paste --list-types")))
   ((locate-file "xclip" exec-path)
    (s-contains? "image/" (im-sync-async-command-to-string "xclip" "-o" "-sel" "c" "-t" "TARGETS")))
   ((locate-file "pngpaste" exec-path)
    (eq (shell-command "pngpaste - &>/dev/null") 0))))

(defun im-save-clipboard-image-to-file (file)
  "Save the image in clipboard (if there is any) to given FILE.
Also see `im-clipboard-contains-image-p' to check if there is one."
  (interactive "FFile to save the image: ")
  (shell-command
   (format "%s > %s"
           (cond
            ((locate-file "wl-paste" exec-path) "wl-paste")
            ((locate-file "xclip" exec-path) "xclip -selection clipboard -target image/png -out")
            ((locate-file "pngpaste" exec-path) "pngpaste -"))
           file)))

;;;; im-get-input

(defvar-local im-input-success-handler nil
  "Buffer-local success handler for `im-input-mode'.")

(defvar-local im-input-reject-handler nil
  "Buffer-local reject handler for `im-input-mode'.")

(defun im-input-success-command ()
  (interactive nil im-input-mode)
  (when (functionp im-input-success-handler)
    (funcall im-input-success-handler)))

(defun im-input-reject-command ()
  (interactive nil im-input-mode)
  (when (functionp im-input-reject-handler)
    (funcall im-input-reject-handler)))

(define-minor-mode im-input-mode
  "Minor mode for `im-get-input' buffers."
  :init-value nil
  :lighter " imput"
  :keymap (let ((map (make-sparse-keymap)))
            (define-key map (kbd "C-c C-c") #'im-input-success-command)
            (define-key map (kbd "C-c C-k") #'im-input-reject-command)
            map))

(cl-defun im-get-input (&key (mode #'org-mode)
                             (init "")
                             on-init
                             on-accept
                             on-reject
                             (switcher #'switch-to-buffer)
                             pre-process
                             restore)
  "Display a buffer to user to enter some input."
  (let* ((buffer (get-buffer-create "*im-input*"))
         (winconf (when restore (current-window-configuration)))
         (success-handler
          (lambda ()
            (interactive)
            (let ((pre-proc-result (when pre-process
                                     (with-current-buffer buffer
                                       (funcall pre-process))))
                  (result (with-current-buffer buffer
                            (substring-no-properties (buffer-string)))))
              (kill-buffer buffer)
              (when winconf
                (set-window-configuration winconf))
              (if pre-process
                  (funcall on-accept result pre-proc-result)
                (funcall on-accept result)))))
         (reject-handler
          (lambda ()
            (interactive)
            (kill-buffer buffer)
            (when winconf
              (set-window-configuration winconf))
            (when on-reject
              (funcall on-reject)))))
    (funcall switcher buffer)
    (with-current-buffer buffer
      (funcall mode)
      (setq-local im-input-success-handler success-handler)
      (setq-local im-input-reject-handler reject-handler)
      (im-input-mode 1)
      (setq header-line-format (substitute-command-keys "Hit `\\[im-input-success-command]' to save `\\[im-input-reject-command]' to reject."))
      (erase-buffer)
      (when on-init
        (funcall on-init))
      (insert init))))

;;;; Other user input functions

(defun im-alist-completing-read (prompt alist &optional initial)
  "Like `completing-read' but returns value of the selected key in given ALIST."
  (alist-get
   (completing-read prompt alist nil nil initial)
   alist nil nil #'equal))

(cl-defun im-completing-read
    (prompt objects &key (formatter #'identity) category (sort? t) def multiple? initial require-match?)
  "Provide a completion interface for selecting an item from a list of objects.

- PROMPT: The prompt string to display to the user.
- OBJECTS: A list of objects to choose from.
- FORMATTER: (Optional) A function that formats each object
  before displaying it to the user.  The default is `'identity',
  which means no formatting.
- CATEGORY: (Optional) A category symbol associated with the
  completion.  This can be used to provide additional completion
  behavior.
- SORT?: (Optional) A boolean value indicating whether the
  completion list should be sorted.  The default is t.
- DEF: (Optional) The default value to return if no selection is
  made.  If multiple selections are allowed, this value will be
  returned as a list.
- MULTIPLE?: (Optional) A boolean value indicating whether
  multiple selections are allowed.  The default is `nil`.

If MULTIPLE? is nil, this function returns the selected object
from the completion list.  If MULTIPLE? is t, this function
returns a list of selected objects.  If no selection is made, the
DEF value is returned."
  (let* ((object-table
          (make-hash-table :test 'equal :size (length objects)))
         (object-strings
          (mapcar
           (lambda (object)
             (let ((formatted-object (funcall formatter object)))
               (puthash formatted-object object object-table)
               (propertize formatted-object 'empv-item object)))
           objects))
         (selected
          (funcall
           (if multiple? #'completing-read-multiple #'completing-read)
           (format "%s " prompt)
           (lambda (string predicate action)
             (if (eq action 'metadata)
                 `(metadata
                   ,(when category (cons 'category category))
                   ,@(unless sort?
                       '((display-sort-function . identity)
                         (cycle-sort-function . identity))))
               (complete-with-action
                action object-strings string predicate)))
           nil require-match? initial)))
    (if multiple?
        (or (mapcar (lambda (it) (gethash it object-table)) selected) def)
      (gethash selected object-table (or def selected)))))

(defun im-dmenu (prompt items &rest _ignored)
  "Like `completing-read' but instead use dmenu.
Useful for system-wide scripts.  ITEMS should be list of
strings.  PROMPT and rest are _IGNORED."
  (with-temp-buffer
    (thread-first
      (cond
       ((functionp items)
        (funcall items "" nil t))
       ((listp (car items))
        (mapcar #'car items))
       (t
        items))
      (string-join "\n")
      string-trim
      insert)
    (shell-command-on-region
     (point-min)
     (point-max)
     (im-when-on
      :linux (format "rofi -dmenu -fuzzy -i -p '%s'" prompt)
      :darwin "choose")
     nil t "*im-dmenu error*" nil)
    (string-trim (buffer-string))))

(cl-defmacro im-output-select
    (&key cmd prompt keep-order
          (formatter 'it)
          initial
          (append '())
          (prepend '())
          (split "\n")
          (drop 0)
          (filter t)
          (require-match? t)
          (map 'it) (do 'it) category)
  "Run given CMD and do a `completing-read' on it.
This macro is intended to quicken up the process of running a
shell command and doing a `completing-read' on it and then using
the result in another context, possibly on another shell
command."
  `((lambda (it) (ignore it) ,do)
    (im-completing-read
     ,prompt
     (append
      ,prepend
      (seq-filter
       (lambda (it) (ignore it) ,filter)
       (seq-map-indexed
        (lambda (it idx) (ignore it idx) ,map)
        (seq-drop
         (s-split
          ,split
          (shell-command-to-string ,cmd)
          t)
         ,drop)))
      ,append)
     :formatter (lambda (it) (ignore it) ,formatter)
     :sort? ,(not keep-order)
     :initial ,initial
     :category ,category
     :require-match? ,require-match?)))

(defun im-read-string (prompt &rest rest)
  "Like `read-string' but returns nil on empty input."
  (let ((result (string-trim (apply #'read-string prompt rest))))
    (if (string-equal result "")
        nil
      result)))

;;;; String utils

;; Source: https://gist.github.com/jordonbiondo/c4e22b4289be130bc59b
(defmacro im-s-interpolated (str)
  "Elisp string interpolation.
Uses #{elisp-code} syntax."
  (let ((exprs nil))
    (with-temp-buffer
      (insert str)
      (goto-char 1)
      (while (re-search-forward "#{" nil t 1)
        (let ((here (point))
              (emptyp (eql (char-after) ?})))
          (unless  emptyp (push (read (buffer-substring (point) (progn (forward-sexp 1) (point)))) exprs))
          (delete-region (- here 2) (progn (search-forward "}") (point)))
          (unless emptyp (insert "%s"))
          (ignore-errors (forward-char 1))))
      (append (list 'format (buffer-string)) (reverse exprs)))))

(defun im-s-upcase-until (until s)
  "Make prefix of a string S uppercase until given char UNTIL.
`(im-s-upcase-until \"-\" \"aha-hehe\")' -> \"AHA-hehe\""
  (let ((end (s-index-of until s)))
    (concat
     (s-upcase (substring s 0 end))
     (substring s end))))

(defun im-string-url-case (str)
  "Convert STR to something like `a-string-appropriate-for-urls'.
>> (im-string-url-case \" test: test! şeyler ÜPPERCaSE   vs.\")
=> \"test-test-seyler-uppercase-vs\""
  (->>
   str
   downcase
   (s-replace-all
    '(("'" . "")
      ("ö" . "o")
      ("ı" . "i")
      ("ğ" . "g")
      ("ü" . "u")
      ("ş" . "s")
      ("ö" . "o")
      ("ç" . "c")))
   (s-trim)
   (replace-regexp-in-string "[^a-zA-Z0-9]" "-")
   (replace-regexp-in-string "-+" "-")
   (s-chop-prefix "-")
   (s-chop-suffix "-")))

(defun im-human-readable-size (size-in-bytes)
  (let* ((units '("B" "KB" "MB" "GB" "TB" "PB" "EB" "ZB" "YB"))
         (unit (car units))
         (bytes (float size-in-bytes))
         (exponent (floor (log bytes 1024))))
    (setq units (cdr units))
    (while (> exponent 0)
      (setq bytes (/ bytes 1024.0))
      (setq exponent (1- exponent))
      (setq unit (car units))
      (setq units (cdr units)))
    (format "%.2f %s" bytes unit)))

(defun im-non-blank-or-nil (x)
  (if (and x (s-blank-str? x))
      nil
    x))

;;;; List/hash-table/vector utils

(defun im-hash-table-to-alist (val)
  "Bad way to convert hash-tables with vectors into alists.
I use this only for debugging."
  (cond
   ((hash-table-p val) (im-hash-table-to-alist (map-into val 'alist)))
   ((vectorp val) (mapcar #'im-hash-table-to-alist (cl-coerce val 'list)))
   ((json-alist-p val) (map-apply (lambda (key it) (cons key (im-hash-table-to-alist it))) val))
   ((listp val) (mapcar (lambda (key it) (cons key (im-hash-table-to-alist it))) val))
   (t val)))

;;;; UI utilities

(cl-defun im-insert-toggle-button (state1 state2 &key help on-toggle)
  "Insert a button that change it's text from STATE1 to STATE2 when clicked.
HELP is displayed when cursor is on the button and
`im-help-at-point-mode' is enabled.

ON-TOGGLE is called when user toggles the button.  It will be
called with the current state of the button."
  (insert-text-button
   (if (functionp state1) (funcall state1) state1) 'action
   (lambda (button)
     (let ((start (button-start button))
           (end (button-end button))
           (cursor (point))
           (inhibit-read-only t))
       (delete-region start end)
       (im-insert-toggle-button state2 state1 :help help :on-toggle on-toggle)
       (goto-char (if (< cursor (+ start (length state2))) cursor start))
       (when on-toggle
         (let ((inhibit-read-only t))
           (funcall on-toggle state2)))))
   'kbd-help help
   'follow-link t))

(defun im-pulse-highlight-region (start end color duration)
  "Highlight the region from START to END with COLOR for DURATION seconds.
COLOR can be a face or string (which is interpreted as background color.)"
  (let ((overlay (make-overlay start end)))
    (overlay-put overlay 'face (if (stringp color)
                                   `(:background ,color)
                                 color))
    (run-at-time duration nil #'delete-overlay overlay)))

;;;; API call

;; This function is for doing easy REST calls and it uses plists for
;; everything because it's more readable and easier to type than
;; alists (but you can still use alists if you want or need to). I use
;; this to quickly prototype stuff in elisp.

(defvar im-request-debug nil
  "When non-nil, log all requests to `im-request-debug-buffer'.")

(defconst im-request-debug-buffer " *im-request-debug*"
  "Buffer name for request debugging logs.")

(defun im-request--log (format-string &rest args)
  "Log FORMAT-STRING with ARGS to `im-request-debug-buffer' if debugging is enabled."
  (when im-request-debug
    (with-current-buffer (get-buffer-create im-request-debug-buffer)
      (goto-char (point-max))
      (insert (apply #'format format-string args)))))

(defun im-request--log-request (type endpoint headers data computed-data params)
  "Log the outgoing request details."
  (when im-request-debug
    (im-request--log "\n%s\n" (make-string 72 ?=))
    (im-request--log "→ %s %s\n" type endpoint)
    (im-request--log "  Time: %s\n" (format-time-string "%Y-%m-%d %H:%M:%S"))
    (when params
      (im-request--log "  Params: %s\n" params))
    (when headers
      (im-request--log "  Headers:\n")
      (dolist (h (if (json-plist-p headers) (im-plist-to-alist headers) headers))
        (im-request--log "    %s: %s\n" (car h) (cdr h))))
    (when data
      (im-request--log "  Data (raw): %s\n" (pp-to-string data))
      (when (or (json-alist-p data) (json-plist-p data))
        (im-request--log "  Data (JSON): %s\n"
                         computed-data)))))

(defun im-request--log-response (response data error-p)
  "Log the incoming RESPONSE details."
  (when im-request-debug
    (let ((status-code (request-response-status-code response))
          (headers (request-response-headers response))
          (url (request-response-url response)))
      (im-request--log "\n← %s %s\n"
                       (if error-p "ERROR" "OK")
                       (or status-code "?"))
      (im-request--log "  URL: %s\n" (or url "?"))
      (when headers
        (im-request--log "  Response Headers:\n")
        (dolist (h headers)
          (im-request--log "    %s: %s\n" (car h) (cdr h))))
      (im-request--log "  Response Data: %s\n"
                       (if (stringp data)
                           data
                         (pp-to-string data)))
      (im-request--log "%s\n" (make-string 72 ?=)))))

(cl-defun im-request
    (endpoint
     &rest params
     &key (-type "GET") (-headers) (-data) (-params) (-async?) (-on-success) (-on-error) (-raw) (-timeout)
     &allow-other-keys)
  "Like `request' but plist and JSON oriented.

JSON responses are automatically parsed, query parameters are
constructed from top-level keywords, request body can be a plist (which
will be serialized into JSON).  Examples:

    (im-request \"some/endpoint\")

With url parameters:

    (im-request \"...\" :query \"test\" :page 3 :page_size 15)

If you want to pass an alist as url params:

    (im-request \"...\" :-params \\='((query . \"test\") (page . 3) (page_size . 15)))

POST with json body:

    (im-request \"...\" :-type \\='POST :-data \\='(:key1 1 :key2 2))

With some HTTP headers:

    (im-request \"...\" :-headers \\='(:Authorization \"Bearer e21ewqfasdwtkl\"))

For async requests, simply provide a success handler:

    (im-request \"...\"
      :-on-success (cl-function
                  (lambda (&key data &allow-other-keys)
                    ...use the parsed json DATA...)))

If you want to return a promise instead, make :-async? t. The result
will be returned in a promise. :-on-success etc. has no use in this
case."
  (declare (indent defun))
  (interactive (list (read-string "URL: ") :-raw t))
  (let (json)
    ;; Remove request related items from params list
    (dolist (key '(:-type :-headers :-data :-params :-async? :-on-success :-raw :-on-error :-timeout))
      (cl-remf params key))

    (let* ((computed-params (cl-remove
                             nil
                             (cond
                              ((and -params (json-alist-p -params)) -params)
                              ((and -params (json-plist-p params)) (im-plist-to-alist -params))
                              (t (im-plist-to-alist params)))
                             :key #'cdr))
           (computed-headers (cond
                              ((and -headers (json-alist-p -headers)) -headers)
                              ((and -headers (json-plist-p -headers)) (im-plist-to-alist -headers))
                              (t nil)))
           (computed-data (cond
                           ((and -data (or (json-alist-p -data) (json-plist-p -data)))
                            (json-serialize -data :false-object nil))
                           ((stringp -data) -data)
                           (t nil)))
           (fn (lambda (resolve reject)
                 ;; Log the request
                 (im-request--log-request -type endpoint -headers -data computed-data computed-params)
                 (request
                   endpoint
                   :type -type
                   :timeout -timeout
                   :headers computed-headers
                   :parser (cond
                            ((and -raw (functionp -raw)) -raw)
                            (-raw #'buffer-string)
                            (t (apply-partially #'json-parse-buffer :object-type 'alist :array-type 'list :null-object nil)))
                   :success (cl-function
                             (lambda (&key data response &allow-other-keys)
                               (im-request--log-response response data nil)
                               (funcall resolve data)))
                   :error (cl-function
                           (lambda (&key data status error-thrown response &allow-other-keys)
                             (im-request--log-response response data t)
                             (unless -on-error
                               (message "im-request :: failed status=%s, error-thrown=%s, data=%s" status error-thrown data))
                             (funcall reject data)))
                   :sync (and (not -on-success) (not -async?))
                   :data computed-data
                   :params computed-params))))
      (cond
       (-async? (promise-new fn))
       ((or -on-success -on-error)
        (funcall
         fn
         (or -on-success (lambda (data) (message "im-request :: Unhandled success. Data: %s" data)))
         (or -on-error (lambda (data) (message "im-request :: Unhandled error. Data: %s" data)))))
       (t (funcall fn (lambda (data) (setq json data)) (lambda (data) (user-error "Request failed, see earlier logs")))
          (when (called-interactively-p 'interactive)
            (with-current-buffer (get-buffer-create "*im-request-response*")
              (erase-buffer)
              (insert json)
              (json-pretty-print-buffer)
              (json-ts-mode)
              (switch-to-buffer-other-window (current-buffer))
              (goto-char (point-min))))
          json)))))

;; TODO: Remove this, use the one above with :-async? t
(cl-defun im-request-json-async (url &key headers type data)
  "Async `request'."
  (promise-new
   (lambda (resolve reject)
     (request
       url
       :headers `(("Content-Type" . "application/json")
                  ,@headers)
       :type (or type "GET")
       :data data
       :parser (apply-partially #'json-parse-buffer :object-type 'alist :array-type 'list)
       :success (cl-function
                 (lambda (&key data &allow-other-keys)
                   (funcall resolve data)))
       :error (cl-function
               (lambda (&key data error-thrown &allow-other-keys)
                 (message "request failed :: %s | %s" data error-thrown)
                 (funcall reject data)))))))

;;;; URL/web utils

(declare-function dom-text "dom")
(declare-function dom-by-tag "dom")

(defun im-url-parse-title ()
  (dom-text (car (dom-by-tag (libxml-parse-html-region (point-min) (point-max)) 'title))))

(defun im-url-get-title (url)
  "Get title of the URL."
  (with-current-buffer (url-retrieve-synchronously url :silent :inhibit-cookies)
    (im-url-parse-title)))

(defun im-url-get-title-async (url cb)
  "Get title of the URL, call CB with it."
  (url-retrieve
   url
   (lambda (_status)
     (funcall cb (im-url-parse-title))
     (kill-buffer))
   nil :silent :inhibit-cookies))

(defmacro with-default-browser (&rest body)
  `(let* ((browse-url-handlers nil)
          (browse-url-browser-function browse-url-secondary-browser-function))
     ,@body))

(defun im-json-encode-and-show (obj)
  "Show given elisp OBJ as pretty printed JSON."
  (switch-to-buffer-other-window (get-buffer-create "*raw-pretty*"))
  (insert (json-encode obj))
  (json-pretty-print-buffer)
  (json-ts-mode))

(defun im-url? (url)
  "Check if given URL is really an URL or not."
  (or (s-match "^\\(https?\\|file\\)://\\|www." url)
      (s-match "\\.\\(org\\|net\\|com\\)$" url)))

(defun im-check-internet-connection (&optional url)
  "Return t if there is an active internet connection.
If optional URL is provided, try to reach that host instead of the default.
May return false on slow connections.  Checks block for at most 1 second."
  ;; Just use GNU netcat
  (= 0 (call-process "nc" nil nil nil "-w" "1" "-z" (or url "isamert.net") "80")))

;;;; File operations

(defun im-latest-file (&optional path)
  "Get latest file in PATH."
  (car (directory-files (or path default-directory) 'full "^\\([^.]\\|\\.[^.]\\|\\.\\..\\)" #'file-newer-than-file-p)))

(cl-defun im-directory-files-recursively (dir &key (regexp ".*") (max-depth 8) absolute-path)
  "Faster alternative to `directory-files-recursively'.
Uses `fd' so that it automatically respects .gitignore etc."
  (let ((default-directory dir))
    (->>
     (format
      "fd '%s' '%s' --hidden --type file --maxdepth %s %s"
      regexp
      (if absolute-path
          (expand-file-name dir)
        "./")
      max-depth
      (if absolute-path "--absolute-path" "--relative-path"))
     (shell-command-to-string)
     (s-trim)
     (s-split "\n"))))


(defun im-encode-image-base64 (path)
  (let* ((type (nth 1 (s-match ".*\\.\\(jpg\\|jpeg\\|png\\)" path)))
         (base64 (with-temp-buffer
                   (let ((coding-system-for-read 'no-conversion))
                     (insert-file-contents path)
                     (base64-encode-region (point-min) (point-max) t)
                     (buffer-string)))))
    (format "data:image/%s;base64,%s" type base64)))

;;;; Git

(declare-function lab-git-clone "lab")
(declare-function alert "alert")

(cl-defun im-git-temp-clone (url &key
                                 on-success
                                 (on-fail
                                  (lambda ()
                                    (alert "Cloning failed!" :title "im-git-temp-clone"))))
  "Clone URL into a temp directory and run ON-SUCCESS inside it."
  (let ((dir (make-temp-file "im_temp_git_dir" t)))
    (lab-git-clone
     url
     dir
     :shallow t
     :callback
     (lambda (success?)
       (if success?
           (let ((default-directory (f-join dir (file-name-base url))))
             (funcall on-success))
         (funcall on-fail))))))

;;;; Interactive utilities

(defalias 'im-generate-random-string #'im-insert-random-string)
(defalias 'im-generate-random-id #'im-insert-random-string)
(defun im-insert-random-string ()
  "Generate a 7 character random string.
Useful for the cases where I need to reference stuff inside a
file/project etc."
  (interactive)
  (let ((chars "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789")
        (string ""))
    (dotimes (_ 7 string)
      (setq string (concat string (string (aref chars (random (length chars)))))))
    (insert string)))

;; TODO: Formalize the notation, something like "ref:<id>" and
;; "def:<id>" and have a function that finds this specific id in the
;; current project.

;;;; CSV

(defun im-parse-csv (csv)
  "Parse CSV into an elisp object.

CSV is a string that contains the csv data.  The first line should be
the header line."
  (let* ((parsed (parse-csv-string-rows csv ?\, ?\" "\n"))
         (headers (car (-take 1 parsed)))
         (data (-drop 1 parsed)))
    (--map (-zip-pair headers it) data)))

(defun im-parse-csv-buffer ()
  "Parse a CSV buffer into an elisp list and inspect it."
  (interactive)
  (im-inspect (im-parse-csv (buffer-substring-no-properties (point-min) (point-max)))))

(autoload 'parse-csv-string-rows "parse-csv")

;;;; User interface (tabs)

(defun im-tab-bar-current-tab-name ()
  "Get current tab's name."
  (let* ((tabs (funcall tab-bar-tabs-function))
         (tab-number (or current-prefix-arg
                         (1+ (tab-bar--current-tab-index tabs))))
         (tab-name (alist-get 'name (nth (1- tab-number) tabs))))
    tab-name))

;;;; Web search

;; (defvar im-kagi-token)
;; (defvar im-brave-token)

(defun im-brave-search (query &key freshness search-lang success error)
  (im-request
    "https://api.search.brave.com/res/v1/web/search"
    :q query
    :text_decorations "false"
    :freshness freshness
    :search_lang search-lang
    :-headers `(:X-Subscription-Token ,im-brave-token)
    :-on-success success
    :-on-error error))

(defun im-kagi--extract-result (node)
  "Extract a single search result NODE into an alist."
  (let* ((title-node (or (car (dom-by-class node "__sri-title-box"))
                         (car (dom-by-class node "__srgi-title"))))
         (link-node  (car (dom-by-tag title-node 'a)))
         (desc-node  (car (dom-by-class node "__sri-desc"))))
    (when link-node
      `((title       . ,(s-trim (s-replace-regexp "\n[\t ]+" " " (dom-texts link-node))))
        (url         . ,(s-trim (s-replace-regexp "\n[\t ]+" " " (dom-attr link-node 'href))))
        (description . ,(when desc-node (s-replace-regexp
                                         "\n[\t ]+" " "
                                         (string-trim (dom-texts desc-node)))))))))

(cl-defun im-kagi-search (term &key success error)
  (im-request "https://kagi.com/html/search"
    :token im-kagi-token
    :q term
    :-raw
    (lambda ()
      (let* ((dom (libxml-parse-html-region (point-min) (point-max)))
             (results (dom-by-class dom "search-result")))
        (-flatten-n
         1
         (mapcar (lambda (res)
                   (let ((main (im-kagi--extract-result res))
                         (groups (dom-by-class res "__srgi")))
                     (delq nil (cons main (mapcar #'im-kagi--extract-result groups)))))
                 results))))
    :-on-success success
    :-on-error error))

;;;; Colors

(defun im-color-lighten (color percent)
  "Lighten COLOR by PERCENT using HSL lightness adjustment.
Negative PERCENT values darken the color."
  (apply #'color-rgb-to-hex
         (append (color-name-to-rgb
                  (color-lighten-name color percent)) '(2))))

(defun im-alternative-bg-color ()
  "Return a slightly contrasting background color for visual separation.
This is useful for highlighting regions, alternating rows, or creating
subtle visual distinction from the main background."
  (let ((bg (face-background 'default)))
    (if (eq (frame-parameter nil 'background-mode) 'dark)
        (im-color-lighten bg 40)
      (im-color-lighten bg -3))))

;;;; vtable

(defun im-vtable-pretty-colors ()
  "Return alternating colors for vtable rows.
Return a (color color) list that can be used with :column-colors and
:row-colors.  Makes the tables more readable."
  `(,(alist-get 'background-color (frame-parameters)) ,(im-alternative-bg-color)))

;;;; im-spinner-mode

;; I use this to indicate progress. Just enable the mode and disable
;; it when the thing finishes.

(defvar im-spinner-frames '("▖" "▘" "▝" "▗")
  "List of frames for the spinner animation.")

(defvar im-spinner--index 0)
(defvar im-spinner--timer nil)

(defun im-spinner--tick ()
  (setq im-spinner--index (mod (1+ im-spinner--index) (length im-spinner-frames)))
  (force-mode-line-update t))

(defun im-spinner--modeline ()
  (concat " " (nth im-spinner--index im-spinner-frames)))

(define-minor-mode im-spinner-mode
  "Display a spinning indicator in the mode line."
  :global t
  :lighter (:eval (im-spinner--modeline))
  :group 'im
  (if im-spinner-mode
      (progn
        (setq im-spinner--index 0)
        (when im-spinner--timer (cancel-timer im-spinner--timer))
        (setq im-spinner--timer (run-with-timer 0 0.3 #'im-spinner--tick)))
    (when im-spinner--timer (cancel-timer im-spinner--timer) (setq im-spinner--timer nil))))

;;;; Footer

(provide 'im)
;;; im.el ends here
