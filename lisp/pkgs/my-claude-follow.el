;;; pkgs/my-claude-follow.el  -*- lexical-binding: t; -*-

;; watch Claude edit: each file it changes shows up, the change lit

;; With following on (the eye on Claude's title bar, or SPC a f), every
;; edit Claude makes opens in the code window, scrolled to the change,
;; with what changed lit up for a couple of seconds.  Edits that come
;; quicker than that wait their turn (and go quicker when they pile up),
;; so each can be seen.
;;
;; While you're typing in the code window yourself it isn't taken from
;; you: a file already on screen still lights up, others are just named
;; in the echo area.
;;
;; How it hears about edits: Claude started from Emacs gets an extra
;; settings file (--settings) with a hook that, after each Edit, Write,
;; MultiEdit or shell command, drops what it did in a folder this Emacs
;; watches.  Your own Claude settings aren't touched, and Claude started
;; elsewhere doesn't have the hook.  A Claude already running needs a
;; restart.
;;
;; What changed: an edit's new text is found in the file; otherwise (a
;; whole file written, or a shell command: sed, a script, a formatter,
;; whose changed files git status names) it's what differs from the
;; text the buffer had, or failing that git's diff of the file.
;;
;; Keys
;; ---------------------------------------------------------------------
;;   SPC a f   follow Claude's edits on / off (also the eye on its title bar)

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'filenotify)
(require 'json)

(declare-function evil-define-key "evil-core")
(declare-function my/tab--mix "tabs")
(declare-function my/tab--face-color "tabs")
(declare-function my/activity--sidebar-p "activity-bar")
(declare-function my/panel-decorate "activity-bar")

(defvar claude-code-ide-cli-extra-flags)
(defvar my/claude-follow-mode)
(declare-function my/settings-set "settings-page")

(defvar my/claude-follow-seconds 2.5
  "How long each edit stays in view (and lit) before the next one.")

(defvar my/claude-follow-quick-seconds 1.0
  "How long each one stays when several are waiting.")

(defface my/claude-follow-change '((t :inherit diff-added :extend t))
  "What Claude just changed.")

;;; the hook that tells this Emacs
;; ---------------------------------------------------------------------

(defvar my/claude-follow--spool
  (file-name-as-directory
   (expand-file-name (format "emacs-claude-edits-%d" (emacs-pid)) temporary-file-directory))
  "Where Claude's hook drops what it edited, one JSON file per edit.")

(defun my/claude-follow--settings-file ()
  "Beside the spool, not in it: everything in there is an edit."
  (concat (directory-file-name my/claude-follow--spool) "-settings.json"))

(defun my/claude-follow--hook-command ()
  "The shell command Claude runs after an edit: its input, into the spool.
Written to a .tmp name and moved, so Emacs never reads half a file."
  (let ((dir (shell-quote-argument (directory-file-name my/claude-follow--spool))))
    ;; nothing while following is off (no on file): no notes pile up
    (format "d=%s; [ -e \"$d/on\" ] || exit 0; f=$d/$(date +%%s%%N)-$$; cat > \"$f.tmp\" && mv \"$f.tmp\" \"$f.json\"; exit 0"
            dir)))

(defun my/claude-follow--on-file ()
  (expand-file-name "on" my/claude-follow--spool))

(defun my/claude-follow--write-settings ()
  "Make the spool and the settings file that points Claude's hook at it."
  (make-directory my/claude-follow--spool t)
  (set-file-modes my/claude-follow--spool #o700)
  (with-temp-file (my/claude-follow--settings-file)
    (insert (json-encode
             `((hooks
                (PostToolUse
                 . [((matcher . "Edit|Write|MultiEdit|NotebookEdit|Bash")
                     (hooks . [((type . "command")
                                (command . ,(my/claude-follow--hook-command)))]))])))))))

(defun my/claude-follow--flag ()
  (concat "--settings " (shell-quote-argument (my/claude-follow--settings-file))))

(defun my/claude-follow--add-flag ()
  "Every Claude started from here loads the settings file."
  (let ((flag (my/claude-follow--flag))
        (flags (or claude-code-ide-cli-extra-flags "")))
    (unless (string-search flag flags)
      (setq claude-code-ide-cli-extra-flags (string-trim (concat flags " " flag))))))

(defun my/claude-follow--cleanup ()
  (ignore-errors (delete-directory my/claude-follow--spool t))
  (ignore-errors (delete-file (my/claude-follow--settings-file))))

(add-hook 'kill-emacs-hook #'my/claude-follow--cleanup)

;;; hearing about edits
;; ---------------------------------------------------------------------

(defvar my/claude-follow--watch nil)
(defvar my/claude-follow--queue nil "Edits waiting to be shown, oldest first.")
(defvar my/claude-follow--timer nil "Runs while an edit is in view.")
(defvar my/claude-follow--overlays nil)

(defun my/claude-follow--read (file)
  "The edit in FILE as an alist, and FILE gone; nil if it can't be read."
  (prog1 (ignore-errors
           (with-temp-buffer
             (insert-file-contents file)
             (json-parse-buffer :object-type 'alist :array-type 'list
                                :null-object nil :false-object nil)))
    (ignore-errors (delete-file file))))

(defvar my/claude-follow--seen (make-hash-table :test #'equal)
  "File -> its modification time when last shown, so a command that
didn't touch it again doesn't bring it back.")

(defvar my/claude-follow-command-window 20
  "After a shell command, files changed in the last this many seconds
count as its doing.")

(defun my/claude-follow--changed-files (dir)
  "Files in DIR's git repository changed in the last few seconds (by a
shell command: sed, a script, a formatter) and not shown since."
  (let ((default-directory (file-name-as-directory dir))
        (now (float-time))
        (files '()))
    (with-temp-buffer
      (when (zerop (call-process "git" nil t nil "status" "--porcelain=v1" "-z"
                                 "--untracked-files=all"))
        ;; the root from DIR as spelled (--show-toplevel resolves links: /var is /private/var on a mac)
        (let ((root (expand-file-name (string-trim (shell-command-to-string "git rev-parse --show-cdup")))))
          (dolist (entry (split-string (buffer-string) "\0" t))
            (when (> (length entry) 3)
              (let* ((file (expand-file-name (substring entry 3) root))
                     (mtime (and (file-regular-p file)
                                 (float-time (file-attribute-modification-time
                                              (file-attributes file))))))
                (when (and mtime (< (- now mtime) my/claude-follow-command-window)
                           (not (equal (gethash file my/claude-follow--seen) mtime)))
                  (push file files))))))))
    (nreverse files)))

(defun my/claude-follow--edits (event)
  "What to show for one hook EVENT: a list of (FILE . NEW-TEXTS),
NEW-TEXTS being the strings it put in, or `diff' (find what changed)."
  (let* ((input (alist-get 'tool_input event))
         (file (alist-get 'file_path input))
         (tool (alist-get 'tool_name event)))
    (if (equal tool "Bash")
        (when-let ((dir (alist-get 'cwd event)))
          (when (file-directory-p dir)
            (mapcar (lambda (f) (cons f 'diff)) (my/claude-follow--changed-files dir))))
      (when (stringp file)
        (list (cons file
                    (pcase tool
                      ("Edit" (list (alist-get 'new_string input)))
                      ("MultiEdit" (mapcar (lambda (e) (alist-get 'new_string e))
                                           (alist-get 'edits input)))
                      (_ 'diff))))))))

(defun my/claude-follow--spooled (event)
  "file-notify callback: an edit landed in the spool."
  (pcase event
    (`(,_ ,(or 'created 'renamed 'changed) ,file . ,rest)
     (let ((file (if (eq (nth 1 event) 'renamed) (car rest) file)))
       (when (and (stringp file) (string-suffix-p ".json" file) (file-exists-p file))
         (when-let* ((data (my/claude-follow--read file))
                     (edits (and my/claude-follow-mode (my/claude-follow--edits data))))
           (setq my/claude-follow--queue (append my/claude-follow--queue edits))
           (unless my/claude-follow--timer (my/claude-follow--next))))))))

(defvar my/claude-follow--poll-timer nil
  "Looks in the spool every second when the folder can't be watched.")

(defun my/claude-follow--poll ()
  (dolist (file (directory-files my/claude-follow--spool t "\\.json\\'"))
    (my/claude-follow--spooled (list nil 'created file))))

(defun my/claude-follow--drain ()
  "Edits already in the spool (from before the watch) are dropped."
  (dolist (file (directory-files my/claude-follow--spool t "\\.json\\'"))
    (ignore-errors (delete-file file))))

;;; showing them
;; ---------------------------------------------------------------------

(defun my/claude-follow--frame ()
  "The frame to show edits in: this one, or the main one when this is a
panel's own window (Claude popped out)."
  (if (frame-parameter nil 'my/panel-frame)
      (or (seq-find (lambda (f) (and (frame-visible-p f)
                                     (not (frame-parameter f 'my/panel-frame))
                                     (not (frame-parameter f 'parent-frame))))
                    (frame-list))
          (selected-frame))
    (selected-frame)))

(defun my/claude-follow--code-window (frame)
  "FRAME's code window used last (not a panel, the tree or Claude)."
  (let ((windows (seq-filter
                  (lambda (w)
                    (not (or (window-parameter w 'window-side)
                             (window-dedicated-p w)
                             (and (fboundp 'my/activity--sidebar-p) (my/activity--sidebar-p w))
                             (string-prefix-p "*claude-code[" (buffer-name (window-buffer w))))))
                  (window-list frame 'nomini))))
    (car (sort windows (lambda (a b) (> (window-use-time a) (window-use-time b)))))))

(defun my/claude-follow--fresh-buffer (file)
  "FILE's buffer, read again from disk unless you have unsaved changes."
  (let ((buffer (find-file-noselect file t)))
    (with-current-buffer buffer
      (unless (or (buffer-modified-p) (verify-visited-file-modtime buffer))
        (let ((inhibit-message t))
          (revert-buffer t t t))))
    buffer))

(defun my/claude-follow--diff-region (old)
  "Where the current buffer differs from OLD (its text before): (BEG . END),
or nil when they're the same."
  (let* ((new (buffer-substring-no-properties (point-min) (point-max)))
         (same (compare-strings old nil nil new nil nil)))
    (unless (eq same t)
      (let* ((prefix (1- (abs same)))
             (o (length old)) (n (length new))
             (suffix 0))
        (while (and (< suffix (- (min o n) prefix))
                    (eq (aref old (- o suffix 1)) (aref new (- n suffix 1))))
          (setq suffix (1+ suffix)))
        (let ((beg (+ (point-min) prefix))
              (end (+ (point-min) (- n suffix))))
          ;; only deleted: light the line it was taken from
          (if (> end beg)
              (cons beg end)
            (save-excursion
              (goto-char beg)
              (cons (line-beginning-position) (min (point-max) (1+ (line-end-position)))))))))))

(defun my/claude-follow--git-regions (file)
  "FILE's changed lines by git (its uncommitted changes): (BEG . END)s."
  (let ((default-directory (file-name-directory file))
        (lines '()))
    (with-temp-buffer
      (when (zerop (call-process "git" nil t nil "diff" "-U0" "--no-color" "--"
                                 (file-name-nondirectory file)))
        (goto-char (point-min))
        (while (re-search-forward "^@@ -[0-9,]+ \\+\\([0-9]+\\)\\(?:,\\([0-9]+\\)\\)? @@" nil t)
          (push (cons (string-to-number (match-string 1))
                      (if (match-string 2) (string-to-number (match-string 2)) 1))
                lines))))
    (save-excursion
      (delq nil
            (mapcar (pcase-lambda (`(,line . ,count))
                      (goto-char (point-min))
                      (forward-line (1- (max line 1)))
                      (let ((beg (point)))
                        (forward-line (max count 1))
                        (and (> (point) beg) (cons beg (point)))))
                    (nreverse lines))))))

(defun my/claude-follow--regions (buffer texts old)
  "Where in BUFFER each of TEXTS is now: a list of (BEG . END).  When
TEXTS is `diff' or none of them is found: what differs from OLD (the
text before, if the file was open), else what git says changed."
  (with-current-buffer buffer
    (or (and (listp texts)
             (save-excursion
               (delq nil
                     (mapcar (lambda (text)
                               (when (and (stringp text) (not (string-empty-p text)))
                                 (goto-char (point-min))
                                 (when (search-forward text nil t)
                                   (cons (match-beginning 0) (match-end 0)))))
                             texts))))
        (let ((region (and old (my/claude-follow--diff-region old))))
          (and region (list region)))
        (and buffer-file-name (my/claude-follow--git-regions buffer-file-name)))))

(defun my/claude-follow--unlight ()
  (mapc #'delete-overlay my/claude-follow--overlays)
  (setq my/claude-follow--overlays nil))

(defun my/claude-follow--light (buffer regions)
  (with-current-buffer buffer
    (dolist (region regions)
      (let ((ov (make-overlay (car region) (cdr region))))
        (overlay-put ov 'face 'my/claude-follow-change)
        (overlay-put ov 'priority 50)
        (push ov my/claude-follow--overlays)))))

(defun my/claude-follow--show (edit)
  "Bring EDIT into view and light it up."
  (pcase-let* ((`(,file . ,texts) edit))
    (when (file-readable-p file)
      (let* ((open (get-file-buffer file))
             ;; its text before, while it's still the old one
             (old (and open (not (verify-visited-file-modtime open))
                       (with-current-buffer open
                         (buffer-substring-no-properties (point-min) (point-max)))))
             (buffer (my/claude-follow--fresh-buffer file))
             (regions (my/claude-follow--regions buffer texts old))
             (frame (my/claude-follow--frame))
             (code (my/claude-follow--code-window frame))
             (shown (get-buffer-window buffer frame))
             ;; you're typing in the code window: leave it alone
             (busy (and code (eq code (frame-selected-window frame))
                        (eq frame (selected-frame))
                        (not (eq (window-buffer code) buffer))))
             (window (or shown (and (not busy) code))))
        (puthash file (float-time (file-attribute-modification-time (file-attributes file)))
                 my/claude-follow--seen)
        (my/claude-follow--light buffer regions)
        (if (not window)
            (message "Claude edited %s" (file-relative-name file))
          (unless (eq (window-buffer window) buffer)
            (set-window-buffer window buffer))
          (when regions
            (let ((start (car (car regions))))
              (with-selected-window window
                (goto-char start)
                ;; the change a third of the way down, with some room above
                (recenter (max 0 (/ (window-body-height) 3)))))))))))

(defun my/claude-follow--next ()
  "Show the next waiting edit, or stop when there's none."
  (my/claude-follow--unlight)
  (setq my/claude-follow--timer nil)
  (when-let ((edit (pop my/claude-follow--queue)))
    (condition-case err
        (my/claude-follow--show edit)
      (error (message "Following Claude: %s" (error-message-string err))))
    (setq my/claude-follow--timer
          (run-at-time (if my/claude-follow--queue
                           my/claude-follow-quick-seconds
                         my/claude-follow-seconds)
                       nil #'my/claude-follow--next))))

;;; on and off
;; ---------------------------------------------------------------------

(defun my/claude-follow--apply-theme (&rest _)
  (when (fboundp 'my/tab--mix)
    (let ((bg (my/tab--face-color 'default :background "#1e1f22"))
          (green (my/tab--face-color 'success :foreground "#6aab73")))
      (set-face-attribute 'my/claude-follow-change nil
                          :background (my/tab--mix green bg 0.22) :inherit 'unspecified))))

(define-minor-mode my/claude-follow-mode
  "Show each file Claude edits, with the change lit up."
  :global t :init-value nil :group 'convenience
  (if my/claude-follow-mode
      (progn
        (my/claude-follow--write-settings)
        (my/claude-follow--drain)
        (with-temp-file (my/claude-follow--on-file))   ; the hook writes now
        (unless (or my/claude-follow--watch my/claude-follow--poll-timer)
          (setq my/claude-follow--watch
                (ignore-errors (file-notify-add-watch my/claude-follow--spool '(change)
                                                      #'my/claude-follow--spooled)))
          (unless my/claude-follow--watch
            (setq my/claude-follow--poll-timer (run-at-time 1 1 #'my/claude-follow--poll)))))
    (when my/claude-follow--watch
      (ignore-errors (file-notify-rm-watch my/claude-follow--watch))
      (setq my/claude-follow--watch nil))
    (when my/claude-follow--poll-timer
      (cancel-timer my/claude-follow--poll-timer)
      (setq my/claude-follow--poll-timer nil))
    (when my/claude-follow--timer (cancel-timer my/claude-follow--timer))
    (setq my/claude-follow--timer nil
          my/claude-follow--queue nil)
    (my/claude-follow--unlight)
    (ignore-errors (delete-file (my/claude-follow--on-file)))
    (my/claude-follow--drain))
  ;; the eye on Claude's title bar
  (when (fboundp 'my/panel-decorate)
    (dolist (frame (frame-list))
      (with-selected-frame frame (ignore-errors (my/panel-decorate)))))
  (when (called-interactively-p 'any)
    ;; remembered (Settings › Code)
    (when (fboundp 'my/settings-set)
      (ignore-errors (my/settings-set 'claude-follow my/claude-follow-mode)))
    (message "Following Claude's edits %s" (if my/claude-follow-mode "on" "off"))))

;; the hook is always passed, so following can be turned on mid-session
(my/claude-follow--write-settings)
(with-eval-after-load 'claude-code-ide
  (my/claude-follow--add-flag))

;; on at startup when Settings says so (it may have been set before this loaded)
(when my/claude-follow-mode (my/claude-follow-mode 1))

(my/claude-follow--apply-theme)
(dolist (fn '(load-theme enable-theme))
  (advice-add fn :after #'my/claude-follow--apply-theme))

(with-eval-after-load 'evil
  (evil-define-key 'normal 'global (kbd "<leader>af") #'my/claude-follow-mode))

(with-eval-after-load 'which-key
  (which-key-add-key-based-replacements "SPC a f" "follow Claude's edits"))

(provide 'my-claude-follow)

;;; my-claude-follow.el ends here
