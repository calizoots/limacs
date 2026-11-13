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
;; settings file (--settings) with a hook that, after each Edit, Write
;; or MultiEdit, drops what it did in a folder this Emacs watches.  Your
;; own Claude settings aren't touched, and Claude started elsewhere
;; doesn't have the hook.  A Claude already running needs a restart.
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
    (format "f=%s/$(date +%%s%%N)-$$; cat > \"$f.tmp\" && mv \"$f.tmp\" \"$f.json\"; exit 0" dir)))

(defun my/claude-follow--write-settings ()
  "Make the spool and the settings file that points Claude's hook at it."
  (make-directory my/claude-follow--spool t)
  (set-file-modes my/claude-follow--spool #o700)
  (with-temp-file (my/claude-follow--settings-file)
    (insert (json-encode
             `((hooks
                (PostToolUse
                 . [((matcher . "Edit|Write|MultiEdit|NotebookEdit")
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

(defun my/claude-follow--edit (event)
  "What to show for one hook EVENT: (FILE . NEW-TEXTS), NEW-TEXTS being
the strings it put in (t: the whole file was written)."
  (let* ((input (alist-get 'tool_input event))
         (file (alist-get 'file_path input))
         (tool (alist-get 'tool_name event)))
    (when (stringp file)
      (cons file
            (pcase tool
              ("Edit" (list (alist-get 'new_string input)))
              ("MultiEdit" (mapcar (lambda (e) (alist-get 'new_string e)) (alist-get 'edits input)))
              ("Write" t)
              (_ nil))))))

(defun my/claude-follow--spooled (event)
  "file-notify callback: an edit landed in the spool."
  (pcase event
    (`(,_ ,(or 'created 'renamed 'changed) ,file . ,rest)
     (let ((file (if (eq (nth 1 event) 'renamed) (car rest) file)))
       (when (and (stringp file) (string-suffix-p ".json" file) (file-exists-p file))
         (when-let* ((data (my/claude-follow--read file))
                     (edit (my/claude-follow--edit data)))
           (when my/claude-follow-mode
             (setq my/claude-follow--queue (append my/claude-follow--queue (list edit)))
             (unless my/claude-follow--timer (my/claude-follow--next)))))))))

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

(defun my/claude-follow--regions (buffer texts)
  "Where in BUFFER each of TEXTS is now: a list of (BEG . END)."
  (with-current-buffer buffer
    (if (eq texts t)
        (list (cons (point-min) (point-max)))
      (save-excursion
        (delq nil
              (mapcar (lambda (text)
                        (when (and (stringp text) (not (string-empty-p text)))
                          (goto-char (point-min))
                          (when (search-forward text nil t)
                            (cons (match-beginning 0) (match-end 0)))))
                      texts))))))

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
      (let* ((buffer (my/claude-follow--fresh-buffer file))
             (regions (my/claude-follow--regions buffer texts))
             (frame (my/claude-follow--frame))
             (code (my/claude-follow--code-window frame))
             (shown (get-buffer-window buffer frame))
             ;; you're typing in the code window: leave it alone
             (busy (and code (eq code (frame-selected-window frame))
                        (eq frame (selected-frame))
                        (not (eq (window-buffer code) buffer))))
             (window (or shown (and (not busy) code))))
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
    (my/claude-follow--unlight))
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
