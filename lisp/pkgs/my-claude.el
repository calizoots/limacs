;;; pkgs/my-claude.el  -*- lexical-binding: t; -*-

;; run Claude Code inside Emacs and review its edits in ediff

;; Claude always starts in the root of the tab's project (not wherever
;; the buffer you're in happens to be).  The sparkle on the activity bar
;; (SPC a a) shows the project's Claude if it's running; if it isn't, it
;; starts it the way you chose for that project the first time:
;;
;;   c  continue the last conversation here
;;   r  resume one you pick
;;   s  start a new one
;;
;; The choice is remembered per project (var/claude-projects.eld);
;; C-u SPC a a asks again.
;;
;; Sessions keep Claude too: loading one starts it again in its project,
;; carrying on the conversation it was in (a new one if there was none).

(require 'cl-lib)
(require 'subr-x)

(declare-function my/project-root "projects")
(declare-function claude-code-ide "claude-code-ide")
(declare-function claude-code-ide-continue "claude-code-ide")
(declare-function claude-code-ide-resume "claude-code-ide")
(declare-function claude-code-ide-toggle "claude-code-ide")
(declare-function claude-code-ide-mcp--sessions-for-project "claude-code-ide-mcp")
(declare-function claude-code-ide--get-working-directory "claude-code-ide")
(declare-function my/activity-claude-p "activity-bar")
(declare-function evil-define-key "evil-core")

(use-package claude-code-ide
  :vc (:url "https://github.com/manzaltu/claude-code-ide.el" :rev :newest)
  :commands (claude-code-ide-menu claude-code-ide claude-code-ide-continue
             claude-code-ide-resume claude-code-ide-toggle)
  :custom
  (claude-code-ide-terminal-backend 'ghostel)
  :config
  (claude-code-ide-emacs-tools-setup))

;;; the project's root, always
;; ---------------------------------------------------------------------

(defvar my/claude--root nil "While set: the folder Claude starts in, whatever the tab.")

(defun my/claude--project-root (fn)
  "The tab's project root when there is one, else what FN finds."
  (if-let ((root (or my/claude--root (and (fboundp 'my/project-root) (my/project-root)))))
      (file-name-as-directory (expand-file-name root))
    (funcall fn)))

(with-eval-after-load 'claude-code-ide
  (advice-add 'claude-code-ide--get-working-directory :around #'my/claude--project-root))

;;; how each project starts
;; ---------------------------------------------------------------------

(defvar my/claude-projects-file (locate-user-emacs-file "var/claude-projects.eld")
  "Where each project's way of starting Claude is remembered.")

(defvar my/claude-starts
  '((continue ?c "continue" "the last conversation here" claude-code-ide-continue)
    (resume   ?r "resume"   "pick an earlier conversation" claude-code-ide-resume)
    (new      ?s "start new" "a fresh conversation" claude-code-ide))
  "Ways to start: (ID KEY LABEL WHAT COMMAND).")

(defun my/claude--remembered ()
  "Alist of (ROOT . START-ID)."
  (when (file-exists-p my/claude-projects-file)
    (ignore-errors
      (with-temp-buffer
        (insert-file-contents my/claude-projects-file)
        (read (current-buffer))))))

(defun my/claude--remember (root start)
  (let ((all (my/claude--remembered)))
    (setf (alist-get root all nil nil #'equal) start)
    (make-directory (file-name-directory my/claude-projects-file) t)
    (with-temp-file my/claude-projects-file
      (let ((print-length nil) (print-level nil))
        (prin1 all (current-buffer))
        (insert "\n")))))

(defun my/claude--ask (root)
  "Ask how ROOT's Claude starts (one key); remember and return its id."
  (let* ((answer (read-multiple-choice
                  (format "Claude in %s" (abbreviate-file-name root))
                  (mapcar (pcase-lambda (`(,_ ,key ,label ,what ,_)) (list key label what))
                          my/claude-starts)))
         (start (car (seq-find (lambda (s) (eq (nth 1 s) (car answer))) my/claude-starts))))
    (my/claude--remember root start)
    start))

(defun my/claude-open (&optional ask)
  "Show the project's Claude, or start it the way this project starts.
The first time (or with ASK, C-u) it asks how, with one key."
  (interactive "P")
  (require 'claude-code-ide)
  (let ((root (claude-code-ide--get-working-directory)))
    (if (claude-code-ide-mcp--sessions-for-project root)
        (claude-code-ide-toggle)
      (let* ((start (or (and (not ask)
                             (alist-get root (my/claude--remembered) nil nil #'equal))
                        (my/claude--ask root)))
             (default-directory root)
             ;; a prefix would also make it ask for an instance name
             (current-prefix-arg nil))
        ;; nothing to continue yet: a new one
        (when (and (eq start 'continue) (not (my/claude--has-conversation-p root)))
          (setq start 'new))
        (funcall (nth 4 (assq start my/claude-starts)))))))

(declare-function claude-code-ide--buffer-session "claude-code-ide")
(declare-function claude-code-ide--start-session "claude-code-ide")
(declare-function claude-code-ide-mcp-session-project-dir "claude-code-ide-mcp")
(declare-function claude-code-ide-mcp-session-buffer "claude-code-ide-mcp")

;;; sessions
;; ---------------------------------------------------------------------

(defun my/claude-root-of (buffer)
  "The folder BUFFER's Claude runs in, if BUFFER is a Claude terminal."
  (when (and (featurep 'claude-code-ide)
             (string-prefix-p "*claude-code[" (buffer-name buffer)))
    (when-let ((session (ignore-errors (claude-code-ide--buffer-session buffer))))
      (claude-code-ide-mcp-session-project-dir session))))

(defun my/claude--has-conversation-p (root)
  "Whether Claude has talked in ROOT before (so --continue has one to carry on)."
  (let ((dir (expand-file-name
              (replace-regexp-in-string "[^a-zA-Z0-9]" "-" (directory-file-name (expand-file-name root)))
              "~/.claude/projects/")))
    (and (file-directory-p dir) (directory-files dir nil "\\.jsonl\\'" t 1))))

(defun my/claude-session-buffer (root)
  "ROOT's Claude terminal: the running one, or a new one carrying on
the last conversation there.  Nothing is shown."
  (require 'claude-code-ide)
  (let ((root (file-name-as-directory (expand-file-name root))))
    (or (seq-some (lambda (session)
                    (let ((buffer (claude-code-ide-mcp-session-buffer session)))
                      (and (buffer-live-p buffer) buffer)))
                  (claude-code-ide-mcp--sessions-for-project root))
        (let ((my/claude--root root)
              (default-directory root)
              (current-prefix-arg nil))
          (save-window-excursion
            (claude-code-ide--start-session (my/claude--has-conversation-p root)))
          (seq-some (lambda (session)
                      (let ((buffer (claude-code-ide-mcp-session-buffer session)))
                        (and (buffer-live-p buffer) buffer)))
                    (claude-code-ide-mcp--sessions-for-project root))))))

;;; starting clean: in the project, not "in" the file you were looking at
;; ---------------------------------------------------------------------
;; When Claude connects it's told the file in front of you ("In file:
;; …" in its prompt, which a Backspace clears).  That file starts out
;; dismissed instead, as Backspace would: Claude opens in the project
;; with nothing attached; selecting a region or going to another file
;; tells it again, as usual.

(declare-function claude-code-ide-mcp-session-last-buffer "claude-code-ide-mcp")
(declare-function claude-code-ide-mcp-session-client "claude-code-ide-mcp")
(declare-function claude-code-ide-mcp-clear-selection "claude-code-ide-mcp")

(defvar my/claude-start-clean t
  "Non-nil: Claude opens without the file you were looking at attached.")

(defun my/claude--start-clean (session _ws)
  "Claude just connected: what it was told about the file in front of you
is cleared (as Backspace does), and that file stays dismissed."
  (when my/claude-start-clean
    ;; a moment later: after what the integration sends on connecting
    (run-at-time 1 nil
                 (lambda ()
                   (when (claude-code-ide-mcp-session-client session)
                     (claude-code-ide-mcp-clear-selection session)
                     (when-let* ((buffer (claude-code-ide-mcp-session-last-buffer session))
                                 (file (and (buffer-live-p buffer) (buffer-file-name buffer))))
                       ;; by slot name: the struct isn't loaded when this is
                       (setf (cl-struct-slot-value 'claude-code-ide-mcp-session 'dismissed-file session)
                             file)))))))

(with-eval-after-load 'claude-code-ide-mcp
  (advice-add 'claude-code-ide-mcp--on-open :after #'my/claude--start-clean))

(defun my/claude-toggle (&optional ask)
  "Hide Claude if it's showing in this tab, else `my/claude-open'."
  (interactive "P")
  (if-let ((windows (and (fboundp 'my/activity-claude-p) (my/activity-claude-p))))
      (mapc #'delete-window windows)
    (my/claude-open ask)))

(with-eval-after-load 'evil
  (evil-define-key 'normal 'global
    (kbd "<leader>ac") #'claude-code-ide-menu
    ;; show / hide it like the other panels (the sparkle on the bar)
    (kbd "<leader>aa") #'my/claude-toggle))

(provide 'my-claude)

;;; my-claude.el ends here
