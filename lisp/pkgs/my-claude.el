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

(defun my/claude--project-root (fn)
  "The tab's project root when there is one, else what FN finds."
  (if-let ((root (and (fboundp 'my/project-root) (my/project-root))))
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
        (funcall (nth 4 (assq start my/claude-starts)))))))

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
