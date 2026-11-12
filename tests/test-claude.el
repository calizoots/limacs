;;; tests/test-claude.el  -*- lexical-binding: t; -*-

;; Claude Code: starts in the project's root, the way you chose for it

(require 'my-claude)
(require 'claude-code-ide)

(ert-deftest claude/starts-in-the-project-root ()
  (cl-letf (((symbol-function 'my/project-root) (lambda () "/tmp/some-project")))
    (should (equal (claude-code-ide--get-working-directory) "/tmp/some-project/")))
  (cl-letf (((symbol-function 'my/project-root) (lambda () nil)))
    (let ((default-directory "/tmp/"))
      ;; no project: whatever the package finds itself
      (should (stringp (claude-code-ide--get-working-directory))))))

(ert-deftest claude/asks-once-per-project-then-remembers ()
  (let* ((my/claude-projects-file (expand-file-name "claude-projects.eld" my-test-sandbox))
         (asked 0) (ran '()) (key ?c)
         (dir nil))
    (ignore-errors (delete-file my/claude-projects-file))
    (cl-letf (((symbol-function 'my/project-root) (lambda () "/tmp/proj-a"))
              ((symbol-function 'claude-code-ide-mcp--sessions-for-project) (lambda (_) nil))
              ((symbol-function 'my/claude--has-conversation-p) (lambda (_) t))
              ((symbol-function 'read-multiple-choice)
               (lambda (_prompt choices &rest _) (cl-incf asked) (assq key choices)))
              ((symbol-function 'claude-code-ide-continue)
               (lambda () (setq dir default-directory) (push 'continue ran)))
              ((symbol-function 'claude-code-ide) (lambda () (push 'new ran))))
      (my/claude-open)
      (should (= asked 1))
      (should (equal dir "/tmp/proj-a/"))
      (my/claude-open)                    ; remembered: no question
      (should (= asked 1))
      (should (equal ran '(continue continue)))
      (setq key ?s)
      (my/claude-open t)                  ; C-u: asks again
      (should (= asked 2))
      (should (eq (car ran) 'new))
      (should (equal (my/claude--remembered) '(("/tmp/proj-a/" . new)))))))

(ert-deftest claude/continue-needs-a-conversation-to-carry-on ()
  (let* ((my/claude-projects-file (expand-file-name "claude-projects.eld" my-test-sandbox))
         (ran nil))
    (cl-letf (((symbol-function 'my/project-root) (lambda () "/tmp/proj-new"))
              ((symbol-function 'claude-code-ide-mcp--sessions-for-project) (lambda (_) nil))
              ((symbol-function 'my/claude--has-conversation-p) (lambda (_) nil))
              ((symbol-function 'my/claude--remembered) (lambda () '(("/tmp/proj-new/" . continue))))
              ((symbol-function 'claude-code-ide-continue) (lambda () (setq ran 'continue)))
              ((symbol-function 'claude-code-ide) (lambda () (setq ran 'new))))
      (my/claude-open)
      (should (eq ran 'new)))))

(ert-deftest claude/conversations-are-found-by-folder ()
  (let ((home (file-name-as-directory (expand-file-name "home" my-test-sandbox))))
    (make-directory (expand-file-name ".claude/projects/-work-my-app/" home) t)
    (with-temp-file (expand-file-name ".claude/projects/-work-my-app/x.jsonl" home))
    (let ((process-environment (cons (concat "HOME=" home) process-environment)))
      (should (my/claude--has-conversation-p "/work/my.app/"))
      (should-not (my/claude--has-conversation-p "/work/other/")))))

;;; test-claude.el ends here
