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

;;; test-claude.el ends here
