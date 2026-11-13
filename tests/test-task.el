;;; tests/test-task.el  -*- lexical-binding: t; -*-

;; tasks: big logs open quickly, stopping and restarting

(require 'my-task)

(ert-deftest task/a-big-log-opens-without-reading-all-of-it ()
  (with-temp-buffer
    (my/task-log-mode)
    (let ((inhibit-read-only t))
      (dotimes (i 200000)
        (insert (format "   Compiling crate-%d v0.1.0 (/home/x/src/lib.rs:%d)\n" i i)))
      (insert "src/main.rs:10:5: error: mismatched types\n"))
    (should (eq buffer-undo-list t))       ; no history kept
    (let ((t0 (float-time)))
      (compilation--ensure-parse (point-max))
      (should (< (- (float-time) t0) 0.5)))
    ;; the error at the end is still a link
    (goto-char (point-max))
    (forward-line -1)
    (should (get-text-property (point) 'compilation-message))))

;;; test-task.el ends here
