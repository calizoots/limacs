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

;; stopping and restarting, with real processes

(defun my-test-task-wait (seconds until)
  (let ((end (+ (float-time) seconds)))
    (while (and (< (float-time) end) (not (funcall until)))
      (accept-process-output nil 0.05))
    (funcall until)))

(defun my-test-pid-alive-p (pid)
  (and pid (process-attributes pid)
       (not (equal (alist-get 'state (process-attributes pid)) "Z"))))

(ert-deftest task/stop-gets-what-the-leader-left-behind ()
  ;; npm quits on SIGTERM, node ignores it: node must still go
  (my-test-with-dir dir
    (let* ((my/task-stop-timeout 0.5)
           (pidfile (expand-file-name "child" dir))
           (task (my/task-start
                  :name "leaves-a-child" :directory dir
                  :command (list "sh" "-c"
                                 (format "sh -c 'trap \"\" TERM; while :; do sleep 0.1; done' & echo $! > %s; wait"
                                         pidfile)))))
      (should (my-test-task-wait 3 (lambda () (file-exists-p pidfile))))
      (my-test-task-wait 1 (lambda () (> (file-attribute-size (file-attributes pidfile)) 0)))
      (let ((child (string-to-number (with-temp-buffer (insert-file-contents pidfile) (buffer-string)))))
        (should (my-test-pid-alive-p child))
        (my/task-cancel task)
        (should (eq (my/task-status task) 'cancelled))
        (should-not (my/task-stopped-p task))             ; still going
        (should (my-test-task-wait 5 (lambda () (my/task-stopped-p task))))
        (should-not (my-test-pid-alive-p child))
        (should-not (my/task--group-exists-p (my/task-group task)))
        (my/task-delete task)))))

(ert-deftest task/a-restart-waits-for-the-old-run-to-go ()
  (my-test-with-dir dir
    (let* ((old (my/task-start
                 :name "slow-to-stop" :directory dir
                 ;; takes a second to shut down, like a server freeing its port
                 :command (list "sh" "-c" "trap 'sleep 1; exit 0' TERM; while :; do sleep 0.1; done")))
           (old-gone-when-new-ran nil)
           (new nil)
           (watch (lambda (task)
                    (when (and new (eq task new) (eq (my/task-status task) 'running))
                      (setq old-gone-when-new-ran (my/task-stopped-p old))))))
      (should (my-test-task-wait 2 (lambda () (my/task-live-p old))))
      (add-hook 'my/task-changed-hook watch)
      (unwind-protect
          (progn
            (setq new (my/task-restart old))
            (should (eq (my/task-status new) 'pending))  ; waiting, not racing
            (should (my-test-task-wait 6 (lambda () (my/task-live-p new))))
            (should old-gone-when-new-ran)
            (my/task-cancel new)
            (should (my-test-task-wait 6 (lambda () (my/task-stopped-p new)))))
        (remove-hook 'my/task-changed-hook watch)))))

(ert-deftest task/stopped-while-waiting-it-never-starts ()
  (my-test-with-dir dir
    (let* ((old (my/task-start :name "old" :directory dir
                               :command (list "sh" "-c" "trap 'sleep 1; exit 0' TERM; while :; do sleep 0.1; done")))
           new)
      (should (my-test-task-wait 2 (lambda () (my/task-live-p old))))
      (setq new (my/task-restart old))
      (my/task-cancel new)
      (should (eq (my/task-status new) 'cancelled))
      (my-test-task-wait 4 (lambda () (my/task-stopped-p old)))
      (my-test-task-wait 0.5 #'ignore)
      (should-not (my/task-process new)))))

(ert-deftest task/a-group-that-isnt-ours-is-left-alone ()
  ;; no live process leads a session with this number
  (let ((free (cl-loop for n from 4000000 below 4100000
                       unless (process-attributes n) return n))
        (sent nil))
    (cl-letf (((symbol-function 'signal-process)
               (lambda (pid sig &rest _) (unless (eq sig 0) (setq sent (list pid sig))) -1)))
      (my/task--signal-group free 'SIGKILL))
    (should-not sent)
    (should-not (my/task--group-is-ours-p free))))

;;; test-task.el ends here
