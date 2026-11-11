;;; tests/test-session-parts.el  -*- lexical-binding: t; -*-

;; sessions keep more than windows: parts

(require 'my-session)
(require 'buffers)
(require 'my-run)

(ert-deftest session/parts-save-and-restore ()
  (let ((my/session-parts nil) (got nil))
    (my/session-define-part 'test :save (lambda () '(:x 1)) :restore (lambda (d) (setq got d))
                            :describe (lambda (d) (format "x is %s" (plist-get d :x))))
    (my/session-define-part 'empty :save (lambda () nil) :restore #'ignore)
    (let ((parts (my/session--save-parts)))
      ;; parts with nothing to keep are left out
      (should (equal parts '((test :x 1))))
      (my/session--restore-parts (list :parts parts) 'after)
      (should (equal got '(:x 1)))
      (should (equal (my/session--part-words (list :parts parts)) '("x is 1"))))))

(ert-deftest session/a-failing-part-doesnt-stop-the-rest ()
  (let ((my/session-parts nil) (got nil))
    (my/session-define-part 'bad :save (lambda () (error "boom")) :restore (lambda (_) (error "boom")))
    (my/session-define-part 'good :save (lambda () 'ok) :restore (lambda (d) (setq got d)))
    (let ((parts (my/session--save-parts)))
      (should (equal parts '((good . ok))))
      (my/session--restore-parts (list :parts '((bad . 1) (good . ok))) 'after)
      (should (eq got 'ok)))))

(ert-deftest session/parts-restore-before-or-after-tabs ()
  (let ((my/session-parts nil) (order nil))
    (my/session-define-part 'early :when 'before :save #'ignore :restore (lambda (_) (push 'early order)))
    (my/session-define-part 'late :save #'ignore :restore (lambda (_) (push 'late order)))
    (let ((data (list :parts '((early . 1) (late . 1)))))
      (my/session--restore-parts data 'before)
      (should (equal order '(early)))
      (my/session--restore-parts data 'after)
      (should (equal order '(late early))))))

(ert-deftest session/scratch-text-comes-back ()
  (let ((name "*scratch: session-test*"))
    (unwind-protect
        (progn
          (with-current-buffer (get-buffer-create name)
            (lisp-interaction-mode)
            (insert "(+ 1 2) ; kept"))
          (let ((kept (my/scratch--session-save)))
            (should (seq-find (lambda (e) (equal (plist-get e :name) name)) kept))
            (kill-buffer name)
            (my/scratch--session-restore kept)
            (with-current-buffer name
              (should (equal (buffer-string) "(+ 1 2) ; kept"))
              (should (derived-mode-p 'lisp-interaction-mode)))
            ;; but never over something written since
            (with-current-buffer name (erase-buffer) (insert "newer"))
            (my/scratch--session-restore kept)
            (with-current-buffer name (should (equal (buffer-string) "newer")))))
      (when (get-buffer name) (kill-buffer name)))))

(ert-deftest session/other-scratch-buffers-reopen-in-their-windows ()
  (let ((name "*scratch: rust*"))
    (unwind-protect
        (progn
          (get-buffer-create name)
          (should (equal (my/session--describe (get-buffer name)) (list 'scratch name)))
          (should (eq (my/session--recreate (list 'scratch name)) (get-buffer name))))
      (kill-buffer name))))

(ert-deftest session/servers-start-again-only-when-asked ()
  (my-test-with-dir root
    (let ((started nil))
      (cl-letf (((symbol-function 'my/run-start) (lambda (spec r) (push (cons (plist-get spec :name) r) started))))
        (let ((servers (list (list :root root :name "dev" :command '("npm" "run" "dev")))))
          (let ((my/session-restart-servers nil)) (my/run--session-restore servers))
          (should-not started)
          (let ((my/session-restart-servers t)) (my/run--session-restore servers))
          (should (equal started (list (cons "dev" root)))))))))

(ert-deftest session/old-sessions-still-load ()
  ;; version 1 files have no :parts
  (should-not (my/session--restore-parts '(:version 1 :tabs nil) 'after))
  (should-not (my/session--part-paths '(:version 1))))

;;; test-session-parts.el ends here
