;;; tests/test-update.el  -*- lexical-binding: t; -*-

;; updates from the other machine: the preview, then stash, rebase, pop

(require 'my-update)

(defmacro my-test-with-two-clones (mine theirs &rest body)
  "MINE and THEIRS: two clones of one remote, sharing a commit \"base\"
with f.txt (one / two / three).  MINE's main follows origin/main."
  (declare (indent 2))
  (let ((remote (make-symbol "remote")))
    `(my-test-with-dir ,remote
       (my-test-with-dir ,mine
         (my-test-with-dir ,theirs
           (my-test-git ,remote "init" "-q" "--bare" "-b" "main")
           (my-test-git ,mine "init" "-q" "-b" "main")
           (my-test-write ,mine "f.txt" "one\ntwo\nthree\n")
           (my-test-git ,mine "add" "-A")
           (my-test-git ,mine "commit" "-qm" "base")
           (my-test-git ,mine "remote" "add" "origin" ,remote)
           (my-test-git ,mine "push" "-q" "-u" "origin" "main")
           (my-test-git ,theirs "clone" "-q" ,remote ".")
           ,@body)))))

(defun my-test-commit-to (dir file content message &optional push)
  "Write CONTENT to DIR/FILE and commit it as MESSAGE (PUSH it too)."
  (my-test-write dir file content)
  (my-test-git dir "add" "-A")
  (my-test-git dir "commit" "-qm" message)
  (when push (my-test-git dir "push" "-q")))

(defun my-test-update-wait (done)
  "Wait (up to 10s) for DONE to say so."
  (let ((n 0))
    (while (and (not (funcall done)) (< n 200))
      (accept-process-output nil 0.05)
      (cl-incf n))))

(defun my-test-update-in (root)
  "Update ROOT as the preview's RET would, and wait for it."
  (with-temp-buffer
    (setq my/update--root root
          my/update--data (my/update--read root))
    (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
      (my/update-run)))
  (my-test-git-wait root))

(ert-deftest update/preview-lists-incoming-and-yours-and-sees-no-clash ()
  (my-test-with-two-clones mine theirs
    (my-test-commit-to theirs "f.txt" "ONE\ntwo\nthree\n" "theirs" t)
    (my-test-commit-to mine "f.txt" "one\ntwo\nTHREE\n" "mine")
    (my-test-git mine "fetch" "-q")
    (let ((d (my/update--read mine)))
      (should (equal (plist-get d :branch) "main"))
      (should (equal (plist-get d :upstream) "origin/main"))
      (should (equal (mapcar (lambda (c) (plist-get c :subject)) (plist-get d :incoming)) '("theirs")))
      (should (equal (mapcar (lambda (c) (plist-get c :subject)) (plist-get d :mine)) '("mine")))
      (should-not (plist-get d :conflicts))
      (should-not (plist-get d :dirty)))))

(ert-deftest update/preview-sees-a-clash-coming-and-touches-nothing ()
  (my-test-with-two-clones mine theirs
    (my-test-commit-to theirs "f.txt" "one\nTHEIRS\nthree\n" "theirs" t)
    (my-test-commit-to mine "f.txt" "one\nMINE\nthree\n" "mine")
    (my-test-git mine "fetch" "-q")
    (let ((head (my-test-git mine "rev-parse" "HEAD"))
          (d (my/update--read mine)))
      (should (equal (plist-get d :conflicts) '("f.txt")))
      ;; worked out without changing anything
      (should (equal (my-test-git mine "rev-parse" "HEAD") head))
      (should (string-empty-p (string-trim (my-test-git mine "status" "--porcelain")))))))

(ert-deftest update/preview-warns-when-your-unsaved-work-meets-the-update ()
  (my-test-with-two-clones mine theirs
    (my-test-commit-to theirs "f.txt" "one\nTHEIRS\nthree\n" "theirs" t)
    (my-test-write mine "f.txt" "one\nunsaved\nthree\n")
    (my-test-write mine "notes.txt" "new file\n")
    (my-test-git mine "fetch" "-q")
    (let ((d (my/update--read mine)))
      (should (equal (sort (copy-sequence (plist-get d :dirty)) #'string<) '("f.txt" "notes.txt")))
      (should (equal (plist-get d :overlap) '("f.txt"))))))

(ert-deftest update/stashes-rebases-on-top-and-puts-your-work-back ()
  (my-test-with-two-clones mine theirs
    (my-test-commit-to theirs "f.txt" "ONE\ntwo\nthree\n" "theirs" t)
    (my-test-commit-to mine "f.txt" "one\ntwo\nTHREE\n" "mine")
    (my-test-write mine "notes.txt" "not committed\n")
    (my-test-git mine "fetch" "-q")
    (my-test-update-in mine)
    ;; yours on top of theirs, in a straight line
    (should (equal (string-trim (my-test-git mine "log" "--format=%s")) "mine\ntheirs\nbase"))
    (should (equal (my-test-git-file mine "f.txt") "ONE\ntwo\nTHREE\n"))
    ;; the unsaved work came back, and its stash is gone
    (should (equal (my-test-git-file mine "notes.txt") "not committed\n"))
    (should (string-empty-p (string-trim (my-test-git mine "stash" "list"))))))

(ert-deftest update/work-that-clashes-coming-back-stays-in-the-stash ()
  (my-test-with-two-clones mine theirs
    (my-test-commit-to theirs "f.txt" "one\nTHEIRS\nthree\n" "theirs" t)
    (my-test-write mine "f.txt" "one\nunsaved\nthree\n")
    (my-test-git mine "fetch" "-q")
    (my-test-update-in mine)
    (should (equal (string-trim (my-test-git mine "log" "--format=%s")) "theirs\nbase"))
    (should (string-match-p "before update" (my-test-git mine "stash" "list")))))

(ert-deftest update/check-tells-you-once-per-new-commit ()
  (my-test-with-two-clones mine theirs
    (let ((root (my/git-root mine))
          (said '()))
      (remhash root my/update--told)
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args) (when fmt (push (apply #'format fmt args) said)))))
        (my-test-commit-to theirs "f.txt" "ONE\ntwo\nthree\n" "theirs" t)
        (my/update-check (list mine))
        (my-test-update-wait (lambda () (gethash root my/update--told)))
        (should (equal (gethash root my/update--told) 1))
        (should (= (length (seq-filter (lambda (s) (string-match-p "1 new from origin/main" s)) said)) 1))
        ;; nothing newer: quiet
        (setq said nil)
        (puthash root 1 my/update--told)
        (my/update-check (list mine))
        (my-test-update-wait (lambda () (not (seq-find (lambda (p) (string-prefix-p "git-update-check" (process-name p)))
                                                       (process-list)))))
        (accept-process-output nil 0.1)
        (should-not (seq-filter (lambda (s) (string-match-p "new from" s)) said)))
      (remhash root my/update--told))))

;;; test-update.el ends here
