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

;;; stashes

(defmacro my-test-with-stashes (dir &rest body)
  "DIR: a repository with two stashes, \"first\" (f.txt) then \"second\"
\(f.txt and a new g.txt), and BODY in its *stashes* list."
  (declare (indent 1))
  `(my-test-with-repo ,dir
     (my-test-write ,dir "f.txt" "one\n")
     (my-test-git ,dir "add" "-A")
     (my-test-git ,dir "commit" "-qm" "f")
     (my-test-write ,dir "f.txt" "first change\n")
     (my-test-git ,dir "stash" "push" "-q" "-m" "first")
     (my-test-write ,dir "f.txt" "second change\n")
     (my-test-write ,dir "g.txt" "new\n")
     (my-test-git ,dir "stash" "push" "-q" "--include-untracked" "-m" "second")
     (let ((buffer (get-buffer-create " *test stashes*")))
       (unwind-protect
           (with-current-buffer buffer
             (my/stashes-mode)
             (setq my/stashes--root ,dir default-directory ,dir)
             (my/stashes-refresh)
             ,@body)
         (kill-buffer buffer)))))

(defun my-test-stash-names (dir)
  (mapcar #'my/stashes--label (split-string (my-test-git dir "stash" "list" "--format=%gs") "\n" t)))

(ert-deftest stashes/lists-each-with-its-files ()
  (my-test-with-stashes dir
    (should (string-match-p "  2\n" (buffer-string)))       ; how many, by the folder
    (should (string-match-p "second  (main)  2 files" (buffer-string)))
    (should (string-match-p "first  (main)  1 file " (buffer-string)))
    ;; the cursor starts on the newest
    (should (equal (plist-get (my/stashes--at) :ref) "stash@{0}"))))

(ert-deftest stashes/apply-keeps-it-pop-drops-it ()
  (my-test-with-stashes dir
    (my/stashes-apply)
    (should (equal (my-test-git-file dir "g.txt") "new\n"))
    (should (= (length (my-test-stash-names dir)) 2))
    (my-test-git dir "checkout" "-q" "--" ".")
    (my-test-git dir "clean" "-qfd")
    (my/stashes-pop)
    (should (equal (my-test-git-file dir "f.txt") "second change\n"))
    (should (equal (my-test-stash-names dir) '("first  (main)")))))

(ert-deftest stashes/rename-keeps-what-it-holds ()
  (my-test-with-stashes dir
    (goto-char (point-min))
    (search-forward "first")
    (my/stashes-rename "the drives bit")
    (should (equal (my-test-stash-names dir) '("the drives bit" "second  (main)")))
    (my-test-git dir "stash" "pop" "-q" "stash@{0}")
    (should (equal (my-test-git-file dir "f.txt") "first change\n"))))

(ert-deftest stashes/drop-asks-first ()
  (my-test-with-stashes dir
    (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) nil)))
      (my/stashes-drop))
    (should (= (length (my-test-stash-names dir)) 2))
    (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
      (my/stashes-drop))
    (should (equal (my-test-stash-names dir) '("first  (main)")))))

;;; test-update.el ends here
