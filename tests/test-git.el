;;; tests/test-git.el  -*- lexical-binding: t; -*-

;; the Source Control panel's reading of git

(require 'my-git)

(ert-deftest git/after-fields ()
  (should (equal (my/git--after-fields "1 .M N... 100644 100644 100644 abc def src/my file.rs" 8)
                 "src/my file.rs")))

(ert-deftest git/first-error-picks-the-useful-line ()
  (should (equal (my/git--first-error "hint: do this\nfatal: no upstream\nmore")
                 "fatal: no upstream"))
  (should (equal (my/git--first-error "hint: x\nsomething else") "something else")))

(ert-deftest git/ago ()
  (should (equal (my/git--ago (float-time)) "now"))
  (should (equal (my/git--ago (- (float-time) 7200)) "2h"))
  (should (equal (my/git--ago (- (float-time) (* 3 86400))) "3d")))

(ert-deftest git/status-sorts-staged-changes-and-untracked ()
  (my-test-with-repo dir
    (my-test-write dir "README.md" "changed\n")          ; modified, unstaged
    (my-test-write dir "new.rs" "fn x() {}\n")           ; untracked
    (my-test-write dir "staged.rs" "fn y() {}\n")
    (my-test-git dir "add" "staged.rs")                   ; added, staged
    (let ((status (my/git--status dir)))
      (should (equal (plist-get status :branch) "main"))
      (should (equal (mapcar (lambda (e) (plist-get e :path)) (plist-get status :staged))
                     '("staged.rs")))
      (should (equal (plist-get (car (plist-get status :staged)) :code) "A"))
      (let ((changes (plist-get status :changes)))
        (should (member '("README.md" "M") (mapcar (lambda (e) (list (plist-get e :path) (plist-get e :code))) changes)))
        (should (member '("new.rs" "U") (mapcar (lambda (e) (list (plist-get e :path) (plist-get e :code))) changes))))
      (should (equal (mapcar (lambda (c) (plist-get c :subject)) (plist-get status :commits)) '("first"))))))

(ert-deftest git/status-of-a-rename ()
  (my-test-with-repo dir
    (my-test-git dir "mv" "README.md" "READ ME.md")
    (let ((staged (plist-get (my/git--status dir) :staged)))
      (should (equal (plist-get (car staged) :path) "READ ME.md"))
      (should (equal (plist-get (car staged) :orig) "README.md"))
      (should (equal (plist-get (car staged) :code) "R")))))

(ert-deftest git/status-outside-a-repo ()
  (my-test-with-dir dir
    (should-not (plist-get (my/git--status dir) :branch))))



(ert-deftest git/hover-lights-one-row-and-lets-go ()
  (my-test-with-repo dir
    (my-test-write dir "a.rs" "a\n")
    (my-test-write dir "b.rs" "b\n")
    (my-test-write dir "c.rs" "c\n")
    (let ((buffer (my/git--buffer dir)))
      (unwind-protect
          (with-current-buffer buffer
            (let* ((window (selected-window))
                   (at (lambda (s) (save-excursion (goto-char (point-min)) (search-forward s) (point))))
                   (row (lambda (s) (my/git--row-number-at (funcall at s)))))
              (set-window-buffer window buffer)
              (goto-char (funcall at "a.rs"))
              (my/git--follow-point)
              (my/git--hover window nil (funcall at "b.rs"))
              ;; only b's line is lit, and it shows its actions
              (should (equal (buffer-substring (overlay-start my/git--hover-overlay)
                                               (overlay-end my/git--hover-overlay))
                             (save-excursion (goto-char (funcall at "b.rs"))
                                             (buffer-substring (line-beginning-position)
                                                               (1+ (line-end-position))))))
              (should (eq my/git--active (funcall row "b.rs")))
              ;; no row's highlight runs into the next one
              (should-not (text-property-any (point-min) (point-max) 'mouse-face 'hl-line))
              ;; a refresh with the mouse still there keeps it lit
              (my/git-refresh)
              (should (eq my/git--active (funcall row "b.rs")))
              ;; the mouse leaves: back to the row you're on
              (my/git--hover-off buffer)
              (should-not my/git--hover-overlay)
              (should (eq my/git--active (funcall row "a.rs")))))
        (when (timerp my/git--hover-timer) (cancel-timer my/git--hover-timer) (setq my/git--hover-timer nil))
        (when (timerp my/git--timer) (cancel-timer my/git--timer) (setq my/git--timer nil))
        (kill-buffer buffer)))))

;;; merges, rebases, push to
;; ---------------------------------------------------------------------

(defun my-test-git-wait (root)
  "Wait for ROOT's background git job to finish."
  (let ((n 0))
    (while (and (gethash root my/git--busy) (< n 200))
      (accept-process-output nil 0.05)
      (cl-incf n))))

(defmacro my-test-with-conflict (var &rest body)
  "A repo where main and feature both changed f.txt, on main."
  (declare (indent 1))
  `(my-test-with-repo ,var
     (let ((process-environment (append '("GIT_AUTHOR_NAME=test" "GIT_AUTHOR_EMAIL=test@example.invalid"
                                          "GIT_COMMITTER_NAME=test" "GIT_COMMITTER_EMAIL=test@example.invalid"
                                          "GIT_CONFIG_GLOBAL=/dev/null")
                                        process-environment)))
       (my-test-write ,var "f.txt" "base\n")
       (my-test-git ,var "add" "-A") (my-test-git ,var "commit" "-qm" "base")
       (my-test-git ,var "switch" "-q" "-c" "feature")
       (my-test-write ,var "f.txt" "theirs\n")
       (my-test-git ,var "commit" "-qam" "feature change")
       (my-test-git ,var "switch" "-q" "main")
       (my-test-write ,var "f.txt" "ours\n")
       (my-test-git ,var "commit" "-qam" "main change")
       (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                 ((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
         ,@body))))

(defun my-test-git-file (dir file)
  (with-temp-buffer (insert-file-contents (expand-file-name file dir)) (buffer-string)))

(ert-deftest git/merge-with-a-conflict-keep-current-then-continue ()
  (my-test-with-conflict dir
    (let ((default-directory dir) (buffer nil))
      (unwind-protect
          (progn
            (my/git--merge "feature")
            (my-test-git-wait dir)
            (let* ((data (my/git--status dir)) (op (plist-get data :op)))
              (should (eq (plist-get op :kind) 'merge))
              (should (equal (plist-get op :what) "feature"))
              (should (equal (mapcar (lambda (e) (plist-get e :path)) (plist-get data :conflicts)) '("f.txt")))
              (should (equal (my/git--sides data) '("main" . "feature"))))
            (setq buffer (my/git--buffer dir))
            (with-current-buffer buffer
              ;; the banner says what's going on
              (should (string-match-p "Merging feature\n *into main" (buffer-string)))
              (should (string-match-p "1 conflict to resolve" (buffer-string)))
              (goto-char (point-min)) (search-forward "f.txt")
              ;; the menu offers both sides by name, and the way out
              (let ((labels (mapcar (lambda (i) (if (consp i) (car i) i)) (my/git--menu-items))))
                (should (member "Keep current  (main)" labels))
                (should (member "Take incoming  (feature)" labels))
                (should (member "Abort the merge" labels))
                (should (member "Push to…" labels)))
              (my/git-keep-current))
            (should (equal (my-test-git-file dir "f.txt") "ours\n"))
            (my/git-continue)
            (my-test-git-wait dir)
            (should-not (plist-get (my/git--status dir) :op))
            ;; a real merge commit: two parents
            (should (equal (length (split-string (string-trim (my-test-git dir "log" "-1" "--format=%P")))) 2)))
        (when (timerp my/git--timer) (cancel-timer my/git--timer) (setq my/git--timer nil))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest git/rebase-with-a-conflict-names-sides-and-aborts ()
  (my-test-with-conflict dir
    (let ((default-directory dir))
      (my-test-git dir "switch" "-q" "feature")
      (my/git--rebase "main")
      (my-test-git-wait dir)
      (let* ((data (my/git--status dir)) (op (plist-get data :op)))
        (should (eq (plist-get op :kind) 'rebase))
        (should (equal (plist-get op :what) "feature"))
        (should (equal (plist-get op :onto) "main"))
        (should (equal (list (plist-get op :step) (plist-get op :steps)) '(1 1)))
        ;; in a rebase, current is where you're going
        (should (equal (car (my/git--sides data)) "main")))
      (my/git-abort)
      (should-not (plist-get (my/git--status dir) :op))
      (should (equal (plist-get (my/git--status dir) :branch) "feature"))
      (should (equal (my-test-git-file dir "f.txt") "theirs\n")))))

(ert-deftest git/rebase-take-incoming-then-continue ()
  (my-test-with-conflict dir
    (let ((default-directory dir) (buffer nil))
      (unwind-protect
          (progn
            (my-test-git dir "switch" "-q" "feature")
            (my/git--rebase "main")
            (my-test-git-wait dir)
            (setq buffer (my/git--buffer dir))
            (with-current-buffer buffer
              (goto-char (point-min)) (search-forward "f.txt")
              (my/git-take-incoming))
            (my/git-continue)
            (my-test-git-wait dir)
            (should-not (plist-get (my/git--status dir) :op))
            (should (equal (my-test-git-file dir "f.txt") "theirs\n"))
            ;; feature now sits on main
            (should (equal (string-trim (my-test-git dir "log" "--format=%s" "-3"))
                           "feature change\nmain change\nbase")))
        (when (timerp my/git--timer) (cancel-timer my/git--timer) (setq my/git--timer nil))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest git/push-to-another-branch ()
  (my-test-with-repo dir
    (my-test-with-dir remote
      (my-test-git remote "init" "-q" "--bare")
      (my-test-git dir "remote" "add" "origin" remote)
      (let ((default-directory dir))
        (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
          (my/git--push-to "origin" "staging"))
        (my-test-git-wait dir)
        (should (equal (string-trim (my-test-git remote "rev-parse" "staging"))
                       (string-trim (my-test-git dir "rev-parse" "HEAD"))))))))
