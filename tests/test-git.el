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
