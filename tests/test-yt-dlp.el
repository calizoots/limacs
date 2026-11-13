;;; tests/test-yt-dlp.el  -*- lexical-binding: t; -*-

;; yt-dlp kept current by Emacs (sandbox files; nothing is downloaded)

(require 'my-yt-dlp)
(require 'my-music)

(ert-deftest yt-dlp/its-own-copy-first-else-the-systems ()
  (my-test-with-dir dir
    (let ((my/yt-dlp-file (expand-file-name "bin/yt-dlp" dir)))
      (cl-letf (((symbol-function 'executable-find) (lambda (_) "/usr/bin/yt-dlp")))
        (should (equal (my/yt-dlp) "/usr/bin/yt-dlp"))      ; none of its own yet
        (my-test-write dir "bin/yt-dlp" "#!/bin/sh\necho 2026.10.26\n")
        (set-file-modes my/yt-dlp-file #o755)
        (should (equal (my/yt-dlp) my/yt-dlp-file))
        ;; Music runs it, and tells mpv to play links with it
        (should (equal (my/music--yt-dlp) my/yt-dlp-file))
        (should (equal (my/music--mpv-ytdl-args)
                       (list (concat "--script-opts=ytdl_hook-ytdl_path=" my/yt-dlp-file))))
        (should (equal (my/yt-dlp-version) "2026.10.26"))))))

(ert-deftest yt-dlp/a-download-is-used-only-if-its-checksum-matches ()
  (my-test-with-dir dir
    (let* ((file (my-test-write dir "yt-dlp.new" "the real program"))
           (good (my-test-write dir "good.sums"
                                (format "%s  yt-dlp\n%s  yt-dlp_linux\n"
                                        (secure-hash 'sha256 "the real program") (make-string 64 ?0))))
           (bad (my-test-write dir "bad.sums" (format "%s  yt-dlp\n" (make-string 64 ?a)))))
      (should (my/yt-dlp--checksum-ok-p file good))
      (should-not (my/yt-dlp--checksum-ok-p file bad)))))

(ert-deftest yt-dlp/a-path-with-tilde-reaches-curl-whole ()
  ;; locate-user-emacs-file gives ~/.emacs.d/…: curl has no shell to read ~
  (let ((my/yt-dlp-file "~/.emacs.d/var/bin/yt-dlp")
        (command nil))
    (cl-letf (((symbol-function 'make-process)
               (lambda (&rest args) (setq command (plist-get args :command)) nil))
              ((symbol-function 'make-directory) #'ignore))
      (unwind-protect (my/yt-dlp--fetch t)
        (setq my/yt-dlp--busy nil)))
    (should command)
    (should-not (seq-find (lambda (arg) (string-prefix-p "~" arg)) command))
    (should (member (expand-file-name "~/.emacs.d/var/bin/yt-dlp.new") command))))

(ert-deftest yt-dlp/a-failed-download-says-why ()
  ;; nothing listens on port 9 here: curl fails, and says how
  (my-test-with-dir dir
    (let ((my/yt-dlp-file (expand-file-name "bin/yt-dlp" dir))
          (my/yt-dlp-url "http://127.0.0.1:9/")
          (said nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args) (setq said (apply #'format fmt args)))))
        (my/yt-dlp--fetch t)
        (my-test-task-wait 10 (lambda () (not my/yt-dlp--busy))))
      (should (string-match-p "couldn't download it: curl: (7) .*(curl exit 7)" said))
      (should-not (string-match-p "offline" said))
      (should-not (file-exists-p my/yt-dlp-file)))))

(ert-deftest yt-dlp/checks-about-once-a-week ()
  (my-test-with-dir dir
    (let ((my/yt-dlp-file (expand-file-name "bin/yt-dlp" dir))
          (my/yt-dlp-check-days 7))
      (should (my/yt-dlp--due-p))                 ; never checked
      (my/yt-dlp--checked)
      (should-not (my/yt-dlp--due-p))             ; just did
      (set-file-times (my/yt-dlp--stamp) (time-subtract nil (* 8 86400)))
      (should (my/yt-dlp--due-p))                 ; a week and a day ago
      (let ((my/yt-dlp-check-days nil))
        (should-not (my/yt-dlp--due-p)))          ; off
      ;; due, but no copy of its own yet: nothing fetched without asking
      (let ((asked nil))
        (cl-letf (((symbol-function 'my/yt-dlp-update) (lambda (&rest _) (setq asked t))))
          (my/yt-dlp--maybe-update)
          (should-not asked)
          (my-test-write dir "bin/yt-dlp" "#!/bin/sh\n")
          (set-file-modes my/yt-dlp-file #o755)
          (my/yt-dlp--maybe-update)
          (should asked))))))

;;; test-yt-dlp.el ends here
