;;; tests/test-discord.el  -*- lexical-binding: t; -*-

;; the Discord statuses: music (its own connection) and code (wording)

(require 'my-music-discord)
(require 'my-presence)

(ert-deftest discord/messages-are-framed-and-read-back ()
  (let* ((frame (my/music-discord--frame 1 '(("cmd" . "SET_ACTIVITY") ("x" . "ünï"))))
         (two (concat frame (my/music-discord--frame 3 '(("a" . 1)))))
         (read (my/music-discord--messages (concat two "\1\0"))))
    ;; opcode and length, little-endian
    (should (equal (substring frame 0 4) (unibyte-string 1 0 0 0)))
    (should (= (my/music-discord--read-u32 frame 4) (- (length frame) 8)))
    (should (equal (mapcar #'car (car read)) '(1 3)))
    (should (equal (alist-get 'x (cdar (car read))) "ünï"))
    ;; half a message waits for the rest
    (should (equal (cdr read) "\1\0"))))

(ert-deftest discord/music-says-hello-then-shows-the-song-to-a-pretend-discord ()
  (require 'emms)
  (my-test-with-dir dir
    (let* ((socket (expand-file-name "discord-ipc-0" dir))
           (got nil) (client nil)
           (server (make-network-process
                    :name "pretend-discord" :server t :family 'local :service socket
                    :coding 'binary :noquery t
                    :filter (lambda (proc bytes)
                              (setq client proc)
                              (dolist (m (car (my/music-discord--messages bytes)))
                                (push m got)
                                ;; answer the hello like Discord does
                                (when (= (car m) 0)
                                  (process-send-string
                                   proc (my/music-discord--frame
                                         1 '(("cmd" . "DISPATCH") ("evt" . "READY"))))))))))
      (unwind-protect
          (let ((track (emms-track 'file "/m/a.mp3"))
                (emms-player-playing-p t)
                (emms-player-paused-p nil)
                (my/music-discord-mode t)
                (my/music-discord--process nil)
                (my/music-discord--sent :none)
                (my/music-discord--plain nil))
            (emms-track-set track 'info-title "rehab")
            (emms-track-set track 'info-artist "suckrball")
            (cl-letf (((symbol-function 'my/music-discord--sockets) (lambda () (list socket)))
                      ((symbol-function 'emms-playlist-current-selected-track) (lambda () track))
                      ((symbol-function 'my/music--presence-cover-url) (lambda (_) nil)))
              (my/music-discord-update)
              (let ((deadline (+ (float-time) 5)))
                (while (and (< (length got) 2) (< (float-time) deadline))
                  (accept-process-output nil 0.05)))
              (setq got (nreverse got))
              ;; the hello names our app
              (should (= (car (nth 0 got)) 0))
              (should (equal (alist-get 'client_id (cdr (nth 0 got))) my/music-discord-client-id))
              ;; then the song
              (let* ((set (cdr (nth 1 got)))
                     (activity (alist-get 'activity (alist-get 'args set))))
                (should (equal (alist-get 'cmd set) "SET_ACTIVITY"))
                (should (equal (alist-get 'details activity) "rehab"))
                (should (equal (alist-get 'state activity) "suckrball")))
              ;; the same again isn't sent twice
              (my/music-discord-update)
              (accept-process-output nil 0.2)
              (should (= (length got) 2))
              ;; nothing playing clears it
              (let ((emms-player-playing-p nil))
                (my/music-discord-update)
                (let ((deadline (+ (float-time) 5)))
                  (while (and (< (length got) 3) (< (float-time) deadline))
                    (accept-process-output nil 0.05))))
              (should (null (alist-get 'activity (alist-get 'args (cdr (car got))))))))
        (my/music-discord--disconnect)
        (when client (delete-process client))
        (delete-process server)))))

(ert-deftest discord/code-says-the-line-then-the-file ()
  (with-temp-buffer
    (rename-buffer "init.el" t)
    (insert "a\nb\nc\n")
    (goto-char (point-min))
    (forward-line 2)
    (let ((presence-display-elapsed nil))
      (let ((activity (my/presence--details-and-state)))
        (should (equal (alist-get "details" activity nil nil #'equal)
                       "applying pressure on line 3"))
        (should (string-prefix-p "at init.el" (alist-get "state" activity nil nil #'equal)))
        (should-not (string-search "Currently" (format "%S" activity))))
      ;; switched off: plainer
      (let* ((my/presence-pressure nil)
             (activity (my/presence--details-and-state)))
        (should (string-prefix-p "editing init.el" (alist-get "details" activity nil nil #'equal)))
        (should (equal (alist-get "state" activity nil nil #'equal) "on line 3")))
      ;; the command from SPC SPC flips it, through Settings so it's kept
      (let ((my/presence-pressure t) (saved nil))
        (cl-letf (((symbol-function 'my/settings-set)
                   (lambda (id value) (setq saved (list id value) my/presence-pressure value)))
                  ((symbol-function 'message) #'ignore))
          (my/discord-toggle-pressure)
          (should-not my/presence-pressure)
          (should (equal saved '(code-discord-pressure nil)))
          (my/discord-toggle-pressure)
          (should my/presence-pressure))))))

(ert-deftest discord/code-is-the-tabs-code-window-at-its-cursor ()
  (let ((code (generate-new-buffer "main.rs"))
        (claude (generate-new-buffer "*claude-code[limacs]*")))
    (save-window-excursion
      (unwind-protect
          (progn
            (delete-other-windows)
            (switch-to-buffer code)
            (insert "1\n2\n3\n4\n5\n")
            (let ((code-window (selected-window)))
              (set-window-point code-window (progn (goto-char (point-min)) (forward-line 3) (point)))
              ;; you're in Claude's window, used after the code one
              (select-window (split-window-right))
              (switch-to-buffer claude)
              (insert "x\n")
              (should (eq (my/presence--code-window) code-window))
              ;; presence's own first pick (on connecting) is the code window too
              (should (eq (my/presence--first-window (lambda () (selected-window))) code-window))
              ;; but not the music page there: then it waits for code
              (let ((presence-boring-buffers-regexp-list '("\\`main\\.rs\\'")))
                (cl-letf (((symbol-function 'presence--buffer-boring-p)
                           (lambda (name) (string-match-p "\\`main\\.rs\\'" name))))
                  (should-not (my/presence--first-window (lambda () (selected-window))))))
              (should (equal (my/presence--in-code-window
                              (lambda () (list (buffer-name) (line-number-at-pos))))
                             '("main.rs" 4)))))
        (kill-buffer code)
        (kill-buffer claude)))))

;;; test-discord.el ends here
