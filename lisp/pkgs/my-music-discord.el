;;; pkgs/my-music-discord.el  -*- lexical-binding: t; -*-

;; The music status on Discord, beside the code one

;; What's playing shows on your Discord profile as a status of its own,
;; "Listening to <title>", whichever tab you're on, next to emacs-presence's
;; code status.  Discord shows one status per application, so this one
;; talks to Discord itself, as the app in `my/music-discord-client-id'.
;; What it shows (title, artist, time bar, cover) comes from my-music.el.
;;
;; Discord's local connection is a socket (discord-ipc-0 to 9); each
;; message is an opcode and a length, 4 bytes each, little-endian, then
;; JSON.  Not on Windows (a named pipe there).
;;
;; On and off in Settings › Music, or M-x my/music-discord-mode.

(require 'cl-lib)
(require 'json)
(require 'my-music)

(defvar my/music-discord-client-id "1581559714880291000"
  "The Discord application the music status comes from (its name is yours).")

(defvar my/music-discord-interval 15
  "Seconds between looks at what's playing.")

(defvar my/music-discord--process nil "The connection to Discord.")
(defvar my/music-discord--ready nil "Non-nil once Discord has answered the hello.")
(defvar my/music-discord--pending "" "Bytes from Discord, not yet a whole message.")
(defvar my/music-discord--sent :none "The activity last sent, so repeats are skipped.")
(defvar my/music-discord--plain nil
  "Non-nil once Discord refused \"Listening\": send a plain status instead.")
(defvar my/music-discord--timer nil)

;;; the wire
;; ---------------------------------------------------------------------

(defun my/music-discord--u32 (n)
  (unibyte-string (logand n 255) (logand (ash n -8) 255)
                  (logand (ash n -16) 255) (logand (ash n -24) 255)))

(defun my/music-discord--read-u32 (bytes at)
  (+ (aref bytes at) (ash (aref bytes (+ at 1)) 8)
     (ash (aref bytes (+ at 2)) 16) (ash (aref bytes (+ at 3)) 24)))

(defun my/music-discord--frame (op data)
  "A message to Discord: opcode OP, then DATA as JSON."
  (let ((json (encode-coding-string (json-encode data) 'utf-8)))
    (concat (my/music-discord--u32 op) (my/music-discord--u32 (length json)) json)))

(defun my/music-discord--messages (bytes)
  "The whole messages at the start of BYTES: ((OP . JSON) ...) . LEFTOVER."
  (let (messages)
    (while (and (>= (length bytes) 8)
                (>= (length bytes) (+ 8 (my/music-discord--read-u32 bytes 4))))
      (let* ((op (my/music-discord--read-u32 bytes 0))
             (end (+ 8 (my/music-discord--read-u32 bytes 4)))
             (body (decode-coding-string (substring bytes 8 end) 'utf-8)))
        (push (cons op (ignore-errors
                         (json-parse-string body :object-type 'alist :null-object nil)))
              messages)
        (setq bytes (substring bytes end))))
    (cons (nreverse messages) bytes)))

(defun my/music-discord--sockets ()
  "Where Discord's socket may be: the usual place, Flatpak, Snap; per OS."
  (let ((dirs (append (delq nil (mapcar #'getenv '("XDG_RUNTIME_DIR" "TMPDIR" "TMP" "TEMP")))
                      '("/tmp")))
        sockets)
    (dolist (dir (delete-dups dirs))
      (dolist (sub '("" "app/com.discordapp.Discord/" "snap.discord/"))
        (dotimes (i 10)
          (push (expand-file-name (format "%sdiscord-ipc-%d" sub i) dir) sockets))))
    (seq-filter #'file-exists-p (nreverse sockets))))

;;; talking to Discord
;; ---------------------------------------------------------------------

(defun my/music-discord--send (op data)
  (when (process-live-p my/music-discord--process)
    (process-send-string my/music-discord--process (my/music-discord--frame op data))))

(defun my/music-discord--filter (_process bytes)
  (pcase-let ((`(,messages . ,rest)
               (my/music-discord--messages (concat my/music-discord--pending bytes))))
    (setq my/music-discord--pending rest)
    (dolist (message messages)
      (let ((json (cdr message)))
        (cond
         ((= (car message) 2)            ; Discord closed it
          (my/music-discord--disconnect))
         ((equal (alist-get 'evt json) "READY")
          (setq my/music-discord--ready t)
          (my/music-discord-update))
         ;; an older Discord that doesn't know "Listening": send it plain
         ((and (equal (alist-get 'evt json) "ERROR")
               (equal (alist-get 'cmd json) "SET_ACTIVITY")
               (not my/music-discord--plain))
          (setq my/music-discord--plain t
                my/music-discord--sent :none)
          (my/music-discord-update)))))))

(defun my/music-discord--sentinel (process _event)
  (unless (process-live-p process)
    (when (eq process my/music-discord--process)
      (setq my/music-discord--process nil
            my/music-discord--ready nil))))

(defun my/music-discord--connect ()
  "Open the connection to Discord and say hello, if Discord is running."
  (unless (or (eq system-type 'windows-nt) (process-live-p my/music-discord--process))
    (setq my/music-discord--ready nil
          my/music-discord--pending ""
          my/music-discord--sent :none)
    (cl-some (lambda (socket)
               (when-let ((process (ignore-errors
                                     (make-network-process
                                      :name "music-discord" :family 'local :remote socket
                                      :coding 'binary :noquery t
                                      :filter #'my/music-discord--filter
                                      :sentinel #'my/music-discord--sentinel))))
                 (setq my/music-discord--process process)
                 (my/music-discord--send 0 `(("v" . 1) ("client_id" . ,my/music-discord-client-id)))
                 t))
             (my/music-discord--sockets))))

(defun my/music-discord--disconnect ()
  (when (process-live-p my/music-discord--process)
    (delete-process my/music-discord--process))
  (setq my/music-discord--process nil
        my/music-discord--ready nil))

;;; what to show
;; ---------------------------------------------------------------------

(defun my/music-discord--activity ()
  "The activity for what's playing, or nil when nothing is."
  (when-let ((track (my/music--presence-track)))
    (let ((activity (my/music--presence-activity track)))
      (if my/music-discord--plain
          (seq-remove (lambda (field) (member (car field) '("type" "status_display_type"))) activity)
        activity))))

(defun my/music-discord--same-p (a b)
  "Whether A and B show the same, the clock allowed to drift 2 seconds."
  (let ((start (lambda (x) (alist-get "start" (alist-get "timestamps" x nil nil #'equal)
                                      nil nil #'equal)))
        (rest (lambda (x) (seq-remove (lambda (f) (equal (car f) "timestamps")) x))))
    (and (not (eq b :none))
         (equal (funcall rest a) (funcall rest b))
         (let ((sa (funcall start a)) (sb (funcall start b)))
           (or (and (null sa) (null sb))
               (and sa sb (<= (abs (- sa sb)) 2)))))))

(defun my/music-discord-update (&rest _)
  "Send what's playing to Discord (nothing playing clears it)."
  (when (bound-and-true-p my/music-discord-mode)
    (cond
     ((not (process-live-p my/music-discord--process))
      (my/music-discord--connect))
     (my/music-discord--ready
      (let ((activity (my/music-discord--activity)))
        (unless (my/music-discord--same-p activity my/music-discord--sent)
          (setq my/music-discord--sent activity)
          (my/music-discord--send
           1 `(("cmd" . "SET_ACTIVITY")
               ("args" ("pid" . ,(emacs-pid)) ("activity" . ,activity))
               ("nonce" . ,(format "%s" (float-time)))))))))))

(defun my/music-discord--soon (&rest _)
  "Update once the player has settled (a song change fires several hooks)."
  (run-at-time 0.5 nil #'my/music-discord-update))

(defconst my/music-discord--hooks
  '(emms-player-started-hook emms-player-stopped-hook emms-player-finished-hook
    emms-player-paused-hook my/music-cover-uploaded-hook))

(define-minor-mode my/music-discord-mode
  "Show what's playing as a Discord status of its own, beside the code one."
  :global t :group 'convenience
  (if my/music-discord-mode
      (progn
        (dolist (hook my/music-discord--hooks) (add-hook hook #'my/music-discord--soon))
        (unless my/music-discord--timer
          (setq my/music-discord--timer
                (run-at-time 0 my/music-discord-interval #'my/music-discord-update))))
    (dolist (hook my/music-discord--hooks) (remove-hook hook #'my/music-discord--soon))
    (when my/music-discord--timer
      (cancel-timer my/music-discord--timer)
      (setq my/music-discord--timer nil))
    ;; Discord drops the status when the connection goes
    (my/music-discord--disconnect)))

(provide 'my-music-discord)

;;; my-music-discord.el ends here
