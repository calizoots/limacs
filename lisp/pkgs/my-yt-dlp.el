;;; pkgs/my-yt-dlp.el  -*- lexical-binding: t; -*-

;; yt-dlp, kept current by Emacs (no pipx, no waiting on Fedora)

;; yt-dlp breaks whenever YouTube or SoundCloud change something, and
;; distro packages lag behind its releases.  So Emacs keeps its own copy:
;; the official single-file release (it runs on the system's Python) in
;; ~/.emacs.d/var/bin/yt-dlp, checked against the release's SHA-256 list
;; when first fetched, then updated by yt-dlp itself (-U, which checks its
;; own signatures) about once a week in the background.
;;
;; Music uses it for links, downloads and search, and mpv for playing
;; links.  Without the copy, the system's yt-dlp is used.  The first
;; fetch is yours to ask for; after that it's kept current by itself.
;;
;;   M-x my/yt-dlp-update   fetch it (the first time), or update it now

(require 'subr-x)

(defvar my/yt-dlp-file (expand-file-name (locate-user-emacs-file "var/bin/yt-dlp"))
  "Emacs's own yt-dlp (a full path: curl and mpv don't read ~).")

(defvar my/yt-dlp-url "https://github.com/yt-dlp/yt-dlp/releases/latest/download/"
  "Where the latest release's files are.")

(defvar my/yt-dlp-check-days 7
  "Check for a newer yt-dlp this often (days); nil never checks by itself.")

(defvar my/yt-dlp--busy nil "Non-nil while fetching or updating.")

(defun my/yt-dlp ()
  "The yt-dlp to run: Emacs's own copy, else the system's, else nil."
  (if (file-executable-p my/yt-dlp-file)
      (expand-file-name my/yt-dlp-file)
    (executable-find "yt-dlp")))

(defun my/yt-dlp-version ()
  "The version of the yt-dlp in use, or nil."
  (when-let ((program (my/yt-dlp)))
    (ignore-errors (car (process-lines program "--version")))))

;;; fetching and updating
;; ---------------------------------------------------------------------

(defun my/yt-dlp--checksum-ok-p (file sums)
  "Whether FILE's SHA-256 is the one SUMS (the release's list) gives yt-dlp."
  (let ((want (with-temp-buffer
                (insert-file-contents sums)
                (when (re-search-forward "^\\([0-9a-f]\\{64\\}\\)  yt-dlp$" nil t)
                  (match-string 1))))
        (have (with-temp-buffer
                (set-buffer-multibyte nil)
                (insert-file-contents-literally file)
                (secure-hash 'sha256 (current-buffer)))))
    (and want (equal want have))))

(defun my/yt-dlp--done (fn &rest args)
  (setq my/yt-dlp--busy nil)
  (apply fn args))

(defun my/yt-dlp--fetch (&optional quiet)
  "Download the latest release into `my/yt-dlp-file', checked against its SHA-256."
  ;; full paths: curl gets them as they are, with no shell to read ~
  (let* ((file (expand-file-name my/yt-dlp-file))
         (dir (file-name-directory file))
         (tmp (concat file ".new"))
         (sums (concat file ".sha256sums"))
         (log (generate-new-buffer " *yt-dlp-fetch*")))
    (make-directory dir t)
    (setq my/yt-dlp--busy t)
    (unless quiet (message "yt-dlp: fetching the latest release…"))
    (make-process
     :name "yt-dlp-fetch" :noquery t :connection-type 'pipe :buffer log
     :command (list "curl" "-sSfL" "-m" "120"
                    "-o" tmp (concat my/yt-dlp-url "yt-dlp")
                    "-o" sums (concat my/yt-dlp-url "SHA2-256SUMS"))
     :sentinel
     (lambda (proc _)
       (unless (process-live-p proc)
         (my/yt-dlp--done
          (lambda ()
            (cond
             ((not (zerop (process-exit-status proc)))
              ;; curl's own words, not a guess
              (message "yt-dlp: couldn't download it: %s (curl exit %d)"
                       (with-current-buffer log
                         (or (car (last (split-string (buffer-string) "\n" t))) "no reason given"))
                       (process-exit-status proc)))
             ((not (my/yt-dlp--checksum-ok-p tmp sums))
              (ignore-errors (delete-file tmp))
              (message "yt-dlp: the download didn't match its checksum; not used"))
             (t
              (set-file-modes tmp #o755)
              (rename-file tmp file t)
              (message "yt-dlp: %s, kept in %s" (or (my/yt-dlp-version) "installed")
                       (abbreviate-file-name my/yt-dlp-file))))
            (ignore-errors (delete-file sums))
            (ignore-errors (delete-file tmp))
            (kill-buffer log))))))))

(defun my/yt-dlp--self-update (&optional quiet)
  "Have Emacs's yt-dlp update itself (-U checks the release's signatures)."
  (let ((before (my/yt-dlp-version))
        (log (generate-new-buffer " *yt-dlp-update*")))
    (setq my/yt-dlp--busy t)
    (unless quiet (message "yt-dlp: checking for a newer one…"))
    (make-process
     :name "yt-dlp-update" :noquery t :buffer log :connection-type 'pipe
     :command (list (expand-file-name my/yt-dlp-file) "-U")
     :sentinel
     (lambda (proc _)
       (unless (process-live-p proc)
         (my/yt-dlp--done
          (lambda ()
            (let ((after (my/yt-dlp-version)))
              (cond ((not (zerop (process-exit-status proc)))
                     (unless quiet
                       (message "yt-dlp: couldn't update: %s"
                                (with-current-buffer log
                                  (string-trim (car (last (split-string (buffer-string) "\n" t))))))))
                    ((not (equal before after))
                     (message "yt-dlp: updated %s → %s" before after))
                    ((not quiet) (message "yt-dlp: %s is the newest" after))))
            (kill-buffer log))))))))

(defun my/yt-dlp-update (&optional quiet)
  "Fetch Emacs's own yt-dlp, or update it if it's there."
  (interactive)
  (cond (my/yt-dlp--busy (unless quiet (message "yt-dlp: already on it")))
        ((file-executable-p my/yt-dlp-file) (my/yt-dlp--self-update quiet))
        (t (my/yt-dlp--fetch quiet)))
  (my/yt-dlp--checked))

;;; about once a week, quietly
;; ---------------------------------------------------------------------

(defun my/yt-dlp--stamp () (concat my/yt-dlp-file ".checked"))

(defun my/yt-dlp--checked ()
  (ignore-errors
    (make-directory (file-name-directory my/yt-dlp-file) t)
    (write-region "" nil (my/yt-dlp--stamp) nil 'silent)))

(defun my/yt-dlp--due-p ()
  (and my/yt-dlp-check-days
       (let ((stamp (my/yt-dlp--stamp)))
         (or (not (file-exists-p stamp))
             (> (- (float-time) (float-time (file-attribute-modification-time
                                             (file-attributes stamp))))
                (* my/yt-dlp-check-days 86400))))))

(defun my/yt-dlp--maybe-update ()
  "At startup: update Emacs's copy if the last check was a while ago.
Only a copy you fetched yourself (M-x my/yt-dlp-update) is kept current:
nothing is downloaded the first time without you asking."
  (when (and (file-executable-p my/yt-dlp-file) (my/yt-dlp--due-p))
    (my/yt-dlp-update t)))

(unless noninteractive
  (run-with-idle-timer 30 nil #'my/yt-dlp--maybe-update))

(provide 'my-yt-dlp)

;;; my-yt-dlp.el ends here
