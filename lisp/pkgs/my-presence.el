;;; pkgs/my-presence.el  -*- lexical-binding: t; -*-

;; The code status on Discord (emacs-presence), worded our way

;;   applying pressure on line 43
;;   at init.el
;;
;; about the tab's code window even while you're in the explorer, a panel
;; or Claude, and "emacs" in lowercase.  The music status is
;; my-music-discord.el.

(defvar presence--editor-name)
(defvar presence--startup-time)
(defvar presence-display-elapsed)
(declare-function presence--buffer-boring-p "presence")

(defvar my/presence-pressure t
  "Non-nil: \"applying pressure on line N\" / \"at file\".
nil: plainer, \"editing file\" / \"on line N\".")

(defvar presence--last-known-buffer-name)
(declare-function my/settings-set "settings-page")

(defun my/discord-toggle-pressure ()
  "Switch the code status between \"applying pressure\" and plain wording.
Remembered, like the switch in Settings › Discord."
  (interactive)
  (let ((on (not my/presence-pressure)))
    (if (fboundp 'my/settings-set)
        (my/settings-set 'code-discord-pressure on)
      (setq my/presence-pressure on))
    ;; say it now, not at the next line change
    (when (boundp 'presence--last-known-buffer-name)
      (setq presence--last-known-buffer-name ""))
    (message "Discord: %s" (if on "applying pressure" "plain wording"))))

(defun my/presence--details-and-state ()
  "What the code status says: the line and the file."
  (let* ((line (line-number-at-pos))
         (file (buffer-name))
         (activity
          (if my/presence-pressure
              (list (cons "details" (format "applying pressure on line %d" line))
                    (cons "state" (truncate-string-to-width (format "at %s" file) 128)))
            (list (cons "details" (truncate-string-to-width (format "editing %s" file) 128))
                  (cons "state" (format "on line %d" line))))))
    (if (bound-and-true-p presence-display-elapsed)
        (cons (list "timestamps" (cons "start" presence--startup-time)) activity)
      activity)))

(defun my/presence--code-window ()
  "This tab's code window used last, or nil."
  (car (sort (seq-filter
              (lambda (window)
                (and (if (fboundp 'my/code-window-p) (my/code-window-p window) t)
                     (not (window-dedicated-p window))
                     (not (string-prefix-p "*claude-code[" (buffer-name (window-buffer window))))))
              (window-list nil 'nomini))
             (lambda (a b) (> (window-use-time a) (window-use-time b))))))

(defun my/presence--in-code-window (fn &rest args)
  "Around `presence--update-presence': look at the code window, at its cursor."
  (if-let ((window (my/presence--code-window)))
      (with-current-buffer (window-buffer window)
        (save-excursion
          (goto-char (window-point window))
          (apply fn args)))
    (apply fn args)))

(defun my/presence--first-window (_fn)
  "Around `presence--find-non-boring-window' (its pick on connecting):
the code window too, not the first window it comes across.  Nothing
while that's the music page or another ignored buffer: it waits for code."
  (when-let ((window (my/presence--code-window)))
    (unless (and (fboundp 'presence--buffer-boring-p)
                 (presence--buffer-boring-p (buffer-name (window-buffer window))))
      window)))

(defvar presence-boring-buffers-regexp-list)

(with-eval-after-load 'presence
  (setq presence--editor-name "emacs")
  ;; never about Claude, even if it's all that's open
  (add-to-list 'presence-boring-buffers-regexp-list "\\`\\*claude-code\\[")
  (advice-add 'presence--find-non-boring-window :around #'my/presence--first-window)
  (advice-add 'presence--details-and-state :override #'my/presence--details-and-state)
  (advice-add 'presence--update-presence :around #'my/presence--in-code-window))

(provide 'my-presence)

;;; my-presence.el ends here
