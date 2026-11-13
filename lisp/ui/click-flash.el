;;; ui/click-flash.el  -*- lexical-binding: t; -*-

;; a row you click lights up for a moment, like a pressed button

;; Lists you click into (the music page, the library and playlists, the
;; file tree) show the press: the clicked row flashes in the theme's
;; accent and fades out over a quarter of a second.  Code doesn't (a
;; click there is just moving the cursor).

(require 'pulse)

(declare-function my/tab--mix "tabs")
(declare-function my/tab--face-color "tabs")
(defvar my/tab--c-accent)

(defvar my/click-flash-seconds 0.25
  "How long a clicked row stays lit (it fades out over this).")

(defface my/click-flash '((t :inherit highlight :extend t))
  "A row the moment you click it.")

(defun my/click-flash--apply-theme (&rest _)
  "The accent, mixed into the background: clear, not glaring."
  (when (fboundp 'my/tab--mix)
    (let ((bg (my/tab--face-color 'default :background "#1e1f22")))
      (set-face-attribute 'my/click-flash nil
                          :background (my/tab--mix (or (bound-and-true-p my/tab--c-accent) "#3574f0")
                                                   bg 0.35)
                          :inherit 'unspecified :extend t))))

(defun my/click-flash (&optional pos)
  "Light up the line at POS (or point) for a moment, fading out."
  (save-excursion
    (when pos (goto-char pos))
    (let* ((pulse-flag t)
           (pulse-iterations 8)
           (pulse-delay (/ my/click-flash-seconds pulse-iterations)))
      (pulse-momentary-highlight-region (line-beginning-position)
                                        (min (point-max) (1+ (line-end-position)))
                                        'my/click-flash))))

(my/click-flash--apply-theme)
(dolist (fn '(load-theme enable-theme))
  (advice-add fn :after #'my/click-flash--apply-theme))

(provide 'click-flash)

;;; click-flash.el ends here
