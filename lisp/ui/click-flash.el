;;; ui/click-flash.el  -*- lexical-binding: t; -*-

;; right-click a row: it's highlighted as selected while its menu is open

;; Lists with a right-click menu (the music page, the library and
;; playlists, the file tree) highlight the row you right-clicked for as
;; long as its menu is open, so you can see which one the menu is for.
;; The highlight goes when the menu closes, whatever you picked.  Left
;; clicks show nothing extra.

(declare-function my/tab--mix "tabs")
(declare-function my/tab--face-color "tabs")
(defvar my/tab--c-accent)

(defface my/click-selected '((t :inherit highlight :extend t))
  "The row whose right-click menu is open.")

(defun my/click--apply-theme (&rest _)
  "The accent, mixed into the background: clear, not glaring."
  (when (fboundp 'my/tab--mix)
    (let ((bg (my/tab--face-color 'default :background "#1e1f22")))
      (set-face-attribute 'my/click-selected nil
                          :background (my/tab--mix (or (bound-and-true-p my/tab--c-accent) "#3574f0")
                                                   bg 0.3)
                          :inherit 'unspecified :extend t))))

(defun my/click-with-row-selected (pos fn)
  "Call FN (it opens a menu) with the line at POS highlighted as selected;
the highlight goes when FN returns, or if the menu is cancelled."
  (let ((ov (and pos
                 (save-excursion
                   (goto-char pos)
                   (make-overlay (line-beginning-position)
                                 (min (point-max) (1+ (line-end-position))))))))
    (when ov
      (overlay-put ov 'face 'my/click-selected)
      ;; over the cursor's own line highlight
      (overlay-put ov 'priority 10)
      (redisplay t))
    (unwind-protect (funcall fn)
      (when ov (delete-overlay ov)))))

(my/click--apply-theme)
(dolist (fn '(load-theme enable-theme))
  (advice-add fn :after #'my/click--apply-theme))

(provide 'click-flash)

;;; click-flash.el ends here
