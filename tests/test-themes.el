;;; tests/test-themes.el  -*- lexical-binding: t; -*-

;; the theme picker's list

(require 'theme-collection)
(defvar my/themes)

(ert-deftest themes/yours-first-then-dark-then-light ()
  (cl-letf (((symbol-function 'custom-available-themes)
             (lambda () '(zenburn leuven doom-one ayu catppuccin modus-operandi))))
    (let ((my/themes '(modus-operandi doom-one)))
      ;; yours in your order, then dark A-Z, then light; helper files left out
      (should (equal (my/themes-all) '(modus-operandi doom-one catppuccin zenburn leuven)))
      (should (equal (my/themes--group 'doom-one) "Yours"))
      (should (equal (my/themes--group 'leuven) "Light"))
      (should (equal (my/themes--group 'zenburn) "Dark")))))

(ert-deftest themes/tab-pictures-change-with-the-theme ()
  (require 'tabs)
  (let ((before (my/tab--svg 10 "#000000" nil "")))
    (my/tab-apply-theme)
    ;; same colours, still a new picture: Emacs would otherwise keep the old one
    (should-not (equal before (my/tab--svg 10 "#000000" nil "")))
    (should-not (equal (substring-no-properties (my/tab--picture "<svg a/>"))
                       (substring-no-properties (my/tab--picture "<svg b/>"))))))

(ert-deftest themes/tidy-takes-out-stripes-and-stray-underlines ()
  (unless (facep 'neo-banner-face) (make-face 'neo-banner-face))
  (let ((saved (mapcar (lambda (f) (cons f (face-attribute f :underline nil nil)))
                       '(italic link neo-banner-face)))
        (fringe (face-attribute 'fringe :background nil nil)))
    (unwind-protect
        (progn
          (set-face-attribute 'italic nil :underline t)
          (set-face-attribute 'neo-banner-face nil :underline '(:style wave))
          (set-face-attribute 'link nil :underline t)
          (my/themes-tidy)
          (should-not (face-attribute 'italic :underline nil nil))
          ;; squiggles stay, and so do real links
          (should (equal (face-attribute 'neo-banner-face :underline nil nil) '(:style wave)))
          (should (eq (face-attribute 'link :underline nil nil) t))
          (set-face-attribute 'neo-banner-face nil :underline t)
          (my/themes-tidy)
          (should-not (face-attribute 'neo-banner-face :underline nil nil)))
      (pcase-dolist (`(,f . ,u) saved) (when (facep f) (set-face-attribute f nil :underline u)))
      (set-face-attribute 'fringe nil :background fringe))))
