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
