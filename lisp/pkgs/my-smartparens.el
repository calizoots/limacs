;;; pkgs/my-smartparens.el  -*- lexical-binding: t; -*-

;; brackets and quotes come in pairs

;; smartparens closes what you open, skips over closers you type, and
;; deletes both halves together.  The rest is set from Settings
;; (SPC t s, Pairs): strict mode, wrapping a selection, highlighting the
;; matching bracket, and opening {} [] () blocks onto their own lines.

(require 'cl-lib)

(declare-function sp-pair "smartparens")
(declare-function show-smartparens-global-mode "smartparens")

(use-package smartparens
  :ensure t
  :config
  (require 'smartparens-config)
  (smartparens-global-mode 1))

;;; blocks on their own lines
;; ---------------------------------------------------------------------
;; {|} then RET gives
;;   {
;;       |
;;   }

(defvar my/pairs-open-blocks nil
  "Non-nil: RET between an opened pair puts the closer on a line of its own.")

(defvar my/pairs--block-openers '("{" "[" "("))

(defun my/pairs-set-open-blocks (on)
  "Open blocks onto their own lines (ON) or not."
  (setq my/pairs-open-blocks on)
  (with-eval-after-load 'smartparens
    (dolist (open my/pairs--block-openers)
      (sp-pair open nil :post-handlers (list (if on :add :rem) '("||\n[i]" "RET"))))))

(my/pairs-set-open-blocks my/pairs-open-blocks)

;;; the matching bracket
;; ---------------------------------------------------------------------

(defun my/pairs-highlight ()
  "How the bracket matching the one at the cursor is shown: nil, `emacs' or `smartparens'."
  (cond ((bound-and-true-p show-smartparens-global-mode) 'smartparens)
        ((bound-and-true-p show-paren-mode) 'emacs)))

(defun my/pairs-set-highlight (how)
  "Show the matching bracket HOW: nil (not at all), `emacs' or `smartparens'."
  (show-paren-mode (if (eq how 'emacs) 1 -1))
  (if (eq how 'smartparens)
      (show-smartparens-global-mode 1)
    (when (fboundp 'show-smartparens-global-mode) (show-smartparens-global-mode -1))))

(provide 'my-smartparens)

;;; my-smartparens.el ends here
