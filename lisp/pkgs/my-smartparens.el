;;; pkgs/my-smartparens.el  -*- lexical-binding: t; -*-

;; brackets and quotes come in pairs

;; smartparens closes what you open, skips over closers you type, and
;; deletes both halves together.  On top of its defaults, here:
;;
;;   {|} RET          opens the block: closer two lines down, cursor indented
;;   ( before a word  just (, so wrapping foo in a call doesn't give ()foo
;;   ` in code        only pairs where it means something (JS/TS template
;;                    strings, shell, markdown; comments and strings elsewhere)
;;   <div> in JSX     adds </div>, like HTML does
;;   strict mode      covers the Backspace key too (evil's own backspace
;;                    went around it)
;;
;; All of it, and the rest, is set from Settings (SPC t s, Pairs).

(require 'cl-lib)
(require 'subr-x)

(declare-function sp-pair "smartparens")
(declare-function sp-local-pair "smartparens")
(declare-function sp-backward-delete-char "smartparens")
(declare-function sp-wrap-with-pair "smartparens")
(declare-function show-smartparens-global-mode "smartparens")
(declare-function evil-define-key "evil-core")
(declare-function evil-exit-visual-state "evil-states")
(declare-function treesit-node-at "treesit")
(declare-function treesit-node-parent "treesit")
(declare-function treesit-node-type "treesit")
(declare-function treesit-node-end "treesit")
(declare-function treesit-node-child-by-field-name "treesit")
(declare-function treesit-node-text "treesit")
(defvar smartparens-strict-mode-map)

(use-package smartparens
  :ensure t
  :config
  (require 'smartparens-config)
  (smartparens-global-mode 1))

;;; changing a pair's definition
;; ---------------------------------------------------------------------
;; sp-pair can't be called twice for the same opener with different
;; properties: whatever a call leaves out is set to nil, so the second
;; call undoes the first.  These edit the definition in place instead.

(declare-function sp-get-pair-definition "smartparens")
(declare-function sp--update-local-pairs-everywhere "smartparens")

(defun my/pairs--toggle (open mode prop item on)
  "Add ITEM to (ON) or take it from PROP of OPEN's pair definition for
MODE (t: every mode)."
  (when-let ((pair (sp-get-pair-definition open mode)))
    (let* ((now (plist-get pair prop))
           (now (if (memq (car-safe now) '(:add :rem)) (cdr now) now))
           (new (if on (if (member item now) now (append now (list item))) (remove item now))))
      (plist-put pair prop new))))

(defun my/pairs--refresh ()
  "Open buffers pick up changed pair definitions."
  (ignore-errors (sp--update-local-pairs-everywhere)))

;;; blocks on their own lines
;; ---------------------------------------------------------------------
;; {|} then RET gives
;;   {
;;       |
;;   }

(defvar my/pairs-open-blocks t
  "Non-nil: RET between an opened pair puts the closer on a line of its own.")

(defvar my/pairs--block-openers '("{" "[" "("))

(defun my/pairs-set-open-blocks (on)
  "Open blocks onto their own lines (ON) or not."
  (setq my/pairs-open-blocks on)
  (with-eval-after-load 'smartparens
    (dolist (open my/pairs--block-openers)
      (my/pairs--toggle open t :post-handlers '("||\n[i]" "RET") on))
    (my/pairs--refresh)))

(my/pairs-set-open-blocks my/pairs-open-blocks)

;;; not before a word
;; ---------------------------------------------------------------------
;; |foo then ( gives (|foo, not (|)foo: you're about to wrap foo.

(defvar my/pairs-not-before-word t
  "Non-nil: an opener typed right before a word comes alone.")

(defvar my/pairs--word-openers '("(" "[" "{" "\"" "'" "`"))

(defun my/pairs-set-not-before-word (on)
  (setq my/pairs-not-before-word on)
  (with-eval-after-load 'smartparens
    (dolist (open my/pairs--word-openers)
      (my/pairs--toggle open t :unless 'sp-point-before-word-p on))
    (my/pairs--refresh)))

(my/pairs-set-not-before-word my/pairs-not-before-word)

;;; backticks
;; ---------------------------------------------------------------------
;; Code in Rust, Python, C… has no use for `…`, except in comments and
;; docs (markdown).  JS/TS have template strings, so there they pair.

(defvar my/pairs--quiet-backtick-modes
  '(rust-mode rust-ts-mode python-mode python-ts-mode c-mode c-ts-mode c++-mode c++-ts-mode
              java-mode java-ts-mode css-mode css-ts-mode scss-mode json-ts-mode js-json-mode
              zig-mode))

(with-eval-after-load 'smartparens
  (sp-local-pair my/pairs--quiet-backtick-modes "`" "`" :when '(sp-in-comment-p sp-in-string-p)))

;;; strict mode and the Backspace key
;; ---------------------------------------------------------------------
;; Backspace in insert mode is evil's, or the language's own (Python
;; dedents), so strict mode never saw it: it binds it for insert mode.

(with-eval-after-load 'smartparens
  (with-eval-after-load 'evil
    (evil-define-key 'insert smartparens-strict-mode-map
      (kbd "DEL") #'sp-backward-delete-char
      (kbd "<backspace>") #'sp-backward-delete-char)))

;;; Rust lifetimes
;; ---------------------------------------------------------------------
;; ' pairs for a char ('x'), not for a lifetime: <'a>, &'a, T: 'static,
;; + 'a, and the 'b in <'a, 'b>.  smartparens' own test reads < from the
;; syntax table, which rust-ts-mode doesn't mark.

(defun my/pairs--rust-lifetime-p (&rest _)
  "Non-nil if the ' just typed starts a lifetime."
  (save-excursion
    (backward-char 1)
    (skip-chars-backward " \t")
    (let ((before (char-before)))
      (or (memq before '(?< ?& ?: ?+))
          ;; after a comma: a lifetime only inside <…>
          (and (eq before ?,)
               (let ((depth 0) (found nil) (limit (line-beginning-position)))
                 (while (and (not found) (> (point) limit))
                   (backward-char 1)
                   (pcase (char-after)
                     ((or ?\) ?\] ?>) (setq depth (1+ depth)))
                     ((or ?\( ?\[) (if (zerop depth) (setq found 'other) (setq depth (1- depth))))
                     (?< (if (zerop depth) (setq found 'angle) (setq depth (1- depth))))))
                 (eq found 'angle)))))))

(with-eval-after-load 'smartparens-rust
  (dolist (mode '(rust-mode rust-ts-mode))
    (my/pairs--toggle "'" mode :unless 'my/pairs--rust-lifetime-p t))
  (my/pairs--refresh))

;;; closing JSX tags
;; ---------------------------------------------------------------------

(defvar my/pairs-close-jsx-tags t "Non-nil: typing <div> in JSX/TSX adds </div>.")

(defun my/pairs--jsx-opening-at (pos)
  "The JSX opening element ending at POS, or nil."
  (let ((node (ignore-errors (treesit-node-at (1- pos)))))
    (while (and node (not (member (treesit-node-type node) '("jsx_opening_element" "program"))))
      (setq node (treesit-node-parent node)))
    (and node (equal (treesit-node-type node) "jsx_opening_element")
         (= (treesit-node-end node) pos)
         node)))

(defun my/pairs--close-jsx-tag ()
  "After > closes a JSX tag, add its closing tag after the cursor."
  (when (and my/pairs-close-jsx-tags (eq last-command-event ?>)
             (not (eq (char-before (1- (point))) ?/)))
    (when-let ((node (my/pairs--jsx-opening-at (point))))
      (let ((name (treesit-node-child-by-field-name node "name")))
        (unless (save-excursion (looking-at-p (format "[ \t]*</%s>" (if name (regexp-quote (treesit-node-text name t)) ""))))
          (save-excursion (insert (format "</%s>" (if name (treesit-node-text name t) "")))))))))

(defun my/pairs--jsx-setup ()
  (add-hook 'post-self-insert-hook #'my/pairs--close-jsx-tag nil t))

(dolist (hook '(tsx-ts-mode-hook js-ts-mode-hook))
  (add-hook hook #'my/pairs--jsx-setup))

;;; wrapping in visual mode
;; ---------------------------------------------------------------------
;; Select (v, V) then ( [ { " ' or ` puts the pair around the selection.
;; Off by default: in visual mode ( and " mean other things to vim.

(defvar my/pairs-visual-wrap nil
  "Non-nil: in visual mode, typing an opener wraps the selection.")

(defun my/pairs--visual-wrapper (open)
  (lambda ()
    (interactive)
    (let ((start (region-beginning)) (end (region-end)))
      (evil-exit-visual-state)
      (save-excursion
        (goto-char start)
        (push-mark end t t)
        (sp-wrap-with-pair open)))))

(defvar my/pairs--visual-keys '("(" "[" "{" "\"" "'" "`"))

(defun my/pairs-set-visual-wrap (on)
  (setq my/pairs-visual-wrap on)
  (with-eval-after-load 'evil
    (with-eval-after-load 'smartparens
      (dolist (open my/pairs--visual-keys)
        (evil-define-key 'visual smartparens-mode-map (kbd open)
          (and on (my/pairs--visual-wrapper open)))))))

(defvar smartparens-mode-map)
(my/pairs-set-visual-wrap my/pairs-visual-wrap)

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
