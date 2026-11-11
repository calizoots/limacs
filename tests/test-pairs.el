;;; tests/test-pairs.el  -*- lexical-binding: t; -*-

;; brackets and quotes, typed for real in insert mode

(require 'smartparens)
(require 'smartparens-config)
(require 'my-smartparens)
(smartparens-global-mode 1)

(defun my-test-type (mode start keys)
  "In MODE, START (‸ is the cursor), type KEYS in insert mode: the result."
  (save-window-excursion
    (with-current-buffer (get-buffer-create " *pairs*")
      (switch-to-buffer (current-buffer))
      (erase-buffer)
      (cl-letf (((symbol-function 'lsp) #'ignore) ((symbol-function 'lsp-deferred) #'ignore))
        (funcall mode))
      (insert start)
      (goto-char (point-min)) (search-forward "‸") (delete-char -1)
      (evil-local-mode 1)
      (evil-insert-state)
      (execute-kbd-macro (kbd keys))
      (prog1 (concat (buffer-substring-no-properties (point-min) (point)) "‸"
                     (buffer-substring-no-properties (point) (point-max)))
        (evil-normal-state)
        (set-buffer-modified-p nil)))))

(defun my-test-rust-mode ()
  (if (treesit-language-available-p 'rust) 'rust-ts-mode 'prog-mode))

(ert-deftest pairs/brackets-and-quotes-close ()
  (should (equal (my-test-type 'prog-mode "‸" "(") "(‸)"))
  (should (equal (my-test-type 'prog-mode "‸" "( a )") "(a)‸"))
  (should (equal (my-test-type 'prog-mode "x ‸" "( <backspace>") "x ‸")))

(ert-deftest pairs/blocks-open-onto-their-own-lines ()
  (let ((my/pairs-open-blocks nil))
    (my/pairs-set-open-blocks t)
    (should (string-match-p "{\n *‸\n}" (my-test-type (my-test-rust-mode) "fn f() ‸" "{ RET")))
    ;; the other pair settings mustn't undo it
    (my/pairs-set-not-before-word t)
    (should (string-match-p "{\n *‸\n}" (my-test-type (my-test-rust-mode) "fn f() ‸" "{ RET")))))

(ert-deftest pairs/nothing-added-before-a-word ()
  (my/pairs-set-not-before-word t)
  (should (equal (my-test-type 'prog-mode "x = ‸foo" "(") "x = (‸foo"))
  (my/pairs-set-not-before-word nil)
  (should (equal (my-test-type 'prog-mode "x = ‸foo" "(") "x = (‸)foo"))
  (my/pairs-set-not-before-word t))

(ert-deftest pairs/rust-lifetimes-arent-chars ()
  (skip-unless (treesit-language-available-p 'rust))
  (should (equal (my-test-type 'rust-ts-mode "fn f‸" "< ' a") "fn f<'a‸>"))
  (should (equal (my-test-type 'rust-ts-mode "struct S‸" "< ' a , ' b") "struct S<'a,'b‸>"))
  (should (equal (my-test-type 'rust-ts-mode "fn f(x: &‸" "' a") "fn f(x: &'a‸"))
  ;; chars still pair
  (should (equal (my-test-type 'rust-ts-mode "let c = ‸" "' x") "let c = 'x‸'"))
  (should (equal (my-test-type 'rust-ts-mode "let v = vec![‸]" "' a ' , ' b") "let v = vec!['a','b‸']")))

(ert-deftest pairs/no-backticks-in-rust-code ()
  (skip-unless (treesit-language-available-p 'rust))
  (should (equal (my-test-type 'rust-ts-mode "let x = ‸" "`") "let x = `‸"))
  (should (equal (my-test-type 'rust-ts-mode "/// see ‸" "`") "/// see `‸`")))

(ert-deftest pairs/strict-mode-covers-backspace ()
  (smartparens-global-strict-mode 1)
  (unwind-protect
      (should (equal (my-test-type 'prog-mode "(foo)‸" "<backspace>") "(foo‸)"))
    (smartparens-global-strict-mode -1))
  (should (equal (my-test-type 'prog-mode "(foo)‸" "<backspace>") "(foo‸")))

(ert-deftest pairs/jsx-tags-close ()
  (skip-unless (treesit-language-available-p 'tsx))
  (should (equal (my-test-type 'tsx-ts-mode "const a = ‸" "< d i v >") "const a = <div>‸</div>"))
  (should (equal (my-test-type 'tsx-ts-mode "const a = ‸" "< i m g / >") "const a = <img/>‸"))
  ;; generics aren't tags
  (should (equal (my-test-type 'tsx-ts-mode "let v: Array‸" "< s t r i n g >") "let v: Array<string>‸")))

;;; test-pairs.el ends here
