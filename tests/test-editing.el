;;; tests/test-editing.el  -*- lexical-binding: t; -*-

;; indentation per language, following a file, and the preview

(require 'my-editing)

(defmacro my-test-with-indent (&rest body)
  "BODY with the indentation settings back to their defaults afterwards."
  `(let ((my/indent-width 4) (my/indent-tabs nil) (my/indent-overrides nil) (my/indent-detect nil))
     (unwind-protect (progn ,@body)
       (let ((my/indent-width 4) (my/indent-tabs nil) (my/indent-overrides nil))
         (my/indent-apply)))))

(ert-deftest editing/a-language-can-have-its-own-width ()
  (my-test-with-indent
   (setq my/indent-overrides '((js . 2)))
   (my/indent-apply)
   (should (= (my/indent-width-for 'js) 2))
   (should (= (my/indent-width-for 'rust) 4))
   (should (= (default-value 'js-indent-level) 2))
   (should (= (default-value 'c-basic-offset) 4))))

(ert-deftest editing/open-buffers-follow-a-change ()
  (my-test-with-indent
   (with-temp-buffer
     (js-mode)
     (should (= js-indent-level 4))
     (setq my/indent-width 2 my/indent-tabs t)
     (my/indent-apply)
     ;; temp buffers have no file: only code modes are touched
     (should (= js-indent-level 2))
     (should (= tab-width 2))
     (should indent-tabs-mode))))

(ert-deftest editing/json-doesnt-change-javascript ()
  (my-test-with-indent
   (setq my/indent-overrides '((json . 8)))
   (my/indent-apply)
   (should (= (default-value 'js-indent-level) 4))
   (with-temp-buffer
     (js-json-mode)
     (should (= js-indent-level 8)))))

(ert-deftest editing/guesses-how-a-file-is-indented ()
  (with-temp-buffer
    (insert "a {\n  b {\n    c\n  }\n  d\n  e {\n    f\n  }\n}\nx {\n  y\n}\n")
    (should (equal (my/indent-guess) '(nil . 2))))
  (with-temp-buffer
    (insert (mapconcat (lambda (_) "\tline") (number-sequence 1 10) "\n"))
    (should (eq (car (my/indent-guess)) t)))
  ;; too little to go on
  (with-temp-buffer
    (insert "one\ntwo\n")
    (should-not (my/indent-guess))))

(ert-deftest editing/preview-draws-the-indentation ()
  (my-test-with-indent
   (setq my/indent-width 2)
   (let ((lines (split-string (my/indent-preview 'rust) "\n")))
     (should (string-prefix-p "fn main" (nth 0 lines)))
     ;; one level: two dots
     (should (string-prefix-p "··let" (nth 1 lines)))
     (should (string-prefix-p "······println" (nth 4 lines))))
   (setq my/indent-tabs t)
   (should (string-prefix-p "→ let" (nth 1 (split-string (my/indent-preview 'rust) "\n"))))))

(ert-deftest editing/trim-on-save-only-when-asked ()
  (with-temp-buffer
    (prog-mode)
    (insert "x   \n")
    (let ((my/save-trim-whitespace nil)) (my/save--tidy))
    (should (equal (buffer-string) "x   \n"))
    (let ((my/save-trim-whitespace t)) (my/save--tidy))
    (should (equal (buffer-string) "x\n"))))

;;; test-editing.el ends here
