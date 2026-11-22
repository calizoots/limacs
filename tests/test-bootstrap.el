;;; tests/test-bootstrap.el  -*- lexical-binding: t; -*-

;; the load path: the config's folders, and nothing found by walking

(ert-deftest bootstrap/only-code-folders ()
  (let ((dirs (mapcar (lambda (d) (file-relative-name d my-test-root))
                      (my/load-path-dirs my-test-root))))
    (dolist (group '("lisp/core" "lisp/editor" "lisp/pkgs" "lisp/runtime" "lisp/ui"))
      (should (member group dirs)))
    (should (member "lisp/extpkgs/web-mode" dirs))
    ;; a package's own subfolders aren't code
    (should-not (seq-find (lambda (d) (string-match-p "icons\\|images\\|\\.git" d)) dirs))
    (should (seq-every-p (lambda (d) (<= (length (split-string d "/")) 3)) dirs))))

(ert-deftest bootstrap/every-module-init-loads-is-found ()
  ;; each (require 'my-...) in init.el resolves from those folders
  (let ((modules '()))
    (with-temp-buffer
      (insert-file-contents (expand-file-name "init.el" my-test-root))
      (while (re-search-forward "^(require '\\([^)]+\\))" nil t)
        (push (match-string 1) modules)))
    (should (> (length modules) 30))
    (dolist (module modules)
      (should (locate-library module)))))

(ert-deftest bootstrap/vendored-packages-live-in-extpkgs-only ()
  ;; one home for them: lisp/extpkgs (includes/ is gone)
  (should-not (file-exists-p (expand-file-name "includes" my-test-root)))
  (dolist (lib '("web-mode" "smali-mode" "ligature" "lv" "posframe"))
    (should (string-prefix-p (expand-file-name "lisp/extpkgs/" my-test-root)
                             (locate-library lib)))))

(require 'platform)

(ert-deftest bootstrap/mac-tool-folders-go-first-once-and-only-if-there ()
  (let* ((dir (make-temp-file "tools" t))
         (missing (expand-file-name "not-there" dir))
         (exec-path (list "/usr/bin" dir))
         (process-environment (cons (concat "PATH=/usr/bin" path-separator dir) process-environment)))
    (unwind-protect
        (progn
          (my/platform-add-tool-dirs (list dir missing))
          (should (equal exec-path (list dir "/usr/bin")))
          (should (equal (getenv "PATH") (concat dir path-separator "/usr/bin"))))
      (delete-directory dir t))))

;;; test-bootstrap.el ends here
