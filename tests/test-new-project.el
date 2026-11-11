;;; tests/test-new-project.el  -*- lexical-binding: t; -*-

;; project templates: listing, merging, filling in, making

(require 'my-new-project)
(require 'my-run)
(require 'buffers)

(ert-deftest new-project/templates-are-listed-in-order ()
  (let ((ids (mapcar (lambda (tp) (plist-get tp :id)) (my/templates))))
    (dolist (id '("react" "react-service" "rust-service" "rust-service-postgres" "rust-bin" "rust-lib"))
      (should (member id ids)))
    (should (equal (car ids) "react"))
    (should (seq-every-p (lambda (tp) (plist-get tp :title)) (my/templates)))))

(ert-deftest new-project/extends-and-includes-merge ()
  (let ((files (mapcar #'car (my/template-files "react-service"))))
    ;; the service's files, the react app under ui/, and its own on top
    (should (member "src/server.rs" files))
    (should (member "ui/package.json" files))
    (should (member "ui/src/main.tsx" files))
    (should (= 1 (seq-count (lambda (f) (equal f "ui/vite.config.ts")) files)))
    (should (string-match-p "react-service/ui/vite.config.ts\\'"
                            (cdr (assoc "ui/vite.config.ts" (my/template-files "react-service"))))))
  ;; the postgres one replaces the service's managers, keeps its server
  (let ((files (my/template-files "rust-service-postgres")))
    (should (string-match-p "rust-service-postgres/" (cdr (assoc "src/managers/mod.rs" files))))
    (should (string-match-p "/rust-service/src/server.rs\\'" (cdr (assoc "src/server.rs" files))))))

(ert-deftest new-project/inherits-what-to-run-after ()
  (should (equal (my/template-get (my/template-read "rust-service-postgres") :after) '("cargo fetch")))
  (should (member "cd ui && npm install" (my/template-get (my/template-read "react-service") :after))))

(ert-deftest new-project/names-are-checked ()
  (should (my/new-project-valid-name-p "my-app_2"))
  (should-not (my/new-project-valid-name-p "2app"))
  (should-not (my/new-project-valid-name-p "my app"))
  (should-not (my/new-project-valid-name-p "../evil")))

(ert-deftest new-project/every-template-makes-a-clean-project ()
  (dolist (tp (my/templates))
    (my-test-with-dir parent
      (cl-letf (((symbol-function 'my/template--free-port) (lambda (from) from)))
        (let* ((root (my/new-project-create (plist-get tp :id) "demo-app" parent))
               (files (directory-files-recursively root "" nil (lambda (d) (not (string-suffix-p "/.git" d))))))
          ;; nothing left to fill in, and no dot- names
          (dolist (f files)
            (unless (string-match-p "/\\.git/" f)
              (should-not (string-match-p "dot-" (file-name-nondirectory f)))
              (with-temp-buffer
                (insert-file-contents f)
                (should-not (string-match-p "{{[a-zA-Z_-]+}}" (buffer-string))))))
          (should (file-directory-p (expand-file-name ".git" root)))
          (should (file-exists-p (expand-file-name (my/template-get tp :open) root)))
          ;; its run configurations read, with the docs on top
          (let ((run (expand-file-name ".emacs-run.eld" root)))
            (should (file-exists-p run))
            (should (my/run--custom-configs root))
            (with-temp-buffer
              (insert-file-contents run)
              (should (string-match-p ":watch" (buffer-string)))))
          (when (file-exists-p (expand-file-name ".emacs-containers.eld" root))
            (with-temp-buffer
              (insert-file-contents (expand-file-name ".emacs-containers.eld" root))
              (let ((containers (read (current-buffer))))
                (should (equal (plist-get (car containers) :name) "demo-app-pg"))))))))))

(ert-deftest new-project/fills-in-names-and-ports ()
  (my-test-with-dir parent
    (cl-letf (((symbol-function 'my/template--free-port) (lambda (from) (+ from 7))))
      (let ((root (my/new-project-create "rust-service" "demo-app" parent)))
        (with-temp-buffer
          (insert-file-contents (expand-file-name "src/main.rs" root))
          (should (string-match-p "DEMO_APP_APP" (buffer-string))))
        (with-temp-buffer
          (insert-file-contents (expand-file-name "src/config.rs" root))
          (should (string-match-p "port: 3007" (buffer-string))))))))

(ert-deftest new-project/wont-write-over-files ()
  (my-test-with-dir parent
    (make-directory (expand-file-name "taken" parent))
    (write-region "x" nil (expand-file-name "taken/keep.txt" parent))
    (should-error (my/new-project-create "rust-bin" "taken" parent) :type 'user-error)))

(ert-deftest new-project/lisp-scratch-has-the-usual-comment ()
  (let ((old (get-buffer "*scratch*")))
    (when old (with-current-buffer old (rename-buffer "*scratch-kept-by-test*")))
    (unwind-protect
        (save-window-excursion
          (let ((buffer (my/scratch-elisp)))
            (with-current-buffer buffer
              (should (derived-mode-p 'lisp-interaction-mode))
              (should (string-prefix-p ";; This buffer is for text that is not saved" (buffer-string))))
            (let ((fresh (my/scratch-elisp t)))
              (should-not (eq fresh buffer))
              (kill-buffer fresh))
            (kill-buffer buffer)))
      (when old (with-current-buffer old (rename-buffer "*scratch*"))))))

;;; test-new-project.el ends here
