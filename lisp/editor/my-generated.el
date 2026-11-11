;;; editor/my-generated.el  -*- lexical-binding: t; -*-

;; the code build scripts generate, opened like any other file

;; Rust build scripts (build.rs) write code into OUT_DIR, deep inside
;; target/ under a hashed folder that changes as things rebuild.  This
;; finds the newest output of every package in the cargo workspace and
;; opens a file from it read-only, so you can read what was generated.
;;
;; Keys
;; ---------------------------------------------------------------------
;;   SPC c g   pick a generated file (this package's first)
;;   gr        in one: jump to the newest version of it
;;   ("generated" in search, too)

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'json)

(declare-function evil-define-key "evil-core")

;;; finding it
;; ---------------------------------------------------------------------

(defun my/generated--metadata (dir)
  "cargo's view of the workspace DIR is in: (:target DIR :packages ((NAME . MANIFEST-DIR) ...))."
  (let ((default-directory dir))
    (with-temp-buffer
      (when (eq 0 (call-process "cargo" nil (list t nil) nil
                                "metadata" "--format-version" "1" "--no-deps" "--offline"))
        (goto-char (point-min))
        (let* ((json (json-parse-buffer :object-type 'alist :array-type 'list))
               (packages (alist-get 'packages json)))
          (list :target (alist-get 'target_directory json)
                :packages
                (mapcar (lambda (p)
                          (cons (alist-get 'name p)
                                (file-name-directory (alist-get 'manifest_path p))))
                        ;; only packages with a build script make anything
                        (seq-filter (lambda (p)
                                      (seq-some (lambda (target)
                                                  (member "custom-build" (alist-get 'kind target)))
                                                (alist-get 'targets p)))
                                    packages))))))))

(defun my/generated--newest-out (target package)
  "The newest OUT_DIR of PACKAGE under TARGET that holds .rs files, or nil."
  (let ((dirs (seq-filter
               (lambda (d) (directory-files d nil "\\.rs\\'"))
               (append (file-expand-wildcards (format "%s/debug/build/%s-*/out" target package))
                       (file-expand-wildcards (format "%s/debug/build/%s-*/out" target
                                                      (replace-regexp-in-string "-" "_" package)))))))
    (car (sort (delete-dups dirs)
               (lambda (a b) (time-less-p (my/generated--mtime b) (my/generated--mtime a)))))))

(defun my/generated--mtime (dir)
  "The newest change to a .rs file in DIR."
  (let ((times (mapcar (lambda (f) (file-attribute-modification-time (file-attributes f)))
                       (directory-files dir t "\\.rs\\'"))))
    (if times (car (sort times (lambda (a b) (time-less-p b a)))) 0)))

(defun my/generated-files (dir)
  "Every generated file in the workspace DIR is in: ((LABEL . PATH) ...).
The package DIR is inside comes first."
  (let* ((meta (or (my/generated--metadata dir)
                   (user-error "Not in a cargo project")))
         (target (plist-get meta :target))
         ;; real paths both sides (~/bine is a symlink into the vault)
         (here (file-truename (expand-file-name dir)))
         (in-here (lambda (p) (string-prefix-p (file-truename (cdr p)) here)))
         ;; the package you're in first
         (packages (append (seq-filter in-here (plist-get meta :packages))
                           (seq-remove in-here (plist-get meta :packages))))
         out)
    (dolist (p packages)
      (when-let ((out-dir (my/generated--newest-out target (car p))))
        (dolist (f (directory-files out-dir nil "\\.rs\\'"))
          (push (cons (format "%s › %s" (car p) f) (expand-file-name f out-dir)) out))))
    (nreverse out)))

;;; showing it
;; ---------------------------------------------------------------------

(defvar-local my/generated--package nil)
(defvar-local my/generated--name nil)

(defvar my/generated-mode-map (make-sparse-keymap))

(define-minor-mode my/generated-mode
  "A generated file: read-only, with where it came from on top."
  :keymap my/generated-mode-map
  (when (fboundp 'evil-normalize-keymaps) (evil-normalize-keymaps))
  (when my/generated-mode
    (setq-local header-line-format
                `(" " ,(propertize "GENERATED" 'face '(:weight semibold :height 0.85 :inherit shadow))
                  "  " ,(or my/generated--package "") " · " ,(or my/generated--name "")
                  ,(propertize "   from build.rs, read-only · gr: newest version" 'face 'shadow)))))

(defun my/generated-open (path &optional package)
  "Open the generated file PATH read-only, without a language server."
  (let ((buffer (cl-letf (((symbol-function 'lsp) #'ignore)
                          ((symbol-function 'lsp-deferred) #'ignore))
                  (find-file-noselect path))))
    (with-current-buffer buffer
      (setq my/generated--package package
            my/generated--name (file-name-nondirectory path))
      (read-only-mode 1)
      (my/generated-mode 1)
      (setq-local auto-revert-verbose nil)
      (auto-revert-mode 1)
      (rename-buffer (format "‹%s› %s" (or package "generated") (file-name-nondirectory path)) t))
    (switch-to-buffer buffer)))

(defun my/generated (choice)
  "Open a file a build script generated (this package's first)."
  (interactive
   (let* ((files (my/generated-files (or (and buffer-file-name (file-name-directory buffer-file-name))
                                         default-directory))))
     (unless files (user-error "Nothing generated yet: build the project first"))
     (list (assoc (completing-read "Generated file: " files nil t) files))))
  (my/generated-open (cdr choice) (car (split-string (car choice) " › "))))

(defun my/generated-newest ()
  "Swap to the newest version of this generated file (cargo moves them on rebuilds)."
  (interactive)
  (let* ((name my/generated--name)
         (package my/generated--package)
         (files (my/generated-files default-directory))
         (newest (cdr (assoc (format "%s › %s" package name) files))))
    (cond ((null newest) (user-error "No %s in %s's newest build" name package))
          ((equal (expand-file-name newest) (expand-file-name buffer-file-name))
           (revert-buffer t t t)
           (message "Already the newest"))
          (t (let ((old (current-buffer)))
               (my/generated-open newest package)
               (kill-buffer old))))))

(defun my/generated-pick ()
  (interactive)
  (if (fboundp 'my/with-vertico) (my/with-vertico #'my/generated) (call-interactively #'my/generated)))

(with-eval-after-load 'evil
  (evil-define-key 'normal my/generated-mode-map "gr" #'my/generated-newest)
  (evil-define-key 'normal 'global (kbd "<leader>cg") #'my/generated-pick))

(with-eval-after-load 'which-key
  (which-key-add-key-based-replacements "SPC c g" "generated code (build.rs)"))

(provide 'my-generated)

;;; my-generated.el ends here
