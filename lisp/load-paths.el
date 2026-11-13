;;; lisp/load-paths.el  -*- lexical-binding: t; -*-

;; where the config's own code is: init.el and the tests both load this

;; Exactly these folders go on the load path, nothing found by walking:
;;
;;   lisp/core lisp/editor lisp/pkgs lisp/runtime lisp/ui
;;                     the config's modules, one level each
;;   lisp/extpkgs/NAME  each vendored package (the only place they
;;                     live), its own folder only (not its icons/,
;;                     images/, .git/ or .github/)
;;
;; A new module group is a new entry in `my/load-path-groups'; a new
;; vendored package just needs its folder in extpkgs/.

(require 'seq)

(defvar my/load-path-groups '("core" "editor" "pkgs" "runtime" "ui")
  "The config's module folders under lisp/.")

(defun my/load-path-dirs (root)
  "The folders under ROOT (the .emacs.d) that hold code to load."
  (let ((lisp (expand-file-name "lisp" root)))
    (append
     (mapcar (lambda (group) (expand-file-name group lisp)) my/load-path-groups)
     ;; a vendored package counts when its folder has .el files at the top
     (seq-filter (lambda (dir) (directory-files dir nil "\\.el\\'" t 1))
                 (seq-filter #'file-directory-p
                             (directory-files (expand-file-name "extpkgs" lisp) t "\\`[^.]"))))))

(defun my/load-path-setup (root)
  "Put ROOT's code folders on `load-path'."
  (dolist (dir (reverse (my/load-path-dirs root)))
    (add-to-list 'load-path dir)))

(provide 'load-paths)

;;; load-paths.el ends here
