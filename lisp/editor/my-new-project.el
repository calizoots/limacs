;;; editor/my-new-project.el  -*- lexical-binding: t; -*-

;; New project: make one from a template, ready to run

;; Pick a template (React app, React + Rust service, Rust service with or
;; without Postgres, Rust executable or library), a name and a folder.
;; The files are written with the name and free ports filled in, git is
;; set up, and the project opens in a tab of its own on its main file.
;; Anything the template runs after (npm install, cargo fetch) starts in
;; the Run panel.
;;
;; Every template comes with a .emacs-run.eld (its run configurations,
;; with how to write more at the top), and ones with a database with a
;; .emacs-containers.eld.
;;
;; Templates are folders in ~/.emacs.d/templates/; a new folder is a new
;; template.  templates/README.md says how they're written.
;;
;; Keys
;; ---------------------------------------------------------------------
;;   SPC p n     New project…   (also n on the Welcome page, and in search)

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(declare-function my/project-switch "projects")
(declare-function my/run-start "my-run")
(declare-function my/run-panel-show "my-run")
(declare-function my/containers--free-port "my-containers")
(declare-function my/with-vertico "my-vertico")
(declare-function evil-define-key "evil-core")

(defvar my/templates-directory (locate-user-emacs-file "templates/")
  "Where the project templates are, one folder each.")

(defvar my/new-project-directory (expand-file-name "~/")
  "Where new projects go (the last folder used).")

(defvar my/new-project-ports '((port . 3000) (web_port . 5173) (db_port . 5432))
  "Where each kind of port starts looking for a free one.")

;;; reading templates
;; ---------------------------------------------------------------------

(defun my/template-read (id)
  "Template ID's template.eld, with :id added, or nil."
  (let ((file (expand-file-name "template.eld" (expand-file-name id my/templates-directory))))
    (when (file-exists-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (append (list :id id) (read (current-buffer)))))))

(defun my/templates ()
  "Every template, in their :order."
  (when (file-directory-p my/templates-directory)
    (sort (delq nil (mapcar #'my/template-read
                            (seq-filter (lambda (name)
                                          (file-directory-p (expand-file-name name my/templates-directory)))
                                        (directory-files my/templates-directory nil "\\`[^.]"))))
          (lambda (a b) (< (or (plist-get a :order) 100) (or (plist-get b :order) 100))))))

(defun my/template-get (template key)
  "KEY of TEMPLATE, or of the template it extends."
  (or (plist-get template key)
      (when-let ((parent (and (plist-get template :extends)
                              (my/template-read (plist-get template :extends)))))
        (my/template-get parent key))))

(defun my/template-files (id &optional prefix)
  "TEMPLATE ID's files as ((WHERE-IN-THE-PROJECT . SOURCE) ...), the
ones it extends and includes first (later ones replace earlier)."
  (let* ((template (or (my/template-read id) (error "No template %s" id)))
         (dir (expand-file-name id my/templates-directory))
         (files '()))
    (when-let ((parent (plist-get template :extends)))
      (setq files (my/template-files parent prefix)))
    (pcase-dolist (`(,other . ,under) (plist-get template :include))
      (setq files (append files (my/template-files other (concat prefix (file-name-as-directory under))))))
    (dolist (source (directory-files-recursively dir "" nil))
      (let ((rel (file-relative-name source dir)))
        (unless (equal rel "template.eld")
          (let ((where (concat prefix rel)))
            (setq files (append (seq-remove (lambda (f) (equal (car f) where)) files)
                                (list (cons where source))))))))
    files))

;;; filling in
;; ---------------------------------------------------------------------

(defun my/template--dotted (path)
  "PATH with each dot-NAME part as .NAME."
  (mapconcat (lambda (part) (if (string-prefix-p "dot-" part) (concat "." (substring part 4)) part))
             (split-string path "/")
             "/"))

(defun my/template--free-port (from)
  (if (fboundp 'my/containers--free-port)
      (or (ignore-errors (my/containers--free-port from)) from)
    from))

(defun my/template-vars (name template)
  "The placeholders for project NAME from TEMPLATE: (KEY . TEXT)."
  (let* ((crate (replace-regexp-in-string "[^a-zA-Z0-9_]" "_" name))
         (vars `(("name" . ,name)
                 ("crate" . ,crate)
                 ("TASK" . ,(upcase crate))
                 ("title" . ,(capitalize (replace-regexp-in-string "[-_]" " " name)))
                 ("year" . ,(format-time-string "%Y")))))
    (dolist (port (my/template-get template :ports))
      (push (cons (symbol-name port)
                  (number-to-string (my/template--free-port (or (alist-get port my/new-project-ports) 8000))))
            vars))
    (let ((docs (expand-file-name "run-docs.txt" my/templates-directory)))
      (when (file-exists-p docs)
        (push (cons "run-docs" (string-trim-right (with-temp-buffer (insert-file-contents docs) (buffer-string))))
              vars)))
    vars))

(defun my/template-fill (text vars)
  "TEXT with each {{KEY}} of VARS filled in (run-docs first: it has {{name}} in it)."
  (let ((case-fold-search nil))
    (when-let ((docs (assoc "run-docs" vars)))
      (setq text (string-replace "{{run-docs}}" (cdr docs) text)))
    (dolist (var vars)
      (setq text (string-replace (format "{{%s}}" (car var)) (cdr var) text)))
    text))

;;; making a project
;; ---------------------------------------------------------------------

(defun my/new-project-valid-name-p (name)
  (string-match-p "\\`[a-zA-Z][a-zA-Z0-9_-]*\\'" name))

(defun my/new-project-create (id name parent)
  "Make project NAME in PARENT from template ID.  Returns its root.
Nothing runs afterwards here (see `my/new-project')."
  (unless (my/new-project-valid-name-p name)
    (user-error "A name is letters, digits, - and _, starting with a letter"))
  (let* ((template (or (my/template-read id) (user-error "No template %s" id)))
         (root (file-name-as-directory (expand-file-name name parent)))
         (vars (my/template-vars name template)))
    (when (and (file-exists-p root) (directory-files root nil "\\`[^.]\\|\\`\\.[^.]"))
      (user-error "%s already has files in it" (abbreviate-file-name root)))
    (pcase-dolist (`(,where . ,source) (my/template-files id))
      (let ((target (expand-file-name (my/template-fill (my/template--dotted where) vars) root)))
        (make-directory (file-name-directory target) t)
        (with-temp-file target
          (insert-file-contents source)
          (let ((text (my/template-fill (buffer-string) vars)))
            (erase-buffer)
            (insert text)))
        ;; keep scripts runnable
        (when (file-executable-p source) (set-file-modes target (file-modes source)))))
    (unless (file-directory-p (expand-file-name ".git" root))
      (let ((default-directory root))
        (ignore-errors (call-process "git" nil nil nil "init" "-q"))))
    root))

(defun my/new-project--read-template ()
  (let* ((templates (my/templates))
         (choices (mapcar (lambda (tp) (cons (plist-get tp :title) tp)) templates))
         (completion-extra-properties
          (list :annotation-function
                (lambda (title)
                  (let ((doc (plist-get (cdr (assoc title choices)) :doc)))
                    (if doc (concat "   " (propertize doc 'face 'completions-annotations)) ""))))))
    (unless templates (user-error "No templates in %s" my/templates-directory))
    (cdr (assoc (completing-read "New project: " choices nil t) choices))))

(defun my/new-project--after (template root)
  "Start TEMPLATE's after-commands in ROOT, in the Run panel."
  (let (last)
    (dolist (command (my/template-get template :after))
      (setq last (my/run-start (list :name (concat "setup: " command)
                                     :command (list "sh" "-c" command))
                               root)))
    (when (and last (fboundp 'my/run-panel-show))
      (my/run-panel-show root last))))

(defun my/new-project (template name parent)
  "Make a project from TEMPLATE called NAME in PARENT, and open it."
  (interactive
   (let* ((template (if (fboundp 'my/with-vertico)
                        (let (result)
                          (my/with-vertico (lambda () (interactive) (setq result (my/new-project--read-template))))
                          result)
                      (my/new-project--read-template)))
          (name (let (name)
                  (while (not (and name (my/new-project-valid-name-p name)))
                    (setq name (string-trim (read-string (if name "Name (letters, digits, - and _): "
                                                           (format "%s, called: " (plist-get template :title)))))))
                  name))
          (parent (read-directory-name (format "Make %s in: " name) my/new-project-directory nil nil)))
     (list template name parent)))
  (let* ((id (if (stringp template) template (plist-get template :id)))
         (template (if (stringp template) (my/template-read template) template))
         (root (my/new-project-create id name parent)))
    (setq my/new-project-directory (file-name-as-directory (expand-file-name parent)))
    (when (fboundp 'my/settings-set)
      (ignore-errors (my/settings-set 'new-project-directory my/new-project-directory)))
    (if (fboundp 'my/project-switch) (my/project-switch root) (dired root))
    (when-let ((open (my/template-get template :open)))
      (let ((file (expand-file-name open root)))
        (when (file-exists-p file) (find-file file))))
    (when (fboundp 'my/run-start) (my/new-project--after template root))
    (message "Made %s (%s): its run configurations are in .emacs-run.eld"
             name (plist-get template :title))
    root))

(with-eval-after-load 'evil
  (evil-define-key 'normal 'global (kbd "<leader>pn") #'my/new-project))

(with-eval-after-load 'which-key
  (which-key-add-key-based-replacements "SPC p n" "new project…"))

(provide 'my-new-project)

;;; my-new-project.el ends here
