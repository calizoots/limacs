;;; editor/my-editing.el  -*- lexical-binding: t; -*-

;; indentation per language, and what happens when you save

;; Indentation
;; ---------------------------------------------------------------------
;; One width and one style (spaces or tabs) for everything, and any
;; language can have its own width.  Every mode's own variable
;; (rust-ts-mode-indent-offset, js-indent-level, web-mode-…-offset,
;; c-basic-offset…) is set from here, in open buffers too, so a change
;; shows at once; > and < shift by the same amount.
;;
;; "Follow each file" (off by default) looks at how a file is already
;; indented and uses that in its buffer, like VS Code's detection.
;;
;; Saving
;; ---------------------------------------------------------------------
;; Optionally trim trailing spaces and format with the language server.
;;
;; All of it is set from Settings (SPC t s): Indentation and Editor.

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(defvar my/indent-width 4 "Spaces per indent level.")
(defvar my/indent-tabs nil "Non-nil to indent with tabs.")
(defvar my/indent-overrides nil "Languages with their own width: ((LANG . WIDTH) ...).")
(defvar my/indent-detect nil "Non-nil to follow the indentation a file already has.")

(defvar my/indent-languages
  '((rust :title "Rust"
          :modes (rust-mode rust-ts-mode)
          :vars (rust-indent-offset rust-ts-mode-indent-offset)
          :preview ((rust-ts-mode . rust) (rust-mode))
          :sample "fn main() {\n\tlet words = vec![\"one\", \"two\"];\n\tfor word in &words {\n\t\tif word.len() > 2 {\n\t\t\tprintln!(\"{word}\");\n\t\t}\n\t}\n}")
    (js :title "JavaScript / TypeScript"
        :modes (js-mode js-ts-mode typescript-mode typescript-ts-mode tsx-ts-mode)
        :vars (js-indent-level typescript-indent-level typescript-ts-mode-indent-offset ts-indent-level)
        :preview ((typescript-ts-mode . typescript) (js-ts-mode . javascript) (js-mode))
        :sample "function greet(names: string[]) {\n\tfor (const name of names) {\n\t\tif (name) {\n\t\t\tconsole.log(`hi ${name}`);\n\t\t}\n\t}\n}")
    (html :title "HTML"
          :modes (web-mode mhtml-mode html-mode sgml-mode)
          :vars (web-mode-markup-indent-offset web-mode-code-indent-offset web-mode-css-indent-offset
                                               sgml-basic-offset)
          :preview ((web-mode) (mhtml-mode))
          :sample "<ul class=\"menu\">\n\t<li>\n\t\t<a href=\"/\">Home</a>\n\t</li>\n</ul>")
    (css :title "CSS"
         :modes (css-mode css-ts-mode scss-mode less-css-mode)
         :vars (css-indent-offset)
         :preview ((css-ts-mode . css) (css-mode))
         :sample ".menu {\n\tdisplay: flex;\n\tgap: 8px;\n\t& a {\n\t\tcolor: teal;\n\t}\n}")
    (json :title "JSON"
          :modes (json-ts-mode js-json-mode json-mode)
          :vars (json-ts-mode-indent-offset json-indent-level)
          ;; js-json-mode reads js's variable: only ever set in its buffers
          :local-vars (js-indent-level)
          :preview ((json-ts-mode . json) (js-json-mode))
          :sample "{\n\t\"name\": \"limacs\",\n\t\"tags\": [\n\t\t\"emacs\",\n\t\t\"rust\"\n\t]\n}")
    (c :title "C / C++ / Java"
       :modes (c-mode c++-mode java-mode objc-mode c-ts-mode c++-ts-mode java-ts-mode)
       :vars (c-basic-offset c-ts-mode-indent-offset java-ts-mode-indent-offset)
       :preview ((c-ts-mode . c) (c-mode))
       :sample "int main(void) {\n\tfor (int i = 0; i < 3; i++) {\n\t\tif (i) {\n\t\t\tputs(\"hi\");\n\t\t}\n\t}\n}")
    (python :title "Python"
            :modes (python-mode python-ts-mode)
            :vars (python-indent-offset)
            :preview ((python-ts-mode . python) (python-mode))
            :sample "def greet(names):\n\tfor name in names:\n\t\tif name:\n\t\t\tprint(f\"hi {name}\")")
    (zig :title "Zig"
         :modes (zig-mode)
         :vars (zig-indent-offset)
         :preview ((zig-mode))
         :sample "pub fn main() void {\n\tvar i: u8 = 0;\n\twhile (i < 3) : (i += 1) {\n\t\tstd.debug.print(\"hi\", .{});\n\t}\n}"))
  "Languages with their own indent settings: (ID :title :modes :vars
:local-vars :preview :sample).  :preview lists (MODE . GRAMMAR) to draw
the sample with, the first that works; the sample is indented with one
tab per level.")

(defun my/indent-language (id) (cdr (assq id my/indent-languages)))

(defun my/indent-width-for (id)
  "The width language ID indents by."
  (or (alist-get id my/indent-overrides) my/indent-width))

(defun my/indent--language-of-buffer ()
  (car (seq-find (lambda (lang) (apply #'derived-mode-p (plist-get (cdr lang) :modes)))
                 my/indent-languages)))

;;; applying it
;; ---------------------------------------------------------------------

(defvar-local my/indent--detected nil
  "What this buffer's file was found to use: (TABS . WIDTH), or nil.")

(defun my/indent--setup-buffer ()
  "This buffer's indentation, from the settings (or the file, when following it)."
  (let* ((lang (my/indent--language-of-buffer))
         (detected (and my/indent-detect buffer-file-name
                        (or my/indent--detected
                            (setq my/indent--detected (my/indent-guess)))))
         (width (or (cdr detected) (if lang (my/indent-width-for lang) my/indent-width)))
         (tabs (if detected (car detected) my/indent-tabs)))
    (when lang
      (let ((props (my/indent-language lang)))
        (dolist (var (append (plist-get props :vars) (plist-get props :local-vars)))
          (set (make-local-variable var) width))))
    (when (or lang detected (derived-mode-p 'prog-mode 'text-mode))
      (setq-local tab-width width
                  standard-indent width
                  indent-tabs-mode tabs)
      (when (boundp 'evil-shift-width) (setq-local evil-shift-width width)))))

(defun my/indent-apply ()
  "Make the indentation settings live: defaults, and every open buffer."
  (dolist (lang my/indent-languages)
    (dolist (var (plist-get (cdr lang) :vars))
      (set-default var (my/indent-width-for (car lang)))))
  (setq-default tab-width my/indent-width
                standard-indent my/indent-width
                indent-tabs-mode my/indent-tabs
                evil-shift-width my/indent-width)
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (or buffer-file-name (derived-mode-p 'prog-mode))
        (my/indent--setup-buffer)))))

(add-hook 'after-change-major-mode-hook #'my/indent--setup-buffer)

(defun my/indent-describe ()
  "How this buffer indents, in words."
  (format "%s %d%s" (if indent-tabs-mode "tabs," "spaces,") tab-width
          (if my/indent--detected " (from the file)" "")))

;;; following the file
;; ---------------------------------------------------------------------

(defun my/indent-guess ()
  "How the text in this buffer is indented: (TABS . WIDTH), or nil if
there's too little to tell."
  (save-excursion
    (save-restriction
      (widen)
      (goto-char (point-min))
      (let ((tabs 0) (spaces 0) (steps (make-hash-table)) (previous 0) (lines 0))
        (while (and (not (eobp)) (< lines 3000))
          (setq lines (1+ lines))
          (cond ((looking-at "\t") (setq tabs (1+ tabs)))
                ((looking-at "\\( +\\)[^ \t\n*]")
                 (let* ((n (length (match-string 1)))
                        (step (- n previous)))
                   (setq spaces (1+ spaces))
                   (when (and (> step 1) (<= step 8))
                     (puthash step (1+ (gethash step steps 0)) steps))
                   (setq previous n)))
                ((looking-at "[^ \t\n]") (setq previous 0)))
          (forward-line 1))
        (cond ((and (> tabs 5) (> tabs (* 2 spaces)))
               (cons t (my/indent-width-for (or (my/indent--language-of-buffer) 'none))))
              ((> spaces 5)
               (let (best (count 0))
                 (maphash (lambda (step n) (when (> n count) (setq best step count n))) steps)
                 (and best (>= count 3) (cons nil best)))))))))

;;; previews
;; ---------------------------------------------------------------------

(defun my/indent--fontify (text mode)
  "TEXT coloured the way MODE colours it (no language server, no hooks)."
  (with-temp-buffer
    (insert text)
    (cl-letf (((symbol-function 'lsp) #'ignore)
              ((symbol-function 'lsp-deferred) #'ignore))
      (ignore-errors (delay-mode-hooks (funcall mode))))
    (ignore-errors (font-lock-ensure))
    ;; some modes colour with font-lock-face, which a plain buffer ignores
    (let ((pos (point-min)))
      (while (< pos (point-max))
        (let ((next (next-single-property-change pos 'font-lock-face nil (point-max)))
              (face (get-text-property pos 'font-lock-face)))
          (when face (put-text-property pos next 'face face))
          (setq pos next))))
    (buffer-string)))

(defun my/indent--preview-mode (id)
  "The mode to draw language ID's sample in."
  (car (seq-find (lambda (entry)
                   (and (fboundp (car entry))
                        (or (null (cdr entry))
                            (and (fboundp 'treesit-language-available-p)
                                 (treesit-language-available-p (cdr entry))))))
                 (plist-get (my/indent-language id) :preview))))

(defun my/indent-preview (id)
  "Language ID's sample, coloured and indented as the settings say, its
indentation drawn as faint dots (spaces) or arrows (tabs)."
  (let* ((width (my/indent-width-for id))
         (tabs my/indent-tabs)
         (mode (my/indent--preview-mode id))
         (sample (plist-get (my/indent-language id) :sample))
         (coloured (if mode (my/indent--fontify sample mode) sample))
         (space (propertize "·" 'face 'my/settings-faint))
         (tab (concat (propertize "→" 'face 'my/settings-faint) (make-string (max 0 (1- width)) ?\s))))
    (mapconcat
     (lambda (line)
       (let ((levels (progn (string-match "\\`\t*" line) (match-end 0))))
         (concat (apply #'concat (make-list levels (if tabs tab (apply #'concat (make-list width space)))))
                 (substring line levels))))
     (split-string coloured "\n")
     "\n")))

;;; saving
;; ---------------------------------------------------------------------

(defvar my/save-trim-whitespace nil "Non-nil to remove spaces at the ends of lines on save.")
(defvar my/save-format nil "Non-nil to format with the language server on save.")

(declare-function lsp-format-buffer "lsp-mode")
(declare-function lsp-feature? "lsp-mode")

(defun my/save--tidy ()
  "Before saving: trim and format, as the settings say."
  (when (derived-mode-p 'prog-mode 'text-mode 'conf-mode)
    (when (and my/save-format (bound-and-true-p lsp-mode)
               (ignore-errors (lsp-feature? "textDocument/formatting")))
      (ignore-errors (lsp-format-buffer)))
    (when my/save-trim-whitespace
      (delete-trailing-whitespace))))

(add-hook 'before-save-hook #'my/save--tidy)

(my/indent-apply)

(provide 'my-editing)

;;; my-editing.el ends here
