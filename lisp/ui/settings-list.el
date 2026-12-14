;;; ui/settings-list.el  -*- lexical-binding: t; -*-

;; every setting on the Settings page (SPC t s)

;; One `my/defsetting' per setting, in page order, grouped by section.
;; Sections with a preview or a playground say so with `my/defsection'.
;; Settings for packages that load later carry :after, so a package's
;; own setup can't undo what was chosen here.  Everything guards with
;; fboundp / boundp: the page also loads in tests, without the rest.

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'settings-page)
(require 'settings-emacs)

(declare-function my/load-theme "themes")
(declare-function my/indent-apply "my-editing")
(declare-function my/indent-preview "my-editing")
(declare-function my/indent-width-for "my-editing")
(declare-function my/indent--preview-mode "my-editing")
(declare-function my/pairs-set-open-blocks "my-smartparens")
(declare-function my/pairs-set-highlight "my-smartparens")
(declare-function my/pairs-highlight "my-smartparens")
(declare-function my/pairs-set-not-before-word "my-smartparens")
(declare-function my/pairs-set-visual-wrap "my-smartparens")
(declare-function my/drive-device-choices "my-drives")
(declare-function my/drive-named "my-drives")
(declare-function my/drive-set "my-drives")
(declare-function my/drive-status "my-drives")
(declare-function my/drive-ensure "my-drives")
(declare-function my/drive-mounted-p "my-drives")
(declare-function my/activity-toggle-icon "activity-bar")
(declare-function my/drive-partitions "my-drives")
(declare-function my/drive-partition-label "my-drives")
(declare-function my/tab-apply-theme "tabs")
(declare-function neo-global--window-exists-p "neotree")
(declare-function neotree-refresh "neotree")
(declare-function lsp-inlay-hints-mode "lsp-inlay-hints")
(declare-function lsp-lens-mode "lsp-lens")
(declare-function evil-insert-state "evil-states")
(declare-function evil-define-key "evil-core")

(defvar my/tab-height)
(defvar my/tab-max-chars)
(defvar my/activity-hidden)
(defvar my/indent-languages)
(defvar my/indent-tabs)
(defvar my/indent-width)
(defvar my/indent-detect)
(defvar my/indent-overrides)
(defvar lsp-signature-auto-activate)
(defvar lsp-signature-function)
(defvar my/code-prefetch-delay)
(defvar lsp-ui-doc-delay)
(defvar neo-show-hidden-files)
(defvar my/tree-always-shown)
(defvar my/session-autosave-seconds)
(defvar my/containers-engine)

(defun my/settings--in-lsp-buffers (fn)
  "Call FN in every buffer with a language server."
  (dolist (b (buffer-list))
    (with-current-buffer b
      (when (bound-and-true-p lsp-mode) (ignore-errors (funcall fn))))))

(defun my/settings--mono-fonts ()
  "Installed fixed-width font families, the usual coding ones first."
  (let ((families (delete-dups (seq-filter (lambda (f) (string-match-p "Mono\\|Code\\|Consol\\|Courier\\|Hack\\|Iosevka\\|Menlo" f))
                                           (font-family-list)))))
    (sort families #'string<)))

;;; appearance
;; ---------------------------------------------------------------------

(my/defsetting 'theme
  :section "Appearance" :title "Theme" :type 'choice
  :doc "The colours of everything."
  :choices (lambda () (if (fboundp 'my/themes-all) (my/themes-all) (bound-and-true-p my/themes)))
  :get (lambda () (car custom-enabled-themes))
  :set (lambda (theme) (when theme (my/load-theme theme))))

(my/defsetting 'font
  :section "Appearance" :title "Font" :type 'choice
  :doc "The font for code and everything else."
  :choices #'my/settings--mono-fonts
  :get (lambda () (face-attribute 'default :family))
  :set (lambda (family) (set-face-attribute 'default nil :family family)))

(my/defsetting 'font-size
  :section "Appearance" :title "Font size" :type 'number :min 70 :max 240 :step 10
  :doc "Text size (in tenths of a point: 110 is 11pt)."
  :get (lambda () (face-attribute 'default :height))
  :set (lambda (height) (set-face-attribute 'default nil :height height)))

(my/defsetting 'line-spacing
  :section "Appearance" :title "Line spacing" :type 'number :min 0.0 :max 0.6 :step 0.05
  :doc "Extra space between lines, as a share of a line."
  :get (lambda () (or (default-value 'line-spacing) 0.0))
  :set (lambda (v) (setq-default line-spacing (if (zerop v) nil v))))

(my/defsetting 'line-numbers
  :section "Appearance" :title "Line numbers" :type 'toggle
  :doc "Numbers down the side of code."
  :get (lambda () (bound-and-true-p global-display-line-numbers-mode))
  :set (lambda (on) (global-display-line-numbers-mode (if on 1 -1))))

(my/defsetting 'relative-line-numbers
  :section "Appearance" :title "Relative line numbers" :type 'toggle
  :doc "Count lines from the cursor (handy for 5j, 3dd…)."
  :get (lambda () (eq (default-value 'display-line-numbers-type) 'relative))
  :set (lambda (on)
         (setq-default display-line-numbers-type (if on 'relative t))
         (dolist (b (buffer-list))
           (with-current-buffer b
             (when (bound-and-true-p display-line-numbers-mode)
               (setq display-line-numbers (if on 'relative t)))))))

(my/defsetting 'current-line
  :section "Appearance" :title "Highlight the current line" :type 'toggle :default nil
  :doc "A soft band behind the line the cursor is on."
  :get (lambda () (bound-and-true-p global-hl-line-mode))
  :set (lambda (on) (global-hl-line-mode (if on 1 -1))))

(my/defsetting 'cursor-blink
  :section "Appearance" :title "Cursor blinks" :type 'toggle
  :doc "Off keeps the cursor solid."
  :get (lambda () (bound-and-true-p blink-cursor-mode))
  :set (lambda (on) (blink-cursor-mode (if on 1 -1))))

(my/defsetting 'tab-height
  :section "Appearance" :title "Tab height" :type 'number :min 24 :max 48 :step 2
  :doc "How tall the tabs along the top are, in pixels."
  :var 'my/tab-height
  :set (lambda (n)
         (setq my/tab-height n)
         (when (fboundp 'my/tab-apply-theme) (my/tab-apply-theme))
         (force-mode-line-update t)))

(my/defsetting 'tab-max-chars
  :section "Appearance" :title "Longest tab name" :type 'number :min 12 :max 60 :step 2
  :doc "Longer file names are cut short with …"
  :var 'my/tab-max-chars
  :set (lambda (n)
         (setq my/tab-max-chars n)
         (when (fboundp 'my/tab-apply-theme) (my/tab-apply-theme))
         (force-mode-line-update t)))

(my/defsetting 'activity-bar
  :section "Appearance" :title "Activity bar" :type 'toggle :default t
  :doc "The column of icons on the left."
  :get (lambda () (bound-and-true-p my/activity-bar-mode))
  :set (lambda (on) (when (fboundp 'my/activity-bar-mode) (my/activity-bar-mode (if on 1 -1)))))

(my/defsetting 'max-windows
  :section "Appearance" :title "Windows side by side" :type 'number :min 0 :max 8 :step 1
  :doc "The tree, the code windows and the right column (one, however many panels it holds).  Opening the column past this offers to close a code window; the tree is never closed.  0: no limit."
  :var 'my/panel-max-windows)

(my/defsetting 'column-max
  :section "Appearance" :title "Panels stacked on the right" :type 'number :min 1 :max 3 :step 1
  :doc "How many panels (Claude, AirPods, Containers) the right column holds, one above the other, when you drag them there.  Opening one from the bar takes the place of the one used least recently."
  :var 'my/column-max)

(my/defsetting 'drop-label
  :section "Appearance" :title "Say where a dragged panel lands" :type 'toggle
  :doc "An icon and a word in the middle of the drop preview; off: just the coloured box."
  :var 'my/panel-drop-label)

(my/defsetting 'menu-titles
  :section "Appearance" :title "Menu names" :type 'toggle
  :doc "Right-click menus start with their name (\"tabs\", \"explorer\") above a divider."
  :var 'my/menu-titles)

(my/defsetting 'menu-keys
  :section "Appearance" :title "Keys in menus" :type 'toggle :default nil
  :doc "Show each menu item's key on the right.  Makes menus wider, with a gap before the edge."
  :var 'my/menu-keys)

(my/defsetting 'divider-grab
  :section "Appearance" :title "Window borders: grab area" :type 'number :min 1 :max 12 :step 1
  :doc "Pixels around each border that catch the mouse for resizing; the line itself stays 1px."
  :var 'my/divider-grab
  :set (lambda (n) (setq my/divider-grab n) (when (fboundp 'my/divider-apply) (my/divider-apply))))

(my/defsetting 'terminal-replaces-claude
  :section "Appearance" :title "Terminal takes Claude's place" :type 'toggle
  :doc "Opening the terminal closes Claude Code on the right.  Open Claude again and both stay, until you close one."
  :var 'my/terminal-replaces-claude)

;; one switch per activity bar icon
(when (boundp 'my/activity-items)
  (dolist (item (seq-filter #'consp my/activity-items))
    (let ((id (car item)) (label (nth 1 item)))
      (unless (eq id 'menu)
        (my/defsetting (intern (format "activity-icon-%s" id))
          :section "Appearance" :title (format "Bar icon: %s" label) :type 'toggle
          :doc (format "Show %s on the activity bar." label)
          :get (lambda () (not (memq id (bound-and-true-p my/activity-hidden))))
          :set (lambda (on)
                 (unless (eq on (not (memq id my/activity-hidden)))
                   (my/activity-toggle-icon id))))))))

;;; editor
;; ---------------------------------------------------------------------

(my/defsetting 'wrap-lines
  :section "Editor" :title "Wrap long lines" :type 'toggle
  :doc "Long lines wrap onto the next line instead of running off the edge."
  :get (lambda () (not (default-value 'truncate-lines)))
  :set (lambda (on) (setq-default truncate-lines (not on))))

(my/defsetting 'scroll-margin
  :section "Editor" :title "Lines kept above and below the cursor" :type 'number :min 0 :max 15 :step 1
  :doc "Scrolling starts this many lines before the cursor reaches the edge."
  :get (lambda () (default-value 'scroll-margin))
  :set (lambda (n) (setq-default scroll-margin n)))

(my/defsetting 'smooth-scroll
  :section "Editor" :title "Smooth scrolling" :type 'toggle
  :doc "Trackpads and wheels scroll by pixels, not whole lines."
  :get (lambda () (bound-and-true-p pixel-scroll-precision-mode))
  :set (lambda (on) (pixel-scroll-precision-mode (if on 1 -1))))

(my/defsetting 'auto-revert
  :section "Editor" :title "Reload files changed on disk" :type 'toggle
  :doc "When git or a formatter changes an open file, the buffer follows (unless you've edited it)."
  :get (lambda () (bound-and-true-p global-auto-revert-mode))
  :set (lambda (on) (global-auto-revert-mode (if on 1 -1))))

(my/defsetting 'trim-on-save
  :section "Editor" :title "Trim trailing spaces on save" :type 'toggle
  :doc "Spaces at the ends of lines go when you save (the whole file)."
  :var 'my/save-trim-whitespace :default nil)

(my/defsetting 'final-newline
  :section "Editor" :title "End files with a newline" :type 'choice
  :doc "What happens to a file that doesn't end with a line break when you save it."
  :choices '(("Add one" . t) ("Ask" . ask) ("Leave it" . nil))
  :default t
  ;; code modes copy mode-require-final-newline into their buffers
  :get (lambda () (default-value 'mode-require-final-newline))
  :set (lambda (v)
         (setq mode-require-final-newline v)
         (dolist (b (buffer-list))
           (with-current-buffer b
             (when (local-variable-p 'require-final-newline)
               (setq require-final-newline v))))))

(my/defsetting 'format-on-save
  :section "Editor" :title "Format on save" :type 'toggle
  :doc "Ask the language server (rustfmt, prettier…) to tidy the file as you save it."
  :var 'my/save-format :default nil)

;;; indentation
;; ---------------------------------------------------------------------

(defvar my/indent-preview-language 'rust "The language the Indentation preview shows.")

(defun my/settings--indent-preview ()
  (when (fboundp 'my/indent-preview)
    (let* ((lang my/indent-preview-language)
           (title (plist-get (cdr (assq lang my/indent-languages)) :title))
           (width (my/indent-width-for lang))
           (key (list lang width my/indent-tabs (car custom-enabled-themes))))
      (or (gethash key my/settings--preview-cache)
          (puthash key
                   (concat (propertize (format "%s  ·  %s %d%s" title
                                               (if my/indent-tabs "tabs, shown" "spaces:")
                                               width
                                               (if my/indent-tabs " wide" ""))
                                       'face 'my/settings-doc)
                           "\n\n"
                           (my/indent-preview lang))
                   my/settings--preview-cache)))))

(my/defsection "Indentation"
  :doc "How far a level of code goes in, and with what. The preview follows every change."
  :preview #'my/settings--indent-preview
  :try (lambda () (my/settings-playground 'indent)))

(my/defsetting 'indent-preview-language
  :section "Indentation" :title "Preview in" :type 'choice
  :doc "Which language the preview above (and Try it) shows."
  :choices (lambda () (mapcar (lambda (l) (cons (plist-get (cdr l) :title) (car l)))
                              (bound-and-true-p my/indent-languages)))
  :var 'my/indent-preview-language :default 'rust)

;; kept as tab-width: that's the name saved settings know it by
(my/defsetting 'tab-width
  :section "Indentation" :title "Indent width" :type 'number :min 2 :max 8 :step 1
  :doc "Columns per level, everywhere a language doesn't have its own (also what > and < shift by)."
  :var 'my/indent-width :default 4
  :set (lambda (n) (setq my/indent-width n) (when (fboundp 'my/indent-apply) (my/indent-apply))))

(my/defsetting 'indent-tabs
  :section "Indentation" :title "Indent with" :type 'choice
  :doc "Spaces, or tab characters (shown as wide as the indent width)."
  :choices '(("Spaces" . nil) ("Tabs" . t))
  :var 'my/indent-tabs :default nil
  :set (lambda (on) (setq my/indent-tabs on) (when (fboundp 'my/indent-apply) (my/indent-apply))))

(my/defsetting 'indent-detect
  :section "Indentation" :title "Follow each file" :type 'toggle
  :doc "Use the indentation a file already has (2 spaces, tabs…) when it differs, like VS Code."
  :var 'my/indent-detect :default nil
  :set (lambda (on)
         (setq my/indent-detect on)
         (dolist (b (buffer-list)) (with-current-buffer b (kill-local-variable 'my/indent--detected)))
         (when (fboundp 'my/indent-apply) (my/indent-apply))))

(my/defsetting 'electric-indent
  :section "Indentation" :title "Indent as you type" :type 'toggle
  :doc "New lines start at the right depth, and closing a block lines it up."
  :get (lambda () (bound-and-true-p electric-indent-mode))
  :set (lambda (on) (electric-indent-mode (if on 1 -1))))

;; a width per language
(when (boundp 'my/indent-languages)
  (dolist (lang my/indent-languages)
    (let ((id (car lang)) (title (plist-get (cdr lang) :title)))
      (my/defsetting (intern (format "indent-%s" id))
        :section "Indentation" :title (format "%s width" title) :type 'choice
        :doc (format "%s's own indent width (Default follows the one above)." title)
        :choices '(("Default" . nil) ("2" . 2) ("4" . 4) ("8" . 8))
        :default nil
        :get (lambda () (alist-get id my/indent-overrides))
        :set (lambda (width)
               (setq my/indent-overrides (if width
                                             (cons (cons id width) (assq-delete-all id my/indent-overrides))
                                           (assq-delete-all id (copy-alist my/indent-overrides))))
               ;; show what just changed
               (setq my/indent-preview-language id)
               (my/indent-apply))))))

;;; pairs
;; ---------------------------------------------------------------------

(defun my/settings--pairs-preview ()
  "What typing does, with the Pairs settings as they are."
  (let* ((on (bound-and-true-p smartparens-global-mode))
         (c (my/settings-caret))
         (rows
          `((("type (") ,(if (and on (bound-and-true-p sp-autoinsert-pair)) (concat "(" c ")") (concat "(" c)))
            (("type ) in (foo" ,c ")") ,(if (and on (bound-and-true-p sp-autoskip-closing-pair))
                                             (concat "(foo)" c) (concat "(foo)" c ")")))
            (("type ( at " ,c "foo") ,(if (and on (bound-and-true-p my/pairs-not-before-word))
                                           (concat "(" c "foo") (concat "(" c ")foo")))
            (("backspace in (" ,c ")") ,(if (and on (bound-and-true-p sp-autodelete-pair)) c (concat c ")")))
            (("backspace after (foo)" ,c) ,(if (and on (bound-and-true-p smartparens-global-strict-mode))
                                                (concat "(foo" c ")" (propertize "    stays balanced" 'face 'my/settings-doc))
                                              (concat "(foo" c)))
            (("select foo, type \"") ,(if (and on (bound-and-true-p sp-autowrap-region))
                                           "\"foo\"" (concat "\"" c)))
            (("RET in {" ,c "}") ,(if (and on (bound-and-true-p my/pairs-open-blocks))
                                      (concat "{\n" (make-string (if (boundp 'my/indent-width) my/indent-width 4) ?\s)
                                              c "\n}")
                                    (concat "{\n" c "}")))
            (("cursor on (") ,(if (and (fboundp 'my/pairs-highlight) (my/pairs-highlight))
                                  (concat (propertize "(" 'face 'show-paren-match) "a + b"
                                          (propertize ")" 'face 'show-paren-match))
                                (concat "(a + b)" (propertize "    nothing marked" 'face 'my/settings-doc)))))))
    (mapconcat (lambda (row)
                 (let ((lines (split-string (nth 1 row) "\n")))
                   (concat (let ((label (apply #'concat (car row))))
                             ;; under the caret's own face, not over it
                             (add-face-text-property 0 (length label) 'my/settings-doc t label)
                             label)
                           (my/settings-column 26) (car lines)
                           (mapconcat (lambda (l) (concat "\n" (my/settings-column 26) l)) (cdr lines) ""))))
               rows "\n")))

(my/defsection "Pairs"
  :doc "Brackets and quotes (smartparens). The preview shows what each key does right now."
  :preview #'my/settings--pairs-preview
  :try (lambda () (my/settings-playground 'pairs)))

(my/defsetting 'pairs
  :section "Pairs" :title "Close brackets and quotes" :type 'toggle
  :doc "Typing ( [ { \" adds the closing half."
  :after 'smartparens :default t
  :get (lambda () (bound-and-true-p smartparens-global-mode))
  :set (lambda (on) (when (fboundp 'smartparens-global-mode) (smartparens-global-mode (if on 1 -1)))))

(my/defsetting 'pairs-skip
  :section "Pairs" :title "Typing a closer steps over it" :type 'choice
  :doc "When the next character is the ) you type: Always, at the end of a pair, only one just added, or never."
  :choices '(("Always" . always) ("Pair end" . always-end) ("Just added" . t) ("Never" . nil))
  :after 'smartparens :default 'always-end
  :var 'sp-autoskip-closing-pair)

(my/defsetting 'pairs-delete
  :section "Pairs" :title "Delete both halves together" :type 'toggle
  :doc "Backspace in an empty () removes the pair."
  :after 'smartparens :default t
  :var 'sp-autodelete-pair)

(my/defsetting 'pairs-wrap
  :section "Pairs" :title "Wrap the selection" :type 'toggle
  :doc "With text selected (insert mode), typing ( or \" puts it around the text."
  :after 'smartparens :default t
  :var 'sp-autowrap-region)

(my/defsetting 'pairs-blocks
  :section "Pairs" :title "Open blocks onto their own lines" :type 'toggle
  :doc "RET between {} [] () puts the closer two lines down and the cursor indented between."
  :after 'smartparens :default t
  :var 'my/pairs-open-blocks
  :set (lambda (on) (my/pairs-set-open-blocks on)))

(my/defsetting 'pairs-before-word
  :section "Pairs" :title "Not right before a word" :type 'toggle
  :doc "With the cursor on foo, ( gives (foo, ready to wrap it, not ()foo."
  :after 'smartparens :default t
  :var 'my/pairs-not-before-word
  :set (lambda (on) (my/pairs-set-not-before-word on)))

(my/defsetting 'pairs-jsx
  :section "Pairs" :title "Close JSX tags" :type 'toggle
  :doc "Typing <div> in .jsx / .tsx adds </div> after the cursor, as HTML does."
  :default t
  :var 'my/pairs-close-jsx-tags)

(my/defsetting 'pairs-visual-wrap
  :section "Pairs" :title "Wrap the selection in visual mode" :type 'toggle
  :doc "Select with v or V, then ( [ { \" ' ` puts the pair around it (takes those keys from vim in visual mode)."
  :after 'smartparens :default nil
  :var 'my/pairs-visual-wrap
  :set (lambda (on) (my/pairs-set-visual-wrap on)))

(my/defsetting 'pairs-strict
  :section "Pairs" :title "Strict mode" :type 'toggle
  :doc "Deleting never leaves a bracket without its partner (deletes skip over them instead)."
  :after 'smartparens :default nil
  :get (lambda () (bound-and-true-p smartparens-global-strict-mode))
  :set (lambda (on) (when (fboundp 'smartparens-global-strict-mode)
                      (smartparens-global-strict-mode (if on 1 -1)))))

(my/defsetting 'pairs-highlight
  :section "Pairs" :title "Highlight the matching bracket" :type 'choice
  :doc "Emacs marks the partner of the bracket at the cursor; smartparens also marks quotes and tags."
  :choices '(("Off" . nil) ("Emacs" . emacs) ("smartparens" . smartparens))
  :after 'smartparens :default 'emacs
  :get (lambda () (and (fboundp 'my/pairs-highlight) (my/pairs-highlight)))
  :set (lambda (how) (when (fboundp 'my/pairs-set-highlight) (my/pairs-set-highlight how))))

(my/defsetting 'pairs-tint
  :section "Pairs" :title "Tint the pair you're typing in" :type 'toggle
  :doc "A faint background on a pair just added, until you leave it."
  :after 'smartparens :default t
  :var 'sp-highlight-pair-overlay)

(my/defsetting 'pairs-escape
  :section "Pairs" :title "Escape quotes inside strings" :type 'toggle
  :doc "Typing \" inside a string gives \\\" instead of ending it."
  :after 'smartparens :default t
  :var 'sp-escape-quotes-after-insert)

;;; try it
;; ---------------------------------------------------------------------

(defvar my/settings-playground-mode-map (make-sparse-keymap))

(define-minor-mode my/settings-playground-mode
  "A scratch buffer to try settings in."
  :keymap my/settings-playground-mode-map
  (when (fboundp 'evil-normalize-keymaps) (evil-normalize-keymaps)))

(defun my/settings-playground-close ()
  (interactive)
  (let ((buffer (current-buffer)))
    (when-let ((window (get-buffer-window buffer))) (delete-window window))
    (kill-buffer buffer)))

(defun my/settings-playground (what)
  "Open a scratch buffer under the page to try WHAT (`indent' or `pairs')."
  (let* ((lang (if (eq what 'indent) my/indent-preview-language 'rust))
         (mode (or (my/indent--preview-mode lang) 'prog-mode))
         (width (my/indent-width-for lang))
         (sample (plist-get (cdr (assq lang my/indent-languages)) :sample))
         (indent (if my/indent-tabs "\t" (make-string width ?\s)))
         (buffer (get-buffer-create "*Try settings*")))
    (with-current-buffer buffer
      (let ((inhibit-read-only t)) (erase-buffer))
      ;; the real mode, hooks and all (pairs, completion, evil), but no language server
      (cl-letf (((symbol-function 'lsp) #'ignore)
                ((symbol-function 'lsp-deferred) #'ignore))
        (funcall mode))
      (insert (replace-regexp-in-string "\t" indent sample) "\n\n")
      (my/settings-playground-mode 1)
      (setq-local header-line-format
                  (list " " (propertize "TRY IT" 'face '(:weight semibold :height 0.85 :inherit shadow))
                        "  " (if (eq what 'indent) "indent: >> << = and new lines" "type ( [ { \" and RET between braces")
                        (propertize "   nothing here is saved · q closes (normal mode)" 'face 'shadow)))
      (set-buffer-modified-p nil))
    (let ((window (display-buffer buffer '((display-buffer-at-bottom) (window-height . 0.4)))))
      (select-window window)
      (goto-char (point-max))
      (when (fboundp 'evil-insert-state) (evil-insert-state)))))

(with-eval-after-load 'evil
  (evil-define-key 'normal my/settings-playground-mode-map "q" #'my/settings-playground-close))

;;; code
;; ---------------------------------------------------------------------

(my/defsetting 'inlay-hints
  :section "Code" :title "Type hints in the code" :type 'toggle
  :doc "The language server writes types and parameter names faintly inline (rust-analyzer's : i32)."
  :after 'lsp-mode :default nil
  :var 'lsp-inlay-hint-enable
  :set (lambda (on)
         (setq-default lsp-inlay-hint-enable on)
         (my/settings--in-lsp-buffers (lambda () (lsp-inlay-hints-mode (if on 1 -1))))))

(my/defsetting 'code-lens
  :section "Code" :title "Run and reference links above code" :type 'toggle
  :doc "▶ Run | Debug over main and tests, and reference counts (code lenses)."
  :after 'lsp-mode :default t
  :var 'lsp-lens-enable
  :set (lambda (on)
         (setq-default lsp-lens-enable on)
         (my/settings--in-lsp-buffers (lambda () (lsp-lens-mode (if on 1 -1))))))

(my/defsetting 'symbol-highlight
  :section "Code" :title "Highlight the symbol under the cursor" :type 'toggle
  :doc "Every use of the name at the cursor is marked (files opened from now on)."
  :after 'lsp-mode :default t
  :var 'lsp-enable-symbol-highlighting)

(my/defsetting 'signature-help
  :section "Code" :title "Signature while typing arguments" :type 'toggle
  :doc "Typing ( after a function shows its parameters at the bottom."
  :after 'lsp-mode :default nil
  :get (lambda () (and (bound-and-true-p lsp-signature-auto-activate)
                       (not (eq (bound-and-true-p lsp-signature-function) 'ignore))))
  :set (lambda (on)
         (setq lsp-signature-auto-activate (and on '(:on-trigger-char :on-server-request))
               lsp-signature-function (if on 'lsp-lv-message 'ignore))))

(my/defsetting 'code-prefetch
  :section "Code" :title "Ask for code actions ahead" :type 'toggle
  :doc "Fetch fixes where the cursor or mouse rests, so right-click opens at once."
  :get (lambda () (numberp (bound-and-true-p my/code-prefetch-delay)))
  :set (lambda (on) (setq my/code-prefetch-delay (and on 0.2))))

(my/defsetting 'code-menu-actions
  :section "Code" :title "Actions in the right-click menu" :type 'number :min 3 :max 30 :step 1
  :doc "How many code actions show before the rest go under More."
  :var 'my/code-menu-max-actions)

(my/defsetting 'code-action-timeout
  :section "Code" :title "Wait for code actions (seconds)" :type 'number :min 1 :max 10 :step 1
  :doc "How long the menu waits for a slow language server before showing without them."
  :var 'my/code-action-timeout)

(my/defsetting 'hover-docs
  :section "Code" :title "Hover docs" :type 'toggle :default t
  :doc "Rest the mouse on a symbol to see its signature and docs."
  :get (lambda () (if (boundp 'lsp-ui-doc-show-with-mouse) lsp-ui-doc-show-with-mouse t))
  :set (lambda (on) (when (fboundp 'my/hover-set-mouse) (my/hover-set-mouse on))))

(my/defsetting 'hover-delay
  :section "Code" :title "Hover delay (seconds)" :type 'number :min 0.1 :max 2.0 :step 0.1 :default 0.3
  :doc "How long the mouse rests before the docs show."
  :get (lambda () (if (boundp 'lsp-ui-doc-delay) lsp-ui-doc-delay 0.3))
  :set (lambda (v) (setq lsp-ui-doc-delay v)))

(my/defsetting 'hover-grace
  :section "Code" :title "Time to reach the docs (seconds)" :type 'number :min 0.2 :max 2.0 :step 0.1
  :doc "After the mouse leaves the word, how long the popup waits for it to arrive."
  :var 'my/hover-grace)

;;; completion
;; ---------------------------------------------------------------------

(my/defsetting 'completion-delay
  :section "Completion" :title "Suggestions after (seconds)" :type 'number :min 0.0 :max 1.0 :step 0.05
  :doc "How long typing pauses before the suggestions pop up (0 is at once)."
  :after 'company :default 0.0
  :var 'company-idle-delay)

(my/defsetting 'completion-prefix
  :section "Completion" :title "Characters before suggesting" :type 'number :min 1 :max 5 :step 1
  :doc "How much of a word you type before suggestions start."
  :after 'company :default 1
  :var 'company-minimum-prefix-length)

(my/defsetting 'completion-limit
  :section "Completion" :title "Suggestions shown at once" :type 'number :min 4 :max 20 :step 1
  :doc "Rows in the suggestion list before it scrolls."
  :after 'company :default 10
  :var 'company-tooltip-limit)

(my/defsetting 'picker-width
  :section "Completion" :title "Picker width" :type 'number :min 60 :max 160 :step 10
  :doc "Columns of the floating picker (search, commands, files)."
  :after 'vertico-posframe :default 80
  :var 'vertico-posframe-width)

;;; file tree
;; ---------------------------------------------------------------------

(defun my/settings--tree-refresh ()
  (when (and (fboundp 'neo-global--window-exists-p) (neo-global--window-exists-p))
    (save-selected-window (ignore-errors (neotree-refresh)))))

(my/defsetting 'tree-width
  :section "File Tree" :title "Width" :type 'number :min 20 :max 70 :step 1
  :doc "Columns the file tree takes (next time it opens)."
  :after 'neotree :default 35
  :var 'neo-window-width)

(my/defsetting 'tree-hidden
  :section "File Tree" :title "Show hidden files" :type 'toggle
  :doc "Dotfiles in the tree (' in the tree switches this too)."
  :after 'neotree :default nil
  :var 'neo-show-hidden-files
  :set (lambda (on) (setq neo-show-hidden-files on) (my/settings--tree-refresh)))

(my/defsetting 'tree-always
  :section "File Tree" :title "Always shown" :type 'list
  :doc "Files that show even with hidden files hidden."
  :var 'my/tree-always-shown
  :set (lambda (names) (setq my/tree-always-shown names) (my/settings--tree-refresh)))

(my/defsetting 'tree-spring
  :section "File Tree" :title "Drag: open a folder after (seconds)" :type 'number :min 0.2 :max 2.0 :step 0.05
  :doc "Resting on a closed folder while dragging opens it."
  :var 'my/tree-spring-delay)

;;; search
;; ---------------------------------------------------------------------

(my/defsetting 'search-max-files
  :section "Search" :title "Most files listed" :type 'number :min 5000 :max 500000 :step 5000
  :doc "Search Everywhere stops listing files past this (huge folders stay quick)."
  :var 'my/search-max-files)

(my/defsetting 'search-cache
  :section "Search" :title "Remember the file list for (seconds)" :type 'number :min 0 :max 600 :step 10
  :doc "New files show after this long; 0 lists them fresh every time."
  :var 'my/search-file-cache-seconds)

;;; source control
;; ---------------------------------------------------------------------

(my/defsetting 'git-interval
  :section "Source Control" :title "Refresh every (seconds)" :type 'number :min 2 :max 60 :step 1
  :doc "How often an open Source Control panel checks for changes."
  :var 'my/git-interval)

(my/defsetting 'git-recent
  :section "Source Control" :title "Recent commits shown" :type 'number :min 0 :max 50 :step 1
  :doc "Commits listed at the bottom of the panel."
  :var 'my/git-recent-count)

(my/defsetting 'git-max-rows
  :section "Source Control" :title "Most changed files listed" :type 'number :min 50 :max 5000 :step 50
  :doc "A folder without a .gitignore can mean thousands; the rest are counted, not listed."
  :var 'my/git-max-rows)

;;; run
;; ---------------------------------------------------------------------

(my/defsetting 'run-notify
  :section "Run" :title "Tell me when a server crashes" :type 'toggle
  :doc "A desktop notification when something started from Run stops with an error."
  :var 'my/run-notify)

(my/defsetting 'run-panel-height
  :section "Run" :title "Run panel height" :type 'number :min 0.15 :max 0.6 :step 0.01
  :doc "Share of the window the Run panel takes."
  :var 'my/run-panel-height)

(my/defsetting 'services-interval
  :section "Run" :title "Services refresh (seconds)" :type 'number :min 1 :max 15 :step 1
  :doc "How often ports, memory and CPU are checked on the Services page."
  :var 'my/services-interval)

(my/defsetting 'task-stop-timeout
  :section "Run" :title "Force-stop after (seconds)" :type 'number :min 1 :max 30 :step 1
  :doc "Stopping asks nicely first; this long later, it insists."
  :var 'my/task-stop-timeout)

(my/defsetting 'problems-height
  :section "Run" :title "Problems panel height" :type 'number :min 0.15 :max 0.6 :step 0.01
  :doc "Share of the window the Problems panel takes."
  :var 'my/problems-height)

;;; projects
;; ---------------------------------------------------------------------

(my/defsetting 'new-project-directory
  :section "Projects" :title "New projects go in" :type 'directory
  :doc "Where New project (SPC p n, n on the Welcome page) makes them; it remembers the last one used."
  :var 'my/new-project-directory)

(my/defsetting 'project-templates
  :section "Projects" :title "Project templates" :type 'action
  :label "Open the folder"
  :doc "One folder per template; a new folder is a new template (README.md there says how)."
  :action (lambda () (dired-other-window (bound-and-true-p my/templates-directory))))

(my/defsetting 'new-tab-page
  :section "Projects" :title "New tabs show" :type 'choice
  :doc "What a new tab starts on."
  :choices '(("Welcome page" . welcome) ("*scratch*" . scratch))
  :default 'welcome
  :var 'my/splash-new-tab)

;;; sessions
;; ---------------------------------------------------------------------

(my/defsetting 'session-picker
  :section "Sessions" :title "Ask which session to open at startup" :type 'toggle
  :doc "Off: start straight on the Welcome page."
  :var 'my/session-startup-picker)

(my/defsetting 'session-autosave
  :section "Sessions" :title "Save the session every (seconds)" :type 'number :min 30 :max 1800 :step 30
  :doc "Tabs and files are kept as \"last\" this often, and on quit."
  :var 'my/session-autosave-seconds
  :set (lambda (n)
         (setq my/session-autosave-seconds n)
         (when (fboundp 'my/session-restart-autosave) (my/session-restart-autosave))))

(my/defsetting 'session-music
  :section "Sessions" :title "Music when a session loads" :type 'choice
  :doc "Sessions remember the queue, the track and where in it, volume, shuffle and repeat."
  :choices '(("Play on" . t) ("Paused" . paused) ("Leave it" . nil))
  :default t
  :var 'my/session-resume-music)

(my/defsetting 'session-servers
  :section "Sessions" :title "Start servers that were running" :type 'toggle
  :doc "Dev servers and apps (Run, :kind server) that were up when the session was saved start again."
  :default nil
  :var 'my/session-restart-servers)

(my/defsetting 'claude-follow
  :section "Code" :title "Follow Claude's edits" :type 'toggle
  :doc "Each file Claude edits opens in the code window, the change lit up for a moment (SPC a f)."
  :default nil
  :var 'my/claude-follow-mode
  :set (lambda (on)
         (when (and (fboundp 'my/claude-follow-mode)
                    (not (eq (and on t) (and (bound-and-true-p my/claude-follow-mode) t))))
           (my/claude-follow-mode (if on 1 -1)))))

(my/defsetting 'session-claude
  :section "Sessions" :title "Start Claude Code that was open" :type 'toggle
  :doc "It starts again in its project, carrying on the conversation it was in."
  :default t
  :var 'my/session-restart-claude)

;;; drives
;; ---------------------------------------------------------------------

(defun my/settings--drives-preview ()
  (when (boundp 'my/drives)
    (mapconcat
     (lambda (drive)
       (let* ((status (my/drive-status drive))
              (open (string-prefix-p "open" status)))
         (concat (propertize (if open "●" "○") 'face (if open 'my/settings-on 'my/settings-faint))
                 (my/settings-column 3) (my/settings--drive-title drive)
                 (my/settings-column 34)
                 (propertize (if (eq (plist-get drive :how) 'veracrypt) "VeraCrypt" "plain") 'face 'my/settings-doc)
                 (my/settings-column 46) status)))
     my/drives "\n")))

(my/defsection "Drives"
  :doc "Drives that come and go. Projects and music on them ask for them when needed."
  :preview #'my/settings--drives-preview)

(defun my/settings--drive-title (drive)
  "the USB drive (pub) -> USB drive (pub)."
  (let ((title (string-remove-prefix "the " (plist-get drive :title))))
    (concat (upcase (substring title 0 1)) (substring title 1))))

(when (boundp 'my/drives)
  (dolist (drive my/drives)
    (let* ((name (plist-get drive :name))
           (title (my/settings--drive-title drive))
           ;; :device and :mount may differ per OS: this one's
           (get (lambda (key) (lambda () (my/drive-get (my/drive-named name) key)))))
      (my/defsetting (intern (format "drive-%s-device" name))
        :section "Drives" :title (format "%s: partition" title) :type 'choice
        :doc (lambda () (format "Which partition it is (%s). Plugged-in USB drives first."
                                (my/drive-status (my/drive-named name))))
        :choices (lambda () (my/drive-device-choices (my/drive-get (my/drive-named name) :device)
                                                     (eq (plist-get (my/drive-named name) :how) 'veracrypt)))
        :default (my/drive-get drive :device)
        :get (funcall get :device)
        :set (lambda (device) (my/drive-set name :device device)))
      (my/defsetting (intern (format "drive-%s-how" name))
        :section "Drives" :title (format "%s: kind" title) :type 'choice
        :doc "VeraCrypt opens with VeraCrypt's own password window; plain ones just mount."
        :choices '(("Plain" . plain) ("VeraCrypt" . veracrypt))
        :default (plist-get drive :how)
        :get (funcall get :how)
        :set (lambda (how) (my/drive-set name :how how)))
      (my/defsetting (intern (format "drive-%s-mount" name))
        :section "Drives" :title (format "%s: opens at" title) :type 'text
        :doc "Where its files appear once it's open (VeraCrypt: its mount folder)."
        :default (my/drive-get drive :mount)
        :get (funcall get :mount)
        :set (lambda (mount) (my/drive-set name :mount (file-name-as-directory (expand-file-name mount)))))
      (my/defsetting (intern (format "drive-%s-open" name))
        :section "Drives" :title (format "%s: open it now" title) :type 'action
        :label (lambda () (if (my/drive-mounted-p (my/drive-named name)) "Show files" "Open now"))
        :doc (lambda () (if (my/drive-mounted-p (my/drive-named name))
                            "It's open: see its files."
                          "Mount or unlock it now (any key while it waits skips)."))
        :action (lambda ()
                  (let ((d (my/drive-named name)))
                    (if (my/drive-mounted-p d)
                        (dired-other-window (my/drive-get d :mount))
                      (my/drive-ensure d "Settings"))))))))

(my/defsetting 'drive-wait
  :section "Drives" :title "Wait for a drive (seconds)" :type 'number :min 30 :max 1800 :step 30
  :doc "How long \"Plug in …\" waits before giving up."
  :var 'my/drive-wait-seconds)

;;; containers
;; ---------------------------------------------------------------------

(my/defsetting 'container-engine
  :section "Containers" :title "Engine" :type 'choice
  :doc "What runs containers. Automatic uses docker when its daemon is up, else podman."
  :choices '(("Automatic" . nil) ("podman" . "podman") ("docker" . "docker"))
  :get (lambda () (bound-and-true-p my/containers-engine))
  :set (lambda (engine)
         (setq my/containers-engine engine)
         (when (boundp 'my/containers--engine) (setq my/containers--engine nil))))

(my/defsetting 'container-panel-width
  :section "Containers" :title "Panel width" :type 'number :min 30 :max 90 :step 2
  :doc "Columns the containers panel takes beside your code."
  :var 'my/containers-panel-width)

(my/defsetting 'container-interval
  :section "Containers" :title "Refresh every (seconds)" :type 'number :min 1 :max 30 :step 1
  :doc "How often an open containers panel checks what's running."
  :var 'my/containers-interval)

;;; discord
;; ---------------------------------------------------------------------

(my/defsetting 'code-discord
  :section "Discord" :title "Show your code" :type 'toggle
  :doc "\"applying pressure on line N\" / \"at file\", from the tab's code window (M-x presence-mode)."
  :default nil
  :var 'presence-mode
  :set (lambda (on)
         (when (and (fboundp 'presence-mode)
                    (not (eq (and on t) (and (bound-and-true-p presence-mode) t))))
           (presence-mode (if on 1 -1)))))

(my/defsetting 'code-discord-pressure
  :section "Discord" :title "Say \"applying pressure\"" :type 'toggle
  :doc "On: \"applying pressure on line 43\" / \"at init.el\".  Off: \"editing init.el\" / \"on line 43\"."
  :default t
  :var 'my/presence-pressure)

(my/defsetting 'music-discord
  :section "Discord" :title "Show your music" :type 'toggle
  :doc "What's playing, as a status of its own: \"Listening to\" the title, the artist, the cover."
  :default nil
  :var 'my/music-discord-mode
  :set (lambda (on)
         (when (and (fboundp 'my/music-discord-mode)
                    (not (eq (and on t) (and (bound-and-true-p my/music-discord-mode) t))))
           (my/music-discord-mode (if on 1 -1)))))

(my/defsetting 'music-presence-host
  :section "Discord" :title "Covers go to" :type 'choice
  :doc "Where song covers are uploaded for the music status; the other is the backup."
  :choices '(("ImgBB" . imgbb) ("Imgur (not in the UK)" . imgur))
  :var 'my/music-presence-host :default 'imgbb)

;;; music
;; ---------------------------------------------------------------------

(my/defsetting 'music-line-highlight
  :section "Music" :title "Colour the line you're on" :type 'toggle
  :doc "Off: no colour band on the selected line (the cursor stays)."
  :var 'my/music-line-highlight
  :set (lambda (on) (setq my/music-line-highlight on)
         (when (fboundp 'my/music-apply-theme) (my/music-apply-theme))))

(my/defsetting 'music-folder
  :section "Music" :title "Music folder" :type 'directory
  :doc "Where your library lives (on the pub drive by default)."
  :var 'my/music-directory)

(my/defsetting 'music-output
  :section "Music" :title "Output" :type 'choice :default nil
  :doc "Which speakers, headphones or device the music plays through."
  :choices (lambda () (and (fboundp 'my/music--outputs) (my/music--outputs)))
  :get (lambda () (bound-and-true-p my/music-output))
  :set (lambda (name) (when (fboundp 'my/music-set-output) (my/music-set-output name))))

(my/defsetting 'volume-step
  :section "Music" :title "Volume step" :type 'number :min 1 :max 25 :step 1
  :doc "How much louder or quieter one press makes it."
  :var 'my/music-volume-step)

(my/defsetting 'lyrics-width
  :section "Music" :title "Lyrics width" :type 'number :min 0.2 :max 0.7 :step 0.05
  :doc "Share of the window the docked lyrics take."
  :var 'my/music-lyrics-width)

(my/defsetting 'lyrics-prefer
  :section "Music" :title "Lyrics in the file and online" :type 'choice
  :doc "When a song has its own lyrics and lrclib has some too: ask, keep the file's, or take lrclib's."
  :choices '(("Ask" . ask) ("Keep the file's" . local) ("Online" . online))
  :var 'my/music-lyrics-prefer)

(my/defsetting 'lyrics-store
  :section "Music" :title "Save lyrics into songs" :type 'toggle
  :doc "Lyrics found online are written into the song file, so they're there offline."
  :var 'my/music-lyrics-store)

;;; airpods
;; ---------------------------------------------------------------------

(my/defsetting 'airpods-page-width
  :section "AirPods" :title "Page width" :type 'number :min 40 :max 140 :step 4
  :doc "Columns the AirPods page opens with."
  :var 'my/airpods-page-width)

(my/defsetting 'airpods-tray
  :section "AirPods" :title "Icon in the mode line" :type 'choice
  :doc "Their mode and battery beside the music; click for the AirPods page."
  :choices '(("Always (dim when away)" . t) ("Only when connected" . connected) ("Never" . nil))
  :default t
  :var 'my/airpods-tray)

(my/defsetting 'airpods-low-battery
  :section "AirPods" :title "Warn when a bud is low" :type 'choice
  :doc "Once at each level, while you're wearing them (desktop notification too)."
  :choices '(("At 20% and 10%" . (20 10)) ("At 15% and 5%" . (15 5)) ("At 10%" . (10)) ("Never" . nil))
  :default '(20 10)
  :var 'my/airpods-low-battery)

(my/defsetting 'airpods-cycle
  :section "AirPods" :title "N steps through" :type 'choice
  :doc "The modes N (music page, AirPods page) goes through, like squeezing the stem."
  :choices '(("Noise cancellation · transparency · adaptive" . (anc transparency adaptive))
             ("Noise cancellation · transparency" . (anc transparency))
             ("Noise cancellation · transparency · off" . (anc transparency off)))
  :default '(anc transparency adaptive)
  :var 'my/airpods-cycle)

(my/defsetting 'airpods-offer-mic
  :section "AirPods" :title "Offer their mic" :type 'toggle
  :doc "Off: this PC's Bluetooth breaks headset audio (corrupted SCO), so their mic gives silence. On with a Bluetooth that handles it."
  :default nil
  :var 'my/audio-offer-airpods-mic)

(my/defsetting 'airpods-reconnect
  :section "AirPods" :title "Reconnect when they drop" :type 'toggle
  :doc "If they drop while in your ears, they're connected again (three tries). Not from the case, or after you let them go."
  :default t
  :var 'my/airpods-reconnect)

(my/defsetting 'mode-line-tray
  :section "Appearance" :title "Tray icons in the mode line" :type 'toggle
  :doc "Small icons (AirPods…) on the right of the mode line, each opening its page."
  :default t
  :var 'my/ml-tray)

;;; mail
;; ---------------------------------------------------------------------

(my/defsetting 'mail-keyserver
  :section "Mail" :title "Key server" :type 'text
  :doc "Where PGP keys of people you write to are looked up."
  :var 'my/mail-keyserver)

;;; startup
;; ---------------------------------------------------------------------

;; put back what was changed
(my/settings-apply-saved)
(my/settings-apply-theme)

(provide 'settings-list)

;;; settings-list.el ends here
