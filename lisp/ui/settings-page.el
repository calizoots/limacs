;;; ui/settings-page.el  -*- lexical-binding: t; -*-

;; Settings: one page for this config's own options

;; Every option of the config that's worth changing, grouped like VS
;; Code's settings: a title, a line saying what it does, and a control
;; on the right (a switch, a pick-one, a − n + stepper, a folder or a
;; button).  Changes apply at once and are remembered in
;; ~/.emacs.d/settings.eld (only what differs from the default).  A bar
;; on the left marks what you've changed; r puts one back.
;;
;; Sections can show a live preview under their heading (indentation,
;; pairs, drives…) and a "Try it" button that opens a scratch buffer
;; with the settings in force, to feel them before keeping them.
;;
;; This file is the page; the settings themselves are in
;; settings-list.el.  Adding one is a `my/defsetting' form there.
;;
;; Keys
;; ---------------------------------------------------------------------
;;   SPC t s  open Settings (also the gear icon, and "settings" in search)
;; On the page:
;;   j / k  next / previous     RET or SPC  toggle, pick, type or press
;;   h / l  or  - / +  step a number down (or the previous choice) / up
;;   TAB / S-TAB  next / previous section       t  try the section out
;;   / or s  search as you type: this page, every Emacs option, and
;;           commands (with their keys); RET keeps it, C-g puts it back
;;   p  pin an Emacs option onto the page    r  reset    q  close

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(declare-function nerd-icons-mdicon "nerd-icons")
(declare-function evil-define-key "evil-core")
(declare-function evil-set-initial-state "evil-core")
(declare-function my/tab--mix "tabs")
(declare-function my/tab--face-color "tabs")
(declare-function my/menu "tabs")

(defvar my/settings-file (locate-user-emacs-file "settings.eld")
  "Where changed settings are kept.")

;;; the registry
;; ---------------------------------------------------------------------

(defvar my/settings nil "Every setting, in page order (plists).")

(defvar my/settings-sections nil
  "Section NAME -> plist: :doc, :preview (a function returning text to
show under the heading), :try (a function that opens a playground).")

(defvar my/settings--pending (make-hash-table :test #'eq)
  "Values waiting for their package to load (settings with :after).")

(defvar my/settings--waiting (make-hash-table :test #'eq)
  "Settings that already wait on their package.")

(defun my/defsetting (id &rest props)
  "Declare setting ID.  PROPS:
:section :title :doc        where it shows and what it says
                            (:doc can be a function, for live text)
:type     toggle, choice, number, text, list, directory or action
:var      the variable it reads and sets (unless :get / :set are given)
:get :set functions to read it and to apply a new value
:after    a feature: apply (again) once it loads, so the package's own
          setup doesn't overwrite the choice
:choices  a list (or a function returning one) for choice;
          entries are values or (LABEL . VALUE)
:min :max :step   for numbers
:label :action    for action: the button's text and what it does
:default  the default, when it isn't simply the value at load time"
  (let ((setting (append (list :id id) props)))
    (unless (or (plist-member setting :default) (eq (plist-get setting :type) 'action))
      (setq setting (plist-put setting :default (my/settings--get setting))))
    (setq my/settings (append (seq-remove (lambda (s) (eq (plist-get s :id) id)) my/settings)
                              (list setting)))))

(defun my/defsection (name &rest props)
  "Describe section NAME (see `my/settings-sections')."
  (setf (alist-get name my/settings-sections nil nil #'equal) props))

(defun my/settings--section (name)
  (alist-get name my/settings-sections nil nil #'equal))

(defvar my/settings-sources nil
  "Functions that add to the page: each is called with the search text
(nil when there's none) and returns more settings to show after the
page's own, in the same plist form as `my/defsetting' (with :id and
:section).  settings-emacs.el adds Emacs's own options and commands.")

(defvar my/settings-find-functions nil
  "Functions called with an ID the page doesn't define; the first to
return a setting wins.  Lets sources make settings on demand (so a
saved Emacs option is found again at startup).")

(defun my/settings--find (id)
  (or (seq-find (lambda (s) (eq (plist-get s :id) id)) my/settings)
      (run-hook-with-args-until-success 'my/settings-find-functions id)))

(defun my/settings--get (setting)
  (let ((id (plist-get setting :id))
        (var (plist-get setting :var)))
    (cond ((not (eq (gethash id my/settings--pending 'none) 'none))
           (gethash id my/settings--pending))
          ((plist-get setting :get) (ignore-errors (funcall (plist-get setting :get))))
          (var (if (boundp var) (symbol-value var) (plist-get setting :default))))))

(defun my/settings--apply-now (setting value)
  (if (plist-get setting :set)
      (funcall (plist-get setting :set) value)
    (set-default (plist-get setting :var) value)))

(defun my/settings--apply (setting value)
  "Make VALUE live for SETTING (and again once its :after package loads)."
  (let ((after (plist-get setting :after))
        (id (plist-get setting :id)))
    (if (or (null after) (featurep after))
        (my/settings--apply-now setting value)
      ;; not loaded yet: set what can be set, and finish when it loads
      (ignore-errors (my/settings--apply-now setting value))
      (puthash id value my/settings--pending)
      (unless (gethash id my/settings--waiting)
        (puthash id t my/settings--waiting)
        (with-eval-after-load after
          (let ((v (gethash id my/settings--pending 'none)))
            (remhash id my/settings--pending)
            (unless (eq v 'none)
              (condition-case err
                  (my/settings--apply-now (my/settings--find id) v)
                (error (message "Settings: couldn't apply %s: %s" id (error-message-string err)))))))))))

(defun my/settings--choices (setting)
  "SETTING's choices as (LABEL . VALUE)."
  (let ((choices (plist-get setting :choices)))
    (mapcar (lambda (c) (if (consp c) c (cons (format "%s" c) c)))
            (if (functionp choices) (funcall choices) choices))))

(defun my/settings--label (setting value)
  (pcase (plist-get setting :type)
    ('choice (or (car (rassoc value (my/settings--choices setting))) (format "%s" value)))
    ('directory (abbreviate-file-name (or value "")))
    ('list (if value (string-join value ", ") "none"))
    ('lisp (let ((print-length 8) (print-level 3)) (prin1-to-string value)))
    ('number (if (floatp value) (format "%.2f" value) (format "%s" value)))
    (_ (format "%s" value))))

(defun my/settings--doc (setting)
  (let ((doc (plist-get setting :doc)))
    (or (if (functionp doc) (ignore-errors (funcall doc)) doc) "")))

;;; remembering
;; ---------------------------------------------------------------------

(defun my/settings--saved ()
  (when (file-exists-p my/settings-file)
    (ignore-errors
      (with-temp-buffer
        (insert-file-contents my/settings-file)
        (read (current-buffer))))))

(defun my/settings--save (id value)
  "Remember VALUE for ID (forget it when it's the default again)."
  (let* ((setting (my/settings--find id))
         (saved (assq-delete-all id (copy-alist (my/settings--saved)))))
    (unless (equal value (plist-get setting :default))
      (setq saved (append saved (list (cons id value)))))
    (my/settings--write saved)))

(defun my/settings--write (saved)
  "Keep SAVED, the whole alist, in `my/settings-file'."
  (with-temp-file my/settings-file
    (insert ";; changed settings (SPC t s); only what differs from the defaults\n")
    (let ((print-length nil) (print-level nil))
      (pp saved (current-buffer)))))

(defun my/settings-set (id value)
  "Set ID to VALUE now and from now on."
  (let ((setting (my/settings--find id)))
    (my/settings--apply setting value)
    (my/settings--save id value)
    (my/settings--redraw)))

(defun my/settings-apply-saved ()
  "Put back every remembered setting (at startup)."
  (dolist (entry (my/settings--saved))
    (when-let ((setting (my/settings--find (car entry))))
      (condition-case err
          (my/settings--apply setting (cdr entry))
        (error (message "Settings: couldn't apply %s: %s" (car entry) (error-message-string err)))))))

;;; looks
;; ---------------------------------------------------------------------

(defface my/settings-section '((t :weight semibold)) "APPEARANCE, EDITOR…")
(defface my/settings-title '((t)) "A setting's name.")
(defface my/settings-doc '((t)) "What it does.")
(defface my/settings-control '((t)) "The value on the right.")
(defface my/settings-on '((t)) "A switch that's on.")
(defface my/settings-changed '((t)) "The bar beside a changed setting.")
(defface my/settings-hover '((t)) "Under the mouse.")
(defface my/settings-current '((t)) "The setting you're on.")
(defface my/settings-preview '((t)) "The preview panel under a section's heading.")
(defface my/settings-faint '((t)) "Whitespace dots and other quiet marks in previews.")
(defface my/settings-cursor '((t)) "The cursor drawn inside previews.")
(defface my/settings-index '((t)) "The section links at the top.")
(defface my/settings-search '((t)) "The search field.")
(defface my/settings-match '((t :weight bold)) "Search words in a setting's title.")

(defvar my/settings--preview-cache (make-hash-table :test #'equal)
  "Previews already drawn, by what they show (cleared with the theme).")

(defun my/settings-apply-theme (&rest _)
  (when (fboundp 'my/tab--mix)
    (let* ((bg (my/tab--face-color 'default :background "#1e1f22"))
           (fg (my/tab--face-color 'default :foreground "#dfe1e5"))
           (accent (my/tab--face-color 'link :foreground "#56a8f5"))
           (panel (my/tab--mix fg bg 0.045)))
      (set-face-attribute 'my/settings-section nil :foreground (my/tab--mix fg bg 0.55) :height 0.85)
      (set-face-attribute 'my/settings-title nil :foreground (my/tab--mix fg bg 0.92))
      (set-face-attribute 'my/settings-doc nil :foreground (my/tab--mix fg bg 0.45) :height 0.9)
      (set-face-attribute 'my/settings-control nil :foreground fg
                          :background (my/tab--mix fg bg 0.08)
                          :box (list :line-width '(6 . 2) :color (my/tab--mix fg bg 0.08)))
      (set-face-attribute 'my/settings-on nil :foreground (my/tab--mix accent bg 0.9))
      (set-face-attribute 'my/settings-changed nil :background (my/tab--mix accent bg 0.8))
      (set-face-attribute 'my/settings-hover nil :background (my/tab--mix fg bg 0.14))
      (set-face-attribute 'my/settings-current nil :background (my/tab--mix fg bg 0.05) :extend t)
      (set-face-attribute 'my/settings-preview nil :background panel)
      (set-face-attribute 'my/settings-faint nil :foreground (my/tab--mix fg panel 0.22))
      (set-face-attribute 'my/settings-cursor nil :foreground accent :background accent)
      (set-face-attribute 'my/settings-index nil :foreground (my/tab--mix fg bg 0.6) :height 0.9)
      (set-face-attribute 'my/settings-search nil :background (my/tab--mix fg bg 0.07)
                          :box (list :line-width '(1 . 7) :color (my/tab--mix fg bg 0.07)))
      (set-face-attribute 'my/settings-match nil :foreground accent :weight 'semibold)
      (clrhash my/settings--preview-cache))))

(defun my/settings--icon (name fallback &optional face)
  (or (ignore-errors
        (let ((icon (nerd-icons-mdicon name)))
          (propertize (substring-no-properties icon)
                      'face `(:family ,(plist-get (get-text-property 0 'face icon) :family)
                              :height 1.3 ,@(when face (list :inherit face))))))
      fallback))

;;; drawing
;; ---------------------------------------------------------------------

(defun my/settings-column (n)
  "Space up to column N of a preview's text (columns of the default font,
so smaller text before it doesn't throw the column off)."
  (propertize " " 'display `(space :align-to ,(+ 7 n))))

(defun my/settings-caret ()
  "A thin cursor for previews."
  (propertize " " 'display '(space :width (2)) 'face 'my/settings-cursor))

(defvar-local my/settings--filter nil "Only settings matching this show.")

(defvar my/settings-page-width 100 "Widest the page gets, in columns.")

(defvar-local my/settings--margin 0 "Columns left and right of the centred page.")

(defun my/settings--right (string)
  "STRING against the right edge of the page."
  (concat (propertize " " 'display `(space :align-to (- right (,(+ (string-pixel-width string)
                                                                   (* 2 (frame-char-width)))))))
          string))

(defun my/settings--button (text action help)
  (propertize text 'my/settings-click action 'mouse-face 'my/settings-hover 'help-echo help))

(defun my/settings--segmented-p (setting)
  "Few short fixed choices: drawn side by side instead of a drop-down."
  (let ((choices (plist-get setting :choices)))
    (and (eq (plist-get setting :type) 'choice)
         (not (functionp choices)) (listp choices) (<= 2 (length choices) 4)
         (< (apply #'+ (mapcar (lambda (c) (length (car c))) (my/settings--choices setting))) 34))))

(defun my/settings--control (setting value)
  "The control on the right for SETTING showing VALUE."
  (let ((id (plist-get setting :id)))
    (pcase (plist-get setting :type)
      ('toggle
       (my/settings--button
        (if value
            (concat (propertize "on " 'face 'my/settings-doc)
                    (my/settings--icon "nf-md-toggle_switch" "[●]" 'my/settings-on))
          (concat (propertize "off " 'face 'my/settings-doc)
                  (my/settings--icon "nf-md-toggle_switch_off_outline" "[○]" 'my/settings-doc)))
        (lambda () (my/settings-set id (not value)))
        "Click to switch"))
      ('number
       (concat (my/settings--button (propertize " − " 'face 'my/settings-control)
                                    (lambda () (my/settings-step id -1)) "Less")
               " "
               (my/settings--button (propertize (concat " " (my/settings--label setting value) " ")
                                                'face 'my/settings-control)
                                    (lambda () (my/settings-edit id)) "Click to type a value")
               " "
               (my/settings--button (propertize " + " 'face 'my/settings-control)
                                    (lambda () (my/settings-step id 1)) "More")))
      ('choice
       (if (my/settings--segmented-p setting)
           (mapconcat
            (lambda (c)
              (let ((v (cdr c)))
                (my/settings--button
                 (if (equal v value)
                     (propertize (concat " " (car c) " ") 'face '(:inherit my/settings-control :weight semibold))
                   (propertize (concat " " (car c) " ") 'face 'my/settings-doc))
                 (lambda () (my/settings-set id v))
                 (format "Use %s" (car c)))))
            (my/settings--choices setting) " ")
         (my/settings--button (propertize (concat " " (truncate-string-to-width
                                                       (my/settings--label setting value) 44 nil nil "…")
                                                  "  ▾ ")
                                          'face 'my/settings-control)
                              (lambda () (my/settings-edit id)) "Click to choose")))
      ('action
       (let ((label (plist-get setting :label)))
         (my/settings--button (propertize (concat " " (if (functionp label) (funcall label) (or label "Run"))
                                                  "  › ")
                                          'face 'my/settings-control)
                              (lambda () (my/settings-run id)) "Click to do it")))
      (_
       (my/settings--button (propertize (concat " " (truncate-string-to-width
                                                     (my/settings--label setting value) 40 nil nil "…")
                                                "  ✎ ")
                                        'face 'my/settings-control)
                            (lambda () (my/settings-edit id)) "Click to change")))))

(defun my/settings--words (&optional text)
  "The search words in TEXT (the filter by default), lower case."
  (split-string (downcase (or text my/settings--filter "")) "[ \t]+" t))

(defun my/settings--matches (setting)
  "Non-nil if every search word is in SETTING's section, title or note."
  (or (null my/settings--filter)
      (let ((text (downcase (concat (plist-get setting :section) " " (plist-get setting :title)
                                    " " (my/settings--doc setting) " " (or (plist-get setting :keywords) "")))))
        (seq-every-p (lambda (w) (string-search w text)) (my/settings--words)))))

(defun my/settings--marked (text)
  "TEXT with the search words in it picked out."
  (let ((text (copy-sequence text)) (lower (downcase text)))
    (dolist (w (my/settings--words))
      (let ((start 0))
        (while (setq start (string-search w lower start))
          (add-face-text-property start (+ start (length w)) 'my/settings-match nil text)
          (setq start (+ start (length w))))))
    text))

(defun my/settings--box (text)
  "TEXT (lines) as a tinted panel across the page, indented under a heading."
  (let* ((right (- my/settings-page-width 4))
         (fill (lambda () (propertize " " 'display `(space :align-to ,right) 'face 'my/settings-preview)))
         ;; a thin band of panel above and below the text
         ;; (its indent is a fixed width: small text would start the band early)
         (edge (let ((s (concat (propertize " " 'display '(space :width 4)) (funcall fill) "\n")))
                 (add-face-text-property 0 (length s) '(:height 0.45) t s)
                 s)))
    (concat edge
            (mapconcat (lambda (line)
                         (let ((l (concat "   " line)))
                           (add-face-text-property 0 (length l) 'my/settings-preview t l)
                           (concat "    " l (funcall fill) "\n")))
                       (split-string text "\n")
                       "")
            edge)))

(defun my/settings--section-header (name)
  "The heading of section NAME: its title, buttons, note and preview."
  (let* ((props (my/settings--section name))
         (try (plist-get props :try))
         (doc (plist-get props :doc))
         (preview (and (plist-get props :preview)
                       (condition-case err (funcall (plist-get props :preview))
                         (error (format "(preview failed: %s)" (error-message-string err)))))))
    (concat
     (propertize (concat "\n\n  " (propertize (upcase name) 'face 'my/settings-section)
                         (if try
                             (my/settings--right
                              (my/settings--button (propertize " Try it  ↗ " 'face 'my/settings-control)
                                                   try "Open a scratch buffer with these settings (t)"))
                           "")
                         "\n")
                 'my/settings-section name)
     (if doc (concat "  " (propertize doc 'face 'my/settings-doc) "\n") "")
     (if (and preview (not (string-empty-p preview)))
         (concat "\n" (my/settings--box preview))
       ""))))

(defun my/settings--index (sections)
  "Links to SECTIONS, wrapped to the page."
  (let ((lines '()) (line "  ") (width (- my/settings-page-width 4)))
    (dolist (name sections)
      (let ((link (my/settings--button (propertize name 'face 'my/settings-index)
                                       (lambda () (my/settings-goto-section name))
                                       (format "Go to %s" name))))
        (when (> (+ (string-width line) (string-width name) 3) width)
          (push line lines)
          (setq line "  "))
        (setq line (concat line (if (equal line "  ") "" (propertize "  ·  " 'face 'my/settings-faint)) link))))
    (push line lines)
    (string-join (nreverse lines) "\n")))

(defun my/settings--render ()
  (let* ((inhibit-read-only t)
         (id (get-text-property (point) 'my/settings-id))
         (section nil)
         (window (get-buffer-window (current-buffer)))
         ;; the whole width (margins included), so setting them doesn't feed back
         (width (if window (- (window-total-width window) 2) my/settings-page-width))
         (shown (append (seq-filter #'my/settings--matches my/settings)
                        (mapcan (lambda (source) (copy-sequence (ignore-errors (funcall source my/settings--filter))))
                                my/settings-sources))))
    (setq my/settings--margin (max 0 (/ (- width my/settings-page-width) 2)))
    (setq-local left-margin-width my/settings--margin
                right-margin-width my/settings--margin)
    (when window
      (set-window-margins window my/settings--margin my/settings--margin))
    (erase-buffer)
    (insert "\n  " (propertize "Settings" 'face '(:height 1.6 :weight light)) "\n")
    (insert "  " (propertize "j/k move · RET change · h/l step · TAB section · t try it · p pin · r reset · q close"
                             'face 'my/settings-doc)
            "\n\n")
    (insert (my/settings--search-bar) "\n\n")
    (insert (my/settings--index (delete-dups (mapcar (lambda (s) (plist-get s :section)) shown))) "\n")
    (unless shown
      (insert "\n\n  " (propertize (format "Nothing matches \"%s\"." my/settings--filter) 'face 'my/settings-title)
              "\n  " (propertize "Try fewer words, or part of a name (indent, font, lsp, scroll…)." 'face 'my/settings-doc)
              "\n"))
    (dolist (setting shown)
      (let* ((value (my/settings--get setting))
             (action (eq (plist-get setting :type) 'action))
             (changed (and (not action) (not (equal value (plist-get setting :default)))))
             (bar (if changed (propertize " " 'face 'my/settings-changed
                                          'display '(space :width (3)))
                    (propertize " " 'display '(space :width (3))))))
        (unless (equal section (plist-get setting :section))
          (setq section (plist-get setting :section))
          (insert (my/settings--section-header section)))
        (let ((start (point)))
          (insert "\n" bar " "
                  (my/settings--marked (propertize (plist-get setting :title) 'face 'my/settings-title))
                  (my/settings--right (my/settings--control setting value))
                  "\n" bar " "
                  (propertize (my/settings--doc setting) 'face 'my/settings-doc)
                  (if changed
                      (concat "  " (my/settings--button
                                    (propertize "reset" 'face '(:inherit my/settings-doc :underline t))
                                    (let ((sid (plist-get setting :id))) (lambda () (my/settings-reset sid)))
                                    "Back to the default"))
                    "")
                  "\n")
          (put-text-property start (point) 'my/settings-id (plist-get setting :id))
          (put-text-property start (point) 'my/settings-in section))))
    (insert "\n")
    (goto-char (point-min))
    (if-let ((pos (and id (text-property-any (point-min) (point-max) 'my/settings-id id))))
        (progn (goto-char pos) (forward-line 1))
      (my/settings-next))
    (my/settings--highlight)))

(defvar-local my/settings--overlay nil)

(defun my/settings--highlight ()
  "Tint the setting point is on."
  (let ((id (get-text-property (point) 'my/settings-id)))
    (unless my/settings--overlay
      (setq my/settings--overlay (make-overlay 1 1))
      (overlay-put my/settings--overlay 'face 'my/settings-current))
    (if (not id)
        (move-overlay my/settings--overlay 1 1)
      (let ((start (or (previous-single-property-change (1+ (point)) 'my/settings-id) (point-min)))
            (end (or (next-single-property-change (point) 'my/settings-id) (point-max))))
        (move-overlay my/settings--overlay start end)))))

(defun my/settings--redraw ()
  (when-let ((buffer (get-buffer "*Settings*")))
    (with-current-buffer buffer
      (let* ((window (get-buffer-window buffer))
             (start (and window (window-start window)))
             ;; the window's own point: when another window is selected
             ;; (Try it), it isn't the buffer's, and redrawing resets it
             (here (and window (window-point window))))
        (when here (goto-char here))
        (my/settings--render)
        (when window
          (set-window-point window (point))
          (set-window-start window start t))))))

;;; changing things
;; ---------------------------------------------------------------------

(defun my/settings--here ()
  (or (my/settings--find (get-text-property (point) 'my/settings-id))
      (user-error "Not on a setting")))

(defun my/settings--read (setting)
  "Ask for a new value for SETTING."
  (let ((value (my/settings--get setting))
        (title (plist-get setting :title)))
    (pcase (plist-get setting :type)
      ('toggle (not value))
      ('choice
       (let* ((choices (my/settings--choices setting))
              (pick (completing-read (format "%s: " title) (mapcar #'car choices) nil t nil nil
                                     (my/settings--label setting value))))
         (cdr (assoc pick choices))))
      ('number
       (let ((n (read-number (format "%s (%s–%s): " title (plist-get setting :min) (plist-get setting :max))
                             value)))
         (my/settings--clamp setting n)))
      ('directory (file-name-as-directory (read-directory-name (format "%s: " title) value nil t)))
      ('lisp (read-from-minibuffer (format "%s (a Lisp value): " title)
                                   (let ((print-length nil) (print-level nil)) (prin1-to-string value))
                                   read-expression-map t))
      ('list (seq-remove #'string-empty-p
                         (mapcar #'string-trim
                                 (split-string (read-string (format "%s (comma separated): " title)
                                                            (string-join value ", "))
                                               ","))))
      (_ (read-string (format "%s: " title) (format "%s" (or value "")))))))

(defun my/settings--clamp (setting n)
  (let ((min (plist-get setting :min)) (max (plist-get setting :max)))
    (when min (setq n (max min n)))
    (when max (setq n (min max n)))
    n))

(defun my/settings-run (&optional id)
  "Press the button of the action setting at point (or ID)."
  (interactive)
  (let ((setting (if id (my/settings--find id) (my/settings--here))))
    (funcall (plist-get setting :action))
    (my/settings--redraw)))

(defun my/settings-edit (&optional id)
  "Change the setting at point (or ID)."
  (interactive)
  (let* ((setting (if id (my/settings--find id) (my/settings--here)))
         (read (lambda () (my/settings--read setting))))
    (if (eq (plist-get setting :type) 'action)
        (my/settings-run (plist-get setting :id))
      (my/settings-set (plist-get setting :id)
                       (if (and (fboundp 'my/with-vertico) (memq (plist-get setting :type) '(choice)))
                           (let (result)
                             (my/with-vertico (lambda () (interactive) (setq result (funcall read))))
                             result)
                         (funcall read))))))

(defun my/settings--cycle (setting direction)
  "The choice DIRECTION (1 or -1) away from SETTING's current one."
  (let* ((choices (mapcar #'cdr (my/settings--choices setting)))
         (here (or (seq-position choices (my/settings--get setting)) 0)))
    (nth (mod (+ here direction) (length choices)) choices)))

(defun my/settings-step (&optional id direction)
  "Step the number at point (or ID) by its :step, DIRECTION 1 or -1.
On a choice: the next or previous choice.  On a switch: on or off."
  (interactive)
  (let* ((setting (if id (my/settings--find id) (my/settings--here)))
         (direction (or direction 1))
         (sid (plist-get setting :id)))
    (pcase (plist-get setting :type)
      ('number
       (let* ((step (or (plist-get setting :step) 1))
              (raw (+ (my/settings--get setting) (* direction step)))
              ;; whole-number steps snap to the step (113 -> 120, not 123)
              (snapped (if (integerp step) (* step (round raw step)) raw))
              (new (my/settings--clamp setting snapped)))
         (my/settings-set sid (if (floatp step) (/ (round (* new 100)) 100.0) new))))
      ('choice (my/settings-set sid (my/settings--cycle setting direction)))
      ('toggle (my/settings-set sid (> direction 0)))
      (_ (user-error "Nothing to step here")))))

(defun my/settings-up () (interactive) (my/settings-step nil 1))
(defun my/settings-down () (interactive) (my/settings-step nil -1))

(defun my/settings-activate ()
  "Toggle a switch, cycle a short choice, press a button, or change the value at point."
  (interactive)
  (let ((setting (my/settings--here)))
    (cond ((eq (plist-get setting :type) 'toggle)
           (my/settings-set (plist-get setting :id) (not (my/settings--get setting))))
          ((my/settings--segmented-p setting)
           (my/settings-set (plist-get setting :id) (my/settings--cycle setting 1)))
          (t (my/settings-edit)))))

(defun my/settings-reset (&optional id)
  "Put the setting at point (or ID) back to its default."
  (interactive)
  (let ((setting (if id (my/settings--find id) (my/settings--here))))
    (unless (eq (plist-get setting :type) 'action)
      (my/settings-set (plist-get setting :id) (plist-get setting :default)))))

(defun my/settings-filter (text)
  "Show only settings matching TEXT (empty shows all)."
  (interactive (list (read-string "Filter settings: " my/settings--filter)))
  (setq my/settings--filter (unless (string-empty-p (string-trim (or text ""))) (string-trim text)))
  (my/settings--render)
  ;; results from the top
  (goto-char (point-min))
  (my/settings-next)
  (when-let ((window (get-buffer-window (current-buffer))))
    (set-window-start window (point-min))))

;;; searching
;; ---------------------------------------------------------------------

(defun my/settings--search-bar ()
  "The search field across the top of the page."
  (let* ((query my/settings--filter)
         (icon (my/settings--icon "nf-md-magnify" "⌕" 'my/settings-doc))
         (field (concat " " icon "  "
                        (if query
                            (propertize query 'face 'my/settings-title)
                          (propertize "Search settings, Emacs options and commands" 'face 'my/settings-doc))
                        (propertize " " 'display `(space :align-to ,(- my/settings-page-width 14)))))
         (end (concat (if query
                          (my/settings--button (propertize "× clear" 'face 'my/settings-doc)
                                               (lambda () (my/settings-filter "")) "Show everything again")
                        (propertize "/ to search" 'face 'my/settings-faint))
                      (propertize " " 'display `(space :align-to ,(- my/settings-page-width 2))))))
    (setq field (my/settings--button field #'my/settings-search "Search (/)"))
    (add-face-text-property 0 (length field) 'my/settings-search t field)
    (add-face-text-property 0 (length end) 'my/settings-search t end)
    (concat "  " field end)))

(defun my/settings-search ()
  "Search the page as you type: settings, Emacs options and commands.
RET keeps the results, C-g puts back what was showing."
  (interactive)
  (let* ((page (get-buffer "*Settings*"))
         (before (buffer-local-value 'my/settings--filter page))
         (timer nil)
         (update (lambda (text)
                   (when (buffer-live-p page)
                     (with-current-buffer page (my/settings-filter text))))))
    (condition-case nil
        (let ((text (minibuffer-with-setup-hook
                        (lambda ()
                          (add-hook 'after-change-functions
                                    (lambda (&rest _)
                                      (let ((text (minibuffer-contents-no-properties)))
                                        (when timer (cancel-timer timer))
                                        (setq timer (run-with-idle-timer 0.1 nil update text))))
                                    nil t))
                      (read-from-minibuffer "Search settings: " before))))
          (when timer (cancel-timer timer))
          (funcall update text))
      (quit (when timer (cancel-timer timer))
            (funcall update before)))))

(defun my/settings-pin ()
  "Pin the Emacs option at point to the page (or unpin it)."
  (interactive)
  (let* ((setting (my/settings--here))
         (pin (plist-get setting :pin)))
    (unless pin (user-error "Only Emacs options can be pinned (these are on the page already)"))
    (funcall pin)
    (my/settings--redraw)))

(defun my/settings-try ()
  "Open the playground of the section point is in."
  (interactive)
  (let* ((section (or (get-text-property (point) 'my/settings-in)
                      (get-text-property (point) 'my/settings-section)))
         (try (plist-get (my/settings--section section) :try)))
    (if try (funcall try) (user-error "Nothing to try in %s" (or section "this section")))))

;;; moving
;; ---------------------------------------------------------------------

(defun my/settings-next ()
  (interactive)
  (let ((id (get-text-property (point) 'my/settings-id)))
    (let ((next (next-single-property-change (point) 'my/settings-id)))
      (while (and next (or (null (get-text-property next 'my/settings-id))
                           (eq (get-text-property next 'my/settings-id) id)))
        (setq next (next-single-property-change next 'my/settings-id)))
      (when next (goto-char next) (forward-line 1))))
  (my/settings--highlight))

(defun my/settings-previous ()
  (interactive)
  (let ((id (get-text-property (point) 'my/settings-id))
        (pos (point)))
    ;; back to this setting's start, then to the previous one's
    (setq pos (or (previous-single-property-change pos 'my/settings-id) (point-min)))
    (while (and (> pos (point-min))
                (or (null (get-text-property (1- pos) 'my/settings-id))
                    (eq (get-text-property (1- pos) 'my/settings-id) id)))
      (setq pos (or (previous-single-property-change pos 'my/settings-id) (point-min))))
    (when (> pos (point-min))
      (goto-char (1- pos))
      (goto-char (or (previous-single-property-change (point) 'my/settings-id) (point-min)))
      (forward-line 1)))
  (my/settings--highlight))

(defun my/settings--find-property (prop value)
  "The first position whose PROP is `equal' to VALUE (strings aren't `eq')."
  (let ((pos (point-min)) found)
    (while (and (not found) pos (< pos (point-max)))
      (if (equal (get-text-property pos prop) value)
          (setq found pos)
        (setq pos (next-single-property-change pos prop))))
    found))

(defun my/settings--first-in (name)
  "Where the first setting of section NAME is drawn."
  (my/settings--find-property 'my/settings-in name))

(defun my/settings-goto-section (name)
  "Jump to section NAME, its heading at the top of the window."
  (let ((heading (my/settings--find-property 'my/settings-section name))
        (first (my/settings--first-in name)))
    (when first
      (goto-char first)
      (forward-line 1)
      (my/settings--highlight)
      (when-let ((window (get-buffer-window (current-buffer))))
        (set-window-start window (save-excursion (goto-char heading) (forward-line 1) (point)))))))

(defun my/settings--sections-shown ()
  (let (names (pos (point-min)))
    (while (setq pos (next-single-property-change pos 'my/settings-section))
      (when-let ((name (get-text-property pos 'my/settings-section)))
        (unless (member name names) (push name names))))
    (nreverse names)))

(defun my/settings-next-section (&optional direction)
  "Jump to the next section (or the previous, DIRECTION -1)."
  (interactive)
  (let* ((names (my/settings--sections-shown))
         (here (get-text-property (point) 'my/settings-in))
         (i (or (seq-position names here) -1))
         (next (nth (mod (+ i (or direction 1)) (length names)) names)))
    (when next (my/settings-goto-section next))))

(defun my/settings-previous-section ()
  (interactive)
  (my/settings-next-section -1))

(defun my/settings-click (event)
  (interactive "e")
  (let ((pos (posn-point (event-start event))))
    (select-window (posn-window (event-start event)))
    (when pos
      (goto-char pos)
      (my/settings--highlight)
      (when-let ((action (get-text-property pos 'my/settings-click)))
        (funcall action)))))

(defvar my/settings-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map [down-mouse-1] #'ignore)
    (define-key map [mouse-1] #'my/settings-click)
    map))

(define-derived-mode my/settings-mode special-mode "Settings"
  "This config's settings."
  (setq-local truncate-lines t
              cursor-type nil
              evil-normal-state-cursor '(nil)
              line-spacing 0.2)
  (display-line-numbers-mode -1)
  (add-hook 'post-command-hook #'my/settings--highlight nil t)
  (add-hook 'window-size-change-functions
            (lambda (w) (with-current-buffer (window-buffer w)
                          (when (derived-mode-p 'my/settings-mode) (my/settings--redraw))))
            nil t))

(defun my/settings-open (&optional id)
  "Open Settings in a tab of its own (on setting ID, if given)."
  (interactive)
  (let ((index (seq-position (mapcar (lambda (tab) (alist-get 'name tab)) (funcall tab-bar-tabs-function))
                             "Settings")))
    (if index
        (tab-bar-select-tab (1+ index))
      (tab-bar-new-tab)
      (tab-bar-rename-tab "Settings"))
    (when (fboundp 'my/session--leave-side-window) (my/session--leave-side-window))
    (delete-other-windows)
    (switch-to-buffer (get-buffer-create "*Settings*"))
    (unless (derived-mode-p 'my/settings-mode) (my/settings-mode))
    (when id (setq my/settings--filter nil))
    (my/settings--render)
    (when-let ((pos (and id (text-property-any (point-min) (point-max) 'my/settings-id id))))
      (goto-char pos)
      (forward-line 1)
      (recenter 6)
      (my/settings--highlight))))

(defun my/settings-quit ()
  (interactive)
  (if (> (length (funcall tab-bar-tabs-function)) 1) (tab-bar-close-tab) (quit-window)))

(with-eval-after-load 'evil
  (evil-set-initial-state 'my/settings-mode 'normal)
  (evil-define-key 'normal my/settings-mode-map
    "j" #'my/settings-next
    "k" #'my/settings-previous
    (kbd "RET") #'my/settings-activate
    (kbd "<return>") #'my/settings-activate
    (kbd "SPC") #'my/settings-activate
    "l" #'my/settings-up
    "+" #'my/settings-up
    "=" #'my/settings-up
    "h" #'my/settings-down
    "-" #'my/settings-down
    (kbd "TAB") #'my/settings-next-section
    (kbd "<tab>") #'my/settings-next-section
    (kbd "<backtab>") #'my/settings-previous-section
    "]" #'my/settings-next-section
    "[" #'my/settings-previous-section
    "t" #'my/settings-try
    "/" #'my/settings-search
    "s" #'my/settings-search
    "p" #'my/settings-pin
    "r" #'my/settings-reset
    "q" #'my/settings-quit
    [down-mouse-1] #'ignore
    [mouse-1] #'my/settings-click)
  (evil-define-key 'normal 'global
    (kbd "<leader>ts") #'my/settings-open))

(with-eval-after-load 'which-key
  (which-key-add-key-based-replacements "SPC t s" "settings"))

(dolist (fn '(load-theme enable-theme disable-theme))
  (advice-add fn :after #'my/settings-apply-theme))

(provide 'settings-page)

;;; settings-page.el ends here
