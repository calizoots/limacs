;;; ui/settings-emacs.el  -*- lexical-binding: t; -*-

;; all of Emacs on the Settings page: its options and its commands

;; The page's search (/) also looks through every option Emacs and its
;; packages define (the ones M-x customize knows, about 3000) and every
;; command:
;;
;;   Emacs options   shown like the page's own settings, with the control
;;                   their type calls for: a switch for on/off, − n + for
;;                   numbers, a pick-one for fixed choices, text, or a Lisp
;;                   value to edit.  Changes are remembered with the rest
;;                   (settings.eld), and put back if the package loads
;;                   later and sets its own.
;;   Commands        with the keys they're on; RET runs one.
;;
;; p pins an option to the page: pinned ones, and any you've changed,
;; are listed under "Your Emacs options" without searching.

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'settings-page)

(defvar my/settings-option-limit 40 "Most Emacs options a search lists.")
(defvar my/settings-command-limit 12 "Most commands a search lists.")

;;; reading Emacs's options
;; ---------------------------------------------------------------------

(defvar my/settings--options nil "Every option Emacs knows right now, by name.")
(defvar my/settings--options-features 0 "How many features were loaded when it was listed.")
(defvar my/settings--option-docs (make-hash-table :test #'eq) "First line of each option's docs.")
(defvar my/settings--option-index nil
  "For searching: (VAR NAME LOWER-CASE-DOC HOOK-P) per option, built with the list.")

(defun my/settings--all-options ()
  "Every customizable variable (listed again when packages load)."
  ;; the types of Emacs's built-in variables (scroll-margin…) live here
  (require 'cus-start)
  (unless (= (length features) my/settings--options-features)
    (let (vars)
      (mapatoms (lambda (s) (when (custom-variable-p s) (push s vars))))
      (setq my/settings--options (sort vars (lambda (a b) (string< a b)))
            my/settings--options-features (length features)
            my/settings--option-index
            (mapcar (lambda (var) (list var (symbol-name var)
                                        (downcase (my/settings--option-doc var))
                                        (my/settings--hook-p var)))
                    my/settings--options))))
  my/settings--options)

(defun my/settings--option-doc (var)
  "The first line of VAR's docs."
  (or (gethash var my/settings--option-docs)
      (puthash var (let ((doc (ignore-errors (documentation-property var 'variable-documentation t))))
                     (if (stringp doc) (car (split-string doc "\n")) ""))
               my/settings--option-docs)))

(defun my/settings--option-home (var)
  "Where VAR comes from: the package or file that defines it."
  (let ((file (ignore-errors (symbol-file var 'defvar))))
    (if file (file-name-sans-extension (file-name-nondirectory file)) "built-in")))

(defun my/settings--standard (var)
  "Emacs's own default for VAR."
  (let ((standard (get var 'standard-value)))
    (and standard (ignore-errors (eval (car standard) t)))))

(defun my/settings--const-choices (alts)
  "ALTS of a choice type as (LABEL . VALUE), or nil unless they're all fixed values."
  (when (and alts (seq-every-p (lambda (alt) (and (consp alt) (eq (car alt) 'const))) alts))
    (mapcar (lambda (alt)
              (let* ((args (cdr alt))
                     (value (car (last args)))
                     (tag (plist-get (butlast args) :tag)))
                (cons (or tag (format "%s" value)) value)))
            alts)))

(defun my/settings--option-type (var)
  "The control VAR's custom type calls for, as setting properties."
  (let* ((type (get var 'custom-type))
         (head (if (consp type) (car type) type))
         (value (and (boundp var) (symbol-value var))))
    (pcase head
      ('boolean '(:type toggle))
      ((or 'integer 'natnum) (list :type 'number :step 1 :min (and (eq head 'natnum) 0)))
      ((or 'number 'float) (list :type 'number :step (if (or (eq head 'float) (floatp value)) 0.1 1)))
      ((or 'string 'regexp 'file) (if (stringp value) '(:type text) '(:type lisp)))
      ('directory (if (stringp value) '(:type directory) '(:type lisp)))
      ((or 'choice 'radio)
       (let ((choices (my/settings--const-choices (cdr-safe type))))
         (if choices (list :type 'choice :choices choices) '(:type lisp))))
      ;; not loaded yet, so no type: a mode is a switch
      ('nil (if (and (string-suffix-p "-mode" (symbol-name var)) (memq value '(nil t)))
                '(:type toggle)
              '(:type lisp)))
      (_ '(:type lisp)))))

(defun my/settings--hook-p (var)
  (or (eq (get var 'custom-type) 'hook)
      (string-match-p "-\\(hook\\|functions\\)\\'" (symbol-name var))))

;;; remembering changes
;; ---------------------------------------------------------------------

(defvar my/settings--emacs-saved nil
  "Emacs options changed from the page: ((VAR . VALUE) ...).")

(defun my/settings--option-id (var) (intern (format "emacs:%s" var)))

(defun my/settings--set-option (var value)
  "Set VAR to VALUE the way Customize would (running its :set)."
  ;; what it belongs to, so a mode's switch turns the mode on (as Customize does)
  (ignore-errors (custom-load-symbol var))
  (if (boundp var)
      (customize-set-variable var value)
    ;; not loaded yet: its defcustom will keep this value
    (put var 'saved-value (list (custom-quote value)))
    (set-default var value))
  (setf (alist-get var my/settings--emacs-saved) value))

(defun my/settings--reassert (&rest _)
  "After something loads: put back options it set over a choice made here."
  (pcase-dolist (`(,var . ,value) my/settings--emacs-saved)
    (when (and (boundp var) (not (equal (default-value var) value)))
      (ignore-errors (customize-set-variable var value)))))

(add-hook 'after-load-functions #'my/settings--reassert)

;;; pinning
;; ---------------------------------------------------------------------

(defun my/settings--pins ()
  (cdr (assq 'pinned (my/settings--saved))))

(defun my/settings--toggle-pin (var)
  (let* ((pins (my/settings--pins))
         (pins (if (memq var pins) (delq var (copy-sequence pins)) (append pins (list var)))))
    (my/settings--write (cons (cons 'pinned pins)
                              (assq-delete-all 'pinned (copy-alist (my/settings--saved)))))
    (message (if (memq var pins) "Pinned %s to Settings" "Unpinned %s") var)))

;;; as settings
;; ---------------------------------------------------------------------

(defun my/settings--option-setting (var section)
  "Emacs option VAR as a setting under SECTION."
  (append
   (list :id (my/settings--option-id var)
         :section section
         :title (symbol-name var)
         :var var
         :default (my/settings--standard var)
         :doc (lambda ()
                (concat (my/settings--option-home var)
                        (if (memq var (my/settings--pins)) " · pinned" "")
                        " · " (my/settings--option-doc var)))
         :set (lambda (value) (my/settings--set-option var value))
         :pin (lambda () (my/settings--toggle-pin var)))
   (my/settings--option-type var)))

(defun my/settings--find-option (id)
  "The setting for ID when it names an Emacs option (emacs:VAR)."
  (let ((name (symbol-name id)))
    (when (string-prefix-p "emacs:" name)
      (my/settings--option-setting (intern (substring name 6)) "Your Emacs options"))))

(add-hook 'my/settings-find-functions #'my/settings--find-option)

(defun my/settings--page-vars ()
  "Variables the page's own settings already cover."
  (delq nil (mapcar (lambda (s) (plist-get s :var)) my/settings)))

(defun my/settings--all-in (words text &optional also)
  "Non-nil if every one of WORDS is in TEXT (or ALSO).
A plain loop: this runs thousands of times a keystroke."
  (let ((ok t))
    (while (and ok words)
      (unless (or (string-search (car words) text) (and also (string-search (car words) also)))
        (setq ok nil))
      (setq words (cdr words)))
    ok))

(defun my/settings--score (name doc words)
  "How well NAME (and DOC) match WORDS: 0 when they don't."
  (cond ((my/settings--all-in words name)
         (+ 2 (if (string-prefix-p (car words) name) 1 0)))
        ((my/settings--all-in words name doc) 1)
        (t 0)))

(defun my/settings--option-results (filter)
  "Emacs options for the page: matches for FILTER, or pinned and changed ones."
  (if (null filter)
      (let ((vars (delete-dups (append (my/settings--pins)
                                       (mapcar #'car my/settings--emacs-saved)))))
        (mapcar (lambda (var) (my/settings--option-setting var "Your Emacs options")) vars))
    (let* ((words (my/settings--words filter))
           (skip (my/settings--page-vars))
           (hooks (seq-some (lambda (w) (string-search "hook" w)) words))
           (scored '()))
      (when (>= (length filter) 2)
        (my/settings--all-options)
        (pcase-dolist (`(,var ,name ,doc ,hook) my/settings--option-index)
          (unless (or (and hook (not hooks)) (memq var skip))
            (let ((score (my/settings--score name doc words)))
              (when (> score 0) (push (cons score var) scored)))))
        (mapcar (lambda (entry) (my/settings--option-setting (cdr entry) "Emacs options"))
                (seq-take (sort scored (lambda (a b)
                                         (if (= (car a) (car b))
                                             (< (length (symbol-name (cdr a))) (length (symbol-name (cdr b))))
                                           (> (car a) (car b)))))
                          my/settings-option-limit))))))

;;; commands
;; ---------------------------------------------------------------------

(defun my/settings--command-keys (command)
  "The key COMMAND is on, as text (SPC for the leader), or \"\"."
  (let ((key (ignore-errors (where-is-internal command nil t))))
    (if (and key (not (memq (aref key 0) '(menu-bar tool-bar tab-bar mode-line header-line))))
        (string-replace "<leader>" "SPC" (key-description key))
      "")))

(defun my/settings--command-doc (command)
  (let ((doc (ignore-errors (documentation command t))))
    (if (stringp doc) (car (split-string doc "\n")) "")))

(defvar my/settings--commands nil "Commands worth listing, built once per set of packages.")
(defvar my/settings--commands-features 0)

(defun my/settings--all-commands ()
  (unless (= (length features) my/settings--commands-features)
    (let (found)
      (mapatoms (lambda (s)
                  (when (and (commandp s) (symbolp s)
                             (not (get s 'byte-obsolete-info)))
                    (let ((name (symbol-name s)))
                      (unless (string-search "--" name) (push (cons name s) found))))))
      (setq my/settings--commands found
            my/settings--commands-features (length features))))
  my/settings--commands)

(defun my/settings--command-results (filter)
  "Commands matching FILTER, the ones on a key first."
  (when (and filter (>= (length filter) 3))
    (let ((words (my/settings--words filter)) found)
      (pcase-dolist (`(,name . ,command) (my/settings--all-commands))
        (when (my/settings--all-in words name)
          (push command found)))
      ;; keys are slow to look up: only for the likeliest few
      (setq found (seq-take (sort found (lambda (a b) (< (length (symbol-name a)) (length (symbol-name b)))))
                            (* 4 my/settings-command-limit)))
      (let* ((ranked (mapcar (lambda (c) (list c (my/settings--command-keys c))) found))
             (ranked (sort ranked (lambda (a b)
                                    (let ((ka (not (string-empty-p (nth 1 a))))
                                          (kb (not (string-empty-p (nth 1 b)))))
                                      (if (eq ka kb)
                                          (< (length (symbol-name (car a))) (length (symbol-name (car b))))
                                        ka))))))
        (mapcar (lambda (entry)
                  (let ((command (car entry)) (keys (nth 1 entry)))
                    (list :id (intern (format "command:%s" command))
                          :section "Commands"
                          :title (symbol-name command)
                          :type 'action
                          :label (if (string-empty-p keys) "Run" keys)
                          :doc (concat (if (string-empty-p keys) "not on a key" (concat "on " keys))
                                       " · " (my/settings--command-doc command))
                          :action (lambda () (call-interactively command)))))
                (seq-take ranked my/settings-command-limit))))))

(add-hook 'my/settings-sources #'my/settings--option-results t)
(add-hook 'my/settings-sources #'my/settings--command-results t)

(my/defsection "Emacs options"
  :doc "Every option Emacs and its packages have (what M-x customize shows). p pins one to the page.")
(my/defsection "Your Emacs options"
  :doc "Emacs options you've pinned (p) or changed here.")
(my/defsection "Commands"
  :doc "Commands with that in their name, and the keys they're on. RET runs one.")

;; changed options come back at startup through `my/settings-apply-saved';
;; remember which they are, for `my/settings--reassert'
(dolist (entry (my/settings--saved))
  (let ((name (symbol-name (car entry))))
    (when (string-prefix-p "emacs:" name)
      (push (cons (intern (substring name 6)) (cdr entry)) my/settings--emacs-saved))))

(provide 'settings-emacs)

;;; settings-emacs.el ends here
