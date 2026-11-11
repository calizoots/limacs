;;; tests/test-settings.el  -*- lexical-binding: t; -*-

;; the Settings page: defaults, saving, applying, stepping

(require 'tabs)
(require 'settings-list)

(defvar my-test-number 10)
(defvar my-test-flag nil)
(defvar my-test-float 0.2)

(defmacro my-test-with-settings (&rest body)
  "BODY with an empty settings file and a scratch setting registered."
  `(let* ((my/settings-file (make-temp-file "settings" nil ".eld"))
          (my/settings (copy-sequence my/settings))
          (my-test-number 10)
          (my-test-flag nil))
     (delete-file my/settings-file)
     (unwind-protect
         (progn
           (my/defsetting 'test-number :section "Test" :title "A number" :type 'number
                          :min 0 :max 20 :step 5 :var 'my-test-number)
           (my/defsetting 'test-flag :section "Test" :title "A flag" :type 'toggle :var 'my-test-flag)
           ,@body)
       (ignore-errors (delete-file my/settings-file)))))

(ert-deftest settings/defaults-are-what-it-started-with ()
  (my-test-with-settings
   (should (equal (plist-get (my/settings--find 'test-number) :default) 10))
   (should (equal (plist-get (my/settings--find 'test-flag) :default) nil))))

(ert-deftest settings/only-changes-are-saved ()
  (my-test-with-settings
   (my/settings-set 'test-flag t)
   (should (eq my-test-flag t))
   (should (equal (my/settings--saved) '((test-flag . t))))
   ;; back to the default: forgotten
   (my/settings-set 'test-flag nil)
   (should (equal (my/settings--saved) nil))))

(ert-deftest settings/saved-values-come-back ()
  (my-test-with-settings
   (my/settings-set 'test-number 15)
   (setq my-test-number 10)
   (my/settings-apply-saved)
   (should (= my-test-number 15))))

(ert-deftest settings/numbers-step-and-stay-in-range ()
  (my-test-with-settings
   (my/settings-step 'test-number 1)
   (should (= my-test-number 15))
   (my/settings-step 'test-number 1)
   (my/settings-step 'test-number 1)
   (should (= my-test-number 20))
   (dotimes (_ 10) (my/settings-step 'test-number -1))
   (should (= my-test-number 0))))

(ert-deftest settings/float-steps-stay-tidy ()
  (my-test-with-settings
   (setq my-test-float 0.2)
   (my/defsetting 'test-float :section "Test" :title "F" :type 'number :min 0.0 :max 1.0 :step 0.05
                  :var 'my-test-float)
   (dotimes (_ 3) (my/settings-step 'test-float 1))
   (should (equal my-test-float 0.35))))

(ert-deftest settings/choices-show-labels ()
  (let ((s '(:type choice :choices (("Automatic" . nil) ("podman" . "podman")))))
    (should (equal (my/settings--label s nil) "Automatic"))
    (should (equal (my/settings--label s "podman") "podman"))))

(ert-deftest settings/the-page-draws-every-section ()
  (with-temp-buffer
    (my/settings-mode)
    (my/settings--render)
    (dolist (section '("APPEARANCE" "EDITOR" "SOURCE CONTROL" "MUSIC"))
      (should (string-match-p section (buffer-string))))
    ;; the filter narrows it down
    (my/settings-filter "volume")
    (should (string-match-p "Volume step" (buffer-string)))
    (should-not (string-match-p "Font size" (buffer-string)))))

(ert-deftest settings/waits-for-a-package-to-load ()
  (my-test-with-settings
   (defvar my-test-late nil)
   (my/defsetting 'test-late :section "Test" :title "Late" :type 'number :var 'my-test-late
                  :after 'my-test-late-feature :default 1)
   (my/settings-set 'test-late 7)
   ;; shows the chosen value already
   (should (= (my/settings--get (my/settings--find 'test-late)) 7))
   ;; the package loads and sets its own value; ours wins
   (setq my-test-late 1)
   (provide 'my-test-late-feature)
   (should (= my-test-late 7))))

(ert-deftest settings/short-choices-cycle ()
  (my-test-with-settings
   (defvar my-test-style 'a)
   (my/defsetting 'test-style :section "Test" :title "Style" :type 'choice :var 'my-test-style
                  :choices '(("A" . a) ("B" . b) ("C" . c)))
   (should (my/settings--segmented-p (my/settings--find 'test-style)))
   (my/settings-step 'test-style 1)
   (should (eq my-test-style 'b))
   (my/settings-step 'test-style -1)
   (my/settings-step 'test-style -1)
   (should (eq my-test-style 'c))))

(ert-deftest settings/sections-show-their-preview ()
  (my-test-with-settings
   (my/defsection "Test" :preview (lambda () "PREVIEW-TEXT") :doc "About the test section")
   (with-temp-buffer
     (my/settings-mode)
     (my/settings--render)
     (should (string-match-p "PREVIEW-TEXT" (buffer-string)))
     (should (string-match-p "About the test section" (buffer-string)))
     (should (member "Test" (my/settings--sections-shown)))
     ;; jumping there lands on its first setting
     (goto-char (point-min))
     (my/settings-goto-section "Test")
     (should (equal (get-text-property (point) 'my/settings-in) "Test")))))

(ert-deftest settings/buttons-run ()
  (my-test-with-settings
   (let ((pressed nil))
     (my/defsetting 'test-button :section "Test" :title "Do it" :type 'action
                    :label "Go" :action (lambda () (setq pressed t)))
     (my/settings-run 'test-button)
     (should pressed)
     ;; buttons have nothing to save
     (should-not (assq 'test-button (my/settings--saved))))))

(ert-deftest settings/drive-partitions-read-from-lsblk ()
  (require 'my-drives)
  (let ((row (my/drive--lsblk-line "PATH=\"/dev/sda2\" SIZE=\"931G\" LABEL=\"\" FSTYPE=\"\" PARTUUID=\"f2e1\"")))
    (should (equal (plist-get row :path) "/dev/sda2"))
    (should (equal (plist-get row :fstype) ""))
    (should (equal (plist-get row :partuuid) "f2e1")))
  (let ((my/drives (list (list :name "x" :device "/dev/a" :how 'udisks))))
    (my/drive-set "x" :device "/dev/b")
    (should (equal (plist-get (my/drive-named "x") :device) "/dev/b"))
    ;; a drive that isn't plugged in still shows as a choice
    (cl-letf (((symbol-function 'my/drive-partitions) (lambda () nil)))
      (should (rassoc "/dev/b" (my/drive-device-choices "/dev/b"))))))

;;; Emacs's own options and commands

(defcustom my-test-opt-flag nil "A test switch." :type 'boolean :group 'emacs)
(defcustom my-test-opt-size 3 "A test size." :type 'integer :group 'emacs)
(defcustom my-test-opt-style 'round "A test style."
  :type '(choice (const :tag "Round" round) (const :tag "Square" square)) :group 'emacs)
(defcustom my-test-opt-list '(a b) "A test list." :type '(repeat symbol) :group 'emacs)
(defun my-test-opt-command () "Do the test thing." (interactive) 'done)

(ert-deftest settings/emacs-options-get-the-right-control ()
  (should (eq (plist-get (my/settings--option-type 'my-test-opt-flag) :type) 'toggle))
  (should (eq (plist-get (my/settings--option-type 'my-test-opt-size) :type) 'number))
  (let ((style (my/settings--option-type 'my-test-opt-style)))
    (should (eq (plist-get style :type) 'choice))
    (should (equal (plist-get style :choices) '(("Round" . round) ("Square" . square)))))
  (should (eq (plist-get (my/settings--option-type 'my-test-opt-list) :type) 'lisp)))

(ert-deftest settings/search-finds-emacs-options ()
  (let ((found (mapcar (lambda (s) (plist-get s :var)) (my/settings--option-results "my-test-opt"))))
    (should (memq 'my-test-opt-flag found))
    (should (memq 'my-test-opt-size found)))
  ;; every word has to match, in the name or the docs
  (should (equal (mapcar (lambda (s) (plist-get s :var)) (my/settings--option-results "my-test-opt switch"))
                 '(my-test-opt-flag))))

(ert-deftest settings/emacs-options-are-remembered ()
  (my-test-with-settings
   (let ((my/settings--emacs-saved nil))
     (my/settings-set 'emacs:my-test-opt-size 7)
     (should (= my-test-opt-size 7))
     (should (equal (cdr (assq 'emacs:my-test-opt-size (my/settings--saved))) 7))
     ;; found again at startup, though the page doesn't define it
     (setq my-test-opt-size 3)
     (my/settings-apply-saved)
     (should (= my-test-opt-size 7))
     ;; and listed without searching
     (should (memq 'my-test-opt-size (mapcar (lambda (s) (plist-get s :var)) (my/settings--option-results nil))))
     (my/settings-set 'emacs:my-test-opt-size 3)
     (should-not (assq 'emacs:my-test-opt-size (my/settings--saved))))))

(ert-deftest settings/an-option-set-before-its-package-loads ()
  (my-test-with-settings
   (let ((my/settings--emacs-saved nil))
     (makunbound 'my-test-late-opt)
     (my/settings-set 'emacs:my-test-late-opt 42)
     (eval '(defcustom my-test-late-opt 1 "Late." :type 'integer :group 'emacs) t)
     (should (= my-test-late-opt 42)))))

(ert-deftest settings/pinning ()
  (my-test-with-settings
   (my/settings--toggle-pin 'my-test-opt-flag)
   (should (memq 'my-test-opt-flag (my/settings--pins)))
   (should (memq 'my-test-opt-flag (mapcar (lambda (s) (plist-get s :var)) (my/settings--option-results nil))))
   (my/settings--toggle-pin 'my-test-opt-flag)
   (should-not (my/settings--pins))))

(ert-deftest settings/search-finds-commands ()
  (let ((found (my/settings--command-results "my-test-opt-com")))
    (should (equal (plist-get (car found) :title) "my-test-opt-command"))
    (should (eq (funcall (plist-get (car found) :action)) 'done))))

(ert-deftest settings/search-shows-all-three ()
  (with-temp-buffer
    (my/settings-mode)
    (my/settings-filter "my-test-opt")
    (should (string-match-p "EMACS OPTIONS" (buffer-string)))
    (should (string-match-p "COMMANDS" (buffer-string)))
    (my/settings-filter "zzqqxx-nothing")
    (should (string-match-p "Nothing matches" (buffer-string)))))

;;; test-settings.el ends here
