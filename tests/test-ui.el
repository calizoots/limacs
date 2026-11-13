;;; tests/test-ui.el  -*- lexical-binding: t; -*-

;; the Welcome page, scratch buffers, menus and colours

(require 'tabs)
(require 'activity-bar)   ; knows what counts as the sidebar
(require 'splash)
(require 'buffers)

(ert-deftest ui/fit-keeps-the-end-of-a-path ()
  (should (equal (my/splash--fit "short" 10) "short"))
  (should (equal (my/splash--fit "/a/very/long/path/name" 10) "…path/name")))

(ert-deftest ui/closing-the-last-code-window-shows-welcome ()
  ;; a sidebar (like the tree) and one code window
  (save-window-excursion
    (delete-other-windows)
    (let* ((code (selected-window))
           (tree (split-window code 20 'left)))
      (set-window-parameter tree 'my-activity-git t)   ; counts as the sidebar
      (switch-to-buffer (get-buffer-create "code.rs"))
      (delete-window code)
      (should (window-live-p code))                     ; it stayed
      (should (equal (buffer-name (window-buffer code)) "*Welcome*"))
      ;; deleting the Welcome page itself is refused, so :q moves on to the tab
      (should-error (delete-window code))
      (set-window-parameter tree 'my-activity-git nil)
      (kill-buffer "code.rs"))))

(ert-deftest ui/claude-is-a-panel-with-a-title-bar ()
  ;; a Claude Code terminal gets the panel title, ⤢ and ✕, and no mode line
  (save-window-excursion
    (my-test-plain-windows)
    (let* ((buffer (get-buffer-create "*claude-code[proj]*"))
           (window (display-buffer-in-side-window buffer '((side . right)))))
      (unwind-protect
          (progn
            (should (eq (my/panel-kind window) 'claude))
            (should (memq window (my/activity-claude-p)))
            (my/panel-decorate)
            (should (eq (window-parameter window 'mode-line-format) 'none))
            (let ((header (apply #'concat (seq-filter #'stringp (window-parameter window 'header-line-format)))))
              (should (string-match-p "CLAUDE CODE" header))
              (should (seq-some (lambda (i) (equal (get-text-property i 'help-echo header) "Close"))
                                (number-sequence 0 (1- (length header)))))))
        (kill-buffer buffer)))
    (should-not (my/activity-claude-p))))

(ert-deftest ui/claude-goes-to-its-own-tab-and-comes-back ()
  ;; in its own tab it offers ⤡, and ⤡ docks it back on the right
  (let ((buffer (get-buffer-create "*claude-code[proj]*"))
        (tabs (length (funcall tab-bar-tabs-function))))
    (cl-letf (((symbol-function 'claude-code-ide--display-buffer-in-side-window)
               (lambda (b) (display-buffer-in-side-window b '((side . right))))))
      (unwind-protect
          (save-window-excursion
            (my-test-plain-windows)
            (let ((window (display-buffer-in-side-window buffer '((side . right)))))
              (my/panel-to-tab window)
              (should (= (length (funcall tab-bar-tabs-function)) (1+ tabs)))
              (let ((here (get-buffer-window buffer)))
                (should-not (my/panel-kind here))           ; not a side panel in there
                (should (my/panel--moved-p here))
                (my/panel-decorate)
                (should (seq-some (lambda (part)
                                    (and (stringp part)
                                         (string-match-p "Dock back"
                                                         (or (get-text-property (1- (length part)) 'help-echo part)
                                                             (get-text-property 1 'help-echo part) ""))))
                                  (window-parameter here 'header-line-format)))
                (my/panel-back here))
              (should (= (length (funcall tab-bar-tabs-function)) tabs))
              (let ((back (get-buffer-window buffer)))
                (should (window-parameter back 'window-side))
                (should (eq (my/panel-kind back) 'claude))
                (should-not (buffer-local-value 'my/panel--kind buffer)))))
        (kill-buffer buffer)))))

(ert-deftest ui/the-terminal-icon-never-picks-claude ()
  ;; both run in ghostel in the project's folder; only one is a terminal
  (let ((claude (get-buffer-create "*claude-code[proj]*"))
        (shell (get-buffer-create "*ghostel: proj*")))
    (unwind-protect
        (cl-letf (((symbol-function 'derived-mode-p) (lambda (&rest _) t))
                  ((symbol-function 'process-live-p) (lambda (_) t)))
          (dolist (b (list claude shell))
            (with-current-buffer b (setq default-directory "/tmp/proj/")))
          (should-not (my/activity--terminal-in-p claude "/tmp/proj/"))
          (should (my/activity--terminal-in-p shell "/tmp/proj/")))
      (kill-buffer claude)
      (kill-buffer shell))))

(require 'click-flash)

(ert-deftest ui/a-right-clicked-row-is-selected-while-its-menu-is-open ()
  (with-temp-buffer
    (insert "first song\nsecond song\nthird song\n")
    (let ((during nil))
      (my/click-with-row-selected
       13                                        ; on "second song"
       (lambda ()
         (setq during (seq-find (lambda (o) (eq (overlay-get o 'face) 'my/click-selected))
                                (overlays-in (point-min) (point-max))))
         (should during)
         (should (equal (buffer-substring (overlay-start during) (overlay-end during))
                        "second song\n"))))
      ;; the menu closed: no highlight left
      (should-not (overlay-buffer during)))
    ;; cancelled (C-g, Escape): gone all the same
    (condition-case nil
        (my/click-with-row-selected 1 (lambda () (signal 'quit nil)))
      (quit nil))
    (should-not (seq-find (lambda (o) (eq (overlay-get o 'face) 'my/click-selected))
                          (overlays-in (point-min) (point-max))))))

(ert-deftest ui/music-right-click-selects-left-click-doesnt ()
  (require 'my-music)
  (let ((selected nil))
    (cl-letf (((symbol-function 'my/click-with-row-selected)
               (lambda (_pos fn) (setq selected t) (funcall fn)))
              ((symbol-function 'popup-menu) #'ignore)
              ((symbol-function 'my/music--click-goto) #'ignore)
              ((symbol-function 'my/music--click-seek) #'ignore))
      (my/music-left-click nil)
      (should-not selected)
      (my/music--menu-click nil (lambda () nil))
      (should selected))))

(ert-deftest ui/closing-one-of-two-code-windows-still-closes ()
  (save-window-excursion
    (delete-other-windows)
    (let* ((a (selected-window))
           (b (split-window a nil 'right)))
      (delete-window b)
      (should-not (window-live-p b)))))

(ert-deftest ui/scratch-names ()
  (let ((made nil))
    (unwind-protect
        (progn
          (push (my/scratch-new-in 'text-mode) made)
          (should (equal (buffer-name (car made)) "*scratch: text*"))
          (push (my/scratch-new-in 'text-mode) made)
          (should (equal (buffer-name (car made)) "*scratch: text 2*"))
          (push (my/scratch-new-in 'emacs-lisp-mode) made)
          (should (equal (buffer-name (car made)) "*scratch: emacs-lisp*")))
      (mapc #'kill-buffer made))))

(ert-deftest ui/menu-builds-items-separators-and-submenus ()
  (let* ((map (my/menu "T" '(("One" ignore) "--" nil ("Sub" :sub (("Two" ignore))))))
         (items (cdr map)))
    ;; title, then three entries (nil skipped)
    (should (= (length (seq-filter #'consp items)) 3))))

(ert-deftest ui/colour-mix ()
  (should (equal (my/tab--mix "#ffffff" "#000000" 1.0) "#ffffff"))
  (should (equal (my/tab--mix "#ffffff" "#000000" 0.0) "#000000"))
  (should (equal (my/tab--mix "#ffffff" "#000000" 0.5) "#7f7f7f")))

;;; test-ui.el ends here
