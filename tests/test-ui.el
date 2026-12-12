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

(ert-deftest ui/c-o-leaves-the-welcome-page-for-where-you-were-and-c-i-comes-back ()
  (let ((file (make-temp-file "jump" nil ".txt" "one\ntwo\nthree\n"))
        (evil--jumps-window-jumps (make-hash-table)))
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (find-file file)
          (goto-char 5)
          (my/splash-show)
          (should (equal (buffer-name (window-buffer)) my/splash-buffer))
          (evil-jump-backward)
          (should (equal (buffer-file-name (window-buffer)) file))
          (should (= (window-point) 5))
          (evil-jump-forward)
          (should (equal (buffer-name (window-buffer)) my/splash-buffer)))
      (when-let ((b (find-buffer-visiting file))) (kill-buffer b))
      (delete-file file))))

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

(defmacro my-test-with-tree-and-code (&rest body)
  "BODY in a tab with a tree-like sidebar window and one code window."
  `(save-window-excursion
     (my-test-plain-windows)
     (let ((tree (split-window (selected-window) 30 'left)))
       (set-window-parameter tree 'my-activity-git t) ; counts as the sidebar
       ,@body)))

(ert-deftest ui/right-panels-take-turns-past-the-window-limit ()
  ;; tree | code | Claude is 3: AirPods takes Claude's place, and back
  (let ((claude (get-buffer-create "*claude-code[proj]*"))
        (airpods (get-buffer-create " *test airpods*"))
        (this-command 'my/activity-click)
        (my/panel-max-windows 3))
    (unwind-protect
        (my-test-with-tree-and-code
         (display-buffer-in-side-window claude '((side . right) (slot . 0)))
         (should (= (length (my/panel--counted-windows)) 3))
         (display-buffer-in-side-window airpods '((side . right) (slot . 1)))
         (should (get-buffer-window airpods))
         (should-not (get-buffer-window claude))
         (display-buffer-in-side-window claude '((side . right) (slot . 0)))
         (should (get-buffer-window claude))
         (should-not (get-buffer-window airpods))
         (should (window-live-p tree))
         (should (= (length (my/panel--counted-windows)) 3))
         ;; a higher limit: both fit
         (let ((my/panel-max-windows 4))
           (display-buffer-in-side-window airpods '((side . right) (slot . 1)))
           (should (get-buffer-window airpods))
           (should (get-buffer-window claude))))
      (kill-buffer claude)
      (kill-buffer airpods))))

(ert-deftest ui/the-window-limit-asks-before-closing-code-and-never-closes-the-tree ()
  (let ((panel (get-buffer-create " *test panel*"))
        (this-command 'my/activity-click)
        (my/panel-max-windows 3))
    (unwind-protect
        (my-test-with-tree-and-code
         (let ((other (split-window (selected-window) nil 'right)))
           ;; tree | code | code: no panel to swap; "no" keeps both code windows
           (display-buffer-in-side-window panel '((side . right)))
           (should (window-live-p other))
           (should (window-live-p tree))
           (delete-window (get-buffer-window panel))
           ;; "yes" closes the other code window, not this one, not the tree
           (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
             (display-buffer-in-side-window panel '((side . right))))
           (should-not (window-live-p other))
           (should (window-live-p tree))
           (should (get-buffer-window panel))))
      (kill-buffer panel))))

(ert-deftest ui/the-window-limit-leaves-sessions-and-timers-alone ()
  (let ((a (get-buffer-create " *test a*"))
        (b (get-buffer-create " *test b*"))
        (my/panel-max-windows 3))
    (unwind-protect
        (my-test-with-tree-and-code
         (display-buffer-in-side-window a '((side . right) (slot . 0)))
         (let ((this-command nil))              ; a timer
           (display-buffer-in-side-window b '((side . right) (slot . 1))))
         (should (and (get-buffer-window a) (get-buffer-window b)))
         (delete-window (get-buffer-window b))
         (let ((this-command 'my/session-load) (my/panel-room-off t))
           (display-buffer-in-side-window b '((side . right) (slot . 1))))
         (should (and (get-buffer-window a) (get-buffer-window b))))
      (kill-buffer a)
      (kill-buffer b))))

(ert-deftest ui/the-terminal-takes-claudes-place-until-claude-is-opened-again ()
  (let* ((claude (get-buffer-create "*claude-code[proj]*"))
        (term (get-buffer-create " *test terminal*"))
        (show-claude (lambda () (display-buffer-in-side-window claude '((side . right))))))
    (unwind-protect
        (save-window-excursion
          (my-test-plain-windows)
          (cl-letf (((symbol-function 'my/activity--terminal-in-p)
                     (lambda (b _) (eq b term))))
            (funcall show-claude)
            (my/activity-terminal)                     ; Claude goes
            (should (my/activity-terminal-p))
            (should-not (my/activity-claude-p))
            (funcall show-claude)                      ; forced back: both stay
            (should (my/activity-terminal-p))
            (should (my/activity-claude-p))
            (my/activity-terminal)                     ; terminal closed: normal again
            (my/activity-terminal)
            (should-not (my/activity-claude-p))
            (my/activity-terminal)
            (funcall show-claude)
            (let ((my/terminal-replaces-claude nil))  ; turned off
              (my/activity-terminal)
              (should (my/activity-claude-p)))))
      (kill-buffer claude)
      (kill-buffer term))))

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
  (let* ((my/menu-titles nil)
         (map (my/menu "T" '(("One" ignore) "--" nil ("Sub" :sub (("Two" ignore))))))
         (items (cdr map)))
    ;; three entries (nil skipped)
    (should (= (length (seq-filter #'consp items)) 3))))

(ert-deftest ui/menu-title-is-a-lowercase-first-line-and-one-divider ()
  (cl-flet ((labels (map) (mapcar (lambda (entry) (nth 2 entry)) (seq-filter #'consp (cdr map)))))
    (let ((my/menu-titles t))
      ;; never the keymap's prompt: GTK draws two dividers under that
      (should-not (keymap-prompt (my/menu "Activity bar" '(("One" ignore)))))
      (should (equal (labels (my/menu "Activity bar" '(("One" ignore))))
                     '("activity bar" "--" "One")))
      ;; the name can't be clicked
      (should (equal (plist-get (nthcdr 4 (cadr (my/menu "Tabs" '(("One" ignore))))) :enable) nil))
      (should (memq :enable (nthcdr 4 (cadr (my/menu "Tabs" '(("One" ignore)))))))
      ;; no name: nothing above the first item
      (should (equal (labels (my/menu "" '(("One" ignore)))) '("One")))
      ;; submenus have no name line
      (should (equal (labels (nth 3 (cadr (my/menu "" '(("Sub" :sub (("Two" ignore)))))))) '("Two"))))
    (let ((my/menu-titles nil))
      (should (equal (labels (my/menu "Tabs" '(("One" ignore)))) '("One"))))))

(ert-deftest ui/menus-have-no-key-column-unless-asked ()
  (let* ((my/menu-titles nil)
         (ran nil)
         (cmd (defalias 'my-test-menu-cmd (lambda () (interactive) (setq ran this-command)))))
    (ignore cmd)
    (let* ((my/menu-keys nil)
           (entry (cdr (cadr (my/menu "T" '(("Go" my-test-menu-cmd :keys "g" :enable t)))))))
      ;; no :keys, and not the bare name (Emacs would look its key up)
      (should-not (memq :keys entry))
      (should (memq :enable entry))
      (should-not (symbolp (nth 2 entry)))
      (call-interactively (nth 2 entry))
      (should (eq ran 'my-test-menu-cmd)))
    (let* ((my/menu-keys t)
           (entry (cdr (cadr (my/menu "T" '(("Go" my-test-menu-cmd :keys "g")))))))
      (should (equal (plist-get (nthcdr 3 entry) :keys) "g"))
      (should (eq (nth 2 entry) 'my-test-menu-cmd)))
    (fmakunbound 'my-test-menu-cmd)))

(ert-deftest ui/left-click-on-the-status-bar-closes-right-click-doesnt ()
  (require 'modeline)
  (should (eq (key-binding [mode-line mouse-1]) #'mouse-delete-window))
  (should (eq (key-binding [mode-line mouse-3]) #'ignore))
  ;; dragging the status bar still resizes
  (should (eq (key-binding [mode-line down-mouse-1]) #'mouse-drag-mode-line)))

(ert-deftest ui/colour-mix ()
  (should (equal (my/tab--mix "#ffffff" "#000000" 1.0) "#ffffff"))
  (should (equal (my/tab--mix "#ffffff" "#000000" 0.0) "#000000"))
  (should (equal (my/tab--mix "#ffffff" "#000000" 0.5) "#7f7f7f")))

;;; test-ui.el ends here
