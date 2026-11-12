;;; tests/test-session.el  -*- lexical-binding: t; -*-

;; a whole session saved and loaded again: tabs, panels, moved panels

(require 'my-session)
(require 'activity-bar)
(require 'projects)
(require 'my-git)
(require 'splash)

(defmacro my-test-with-claude-stub (root &rest body)
  "BODY with a pretend Claude terminal for ROOT (nothing really starts)."
  (declare (indent 1))
  `(let ((claude (get-buffer-create "*claude-code[test]*")))
     (cl-letf (((symbol-function 'my/claude-root-of)
                (lambda (b) (and (eq b claude) ,root)))
               ((symbol-function 'my/claude-session-buffer)
                (lambda (_) (get-buffer-create "*claude-code[test]*"))))
       (unwind-protect (progn ,@body)
         (when (buffer-live-p claude) (kill-buffer claude))))))

(ert-deftest session/new-kinds-of-buffer-are-described-and-come-back ()
  (my-test-with-repo root
    (my-test-with-claude-stub root
      (let ((git (my/git--buffer root)))
        (unwind-protect
            (progn
              (should (equal (my/session--describe git) (list 'git root)))
              (kill-buffer git)
              (setq git (my/session--recreate (list 'git root)))
              (should (eq (buffer-local-value 'major-mode git) 'my/git-mode))
              (should (equal (buffer-local-value 'my/git--root git) root))
              ;; Claude, and only when sessions should start it again
              (should (equal (my/session--describe claude) (list 'claude root)))
              (should (eq (my/session--recreate (list 'claude root)) claude))
              (let ((my/session-restart-claude nil))
                (should-not (my/session--recreate (list 'claude root))))
              (should (equal (my/session--describe (my/splash-buffer)) '(welcome))))
          (kill-buffer git))))))

(ert-deftest session/panels-keep-what-they-are ()
  ;; a terminal panel's marker survives a save, so it comes back as one
  (save-window-excursion
    (my-test-plain-windows)
    (let ((window (display-buffer-in-side-window (get-buffer-create "*scratch*")
                                                 '((side . bottom) (slot . 2)))))
      (set-window-parameter window 'my-activity-terminal t)
      (let ((state (window-state-get (frame-root-window) 'writable)))
        (my-test-plain-windows)
        (window-state-put state (frame-root-window) 'safe)
        (should (seq-find (lambda (w) (window-parameter w 'my-activity-terminal))
                          (window-list nil 'nomini)))))))

(ert-deftest session/source-control-and-a-moved-claude-tab-come-back ()
  (my-test-with-repo root
    (my-test-with-claude-stub root
      (let* ((my/session-directory (file-name-as-directory
                                    (expand-file-name "round-trip" my-test-sandbox)))
             (file (my-test-write root "a.txt" "hello\n"))
             (tab-bar-new-tab-choice "*scratch*"))
        ;; no save-window-excursion: putting back a layout from before
        ;; tabs came and went leaves a stray side window
        (unwind-protect
            (progn
              (tab-bar-mode 1)
              (my-test-plain-windows)
              ;; tab 1: a file, Source Control beside it
              (my/project-set-current (my/project-create root))
              (find-file file)
              (let ((window (display-buffer-in-side-window (my/git--buffer root)
                                                           '((side . left) (slot . 0)))))
                (set-window-parameter window 'my-activity-git t))
              ;; Claude, moved to a tab of its own
              (my/panel-to-tab (display-buffer-in-side-window claude '((side . right))))
              (tab-bar-select-tab 1)
              (my/session-save "round")
              ;; everything goes
              (tab-bar-close-other-tabs)
              (delete-other-windows)
              (switch-to-buffer "*scratch*")
              (kill-buffer (get-file-buffer file))
              (kill-buffer (my/git--buffer root))
              (with-current-buffer claude (setq my/panel--kind nil my/panel--home nil))
              ;; and comes back
              (my/session-load "round")
              (should (= (length (funcall tab-bar-tabs-function)) 2))
              (should (equal (my/project-root) root))
              (should (get-buffer-window (get-file-buffer file)))
              (let ((panel (seq-find (lambda (w) (window-parameter w 'my-activity-git))
                                     (window-list nil 'nomini))))
                (should panel)
                (should (eq (my/panel-kind panel) 'git)))
              (tab-bar-select-tab 2)
              (should (alist-get 'my/panel-tab (cdr (tab-bar--current-tab))))
              (should (eq (buffer-local-value 'my/panel--kind claude) 'claude))
              (let ((window (get-buffer-window claude)))
                (should window)
                (should (my/panel--moved-p window))
                ;; and ⤡ still finds the tab it came from
                (my/panel-back window))
              (should (= (length (funcall tab-bar-tabs-function)) 1))
              (should (eq (my/panel-kind (get-buffer-window claude)) 'claude)))
          (my-test-plain-windows)
          (when (get-file-buffer file) (kill-buffer (get-file-buffer file))))))))

(ert-deftest session/files-off-screen-come-back-quietly-where-you-were ()
  (my-test-with-dir dir
    (let* ((shown (my-test-write dir "shown.txt" "one\n"))
           (hidden (my-test-write dir "hidden.txt" "line one\nline two\nline three\n"))
           (started nil))
      (unwind-protect
          (save-window-excursion
            (my-test-plain-windows)
            (find-file shown)
            (with-current-buffer (find-file-noselect hidden) (goto-char 12))
            ;; only the one off screen is kept, with where you were
            (let ((saved (my/session--files-save)))
              (should (equal (assoc hidden saved) (cons hidden 12)))
              (should-not (assoc shown saved))
              (kill-buffer (get-file-buffer hidden))
              ;; it opens again when Emacs is idle; its server waits
              (cl-letf (((symbol-function 'run-with-idle-timer) (lambda (&rest _) 'timer))
                        ((symbol-function 'lsp) (lambda () (setq started (current-buffer)))))
                (advice-add 'lsp :around #'my/session--quiet-lsp)
                (unwind-protect
                    (progn
                      (my/session--files-restore saved)
                      (should-not (get-file-buffer hidden))   ; not yet
                      (let ((text-mode-hook (list (lambda () (lsp)))))
                        (my/session--open-some))
                      (let ((buffer (get-file-buffer hidden)))
                        (should buffer)
                        (should (= (with-current-buffer buffer (point)) 12))
                        (should-not started)
                        (should (buffer-local-value 'my/session--lsp-later buffer))
                        ;; shown: now it starts
                        (switch-to-buffer buffer)
                        (my/session--lsp-when-shown nil)
                        (should (eq started buffer))))
                  (advice-remove 'lsp #'my/session--quiet-lsp)))))
        (dolist (file (list shown hidden))
          (when (get-file-buffer file) (kill-buffer (get-file-buffer file))))))))

(ert-deftest session/autosave-writes-only-what-changed ()
  (let* ((my/session-directory (file-name-as-directory (expand-file-name "autosave" my-test-sandbox)))
         (my/session--active t)
         (my/session--rotated t)
         (my/session--last-written nil)
         (writes 0)
         (data '(:tabs ((:project "/x/")) :saved 1)))
    (cl-letf (((symbol-function 'my/session--data) (lambda () (copy-tree data)))
              ((symbol-function 'my/session--write)
               (lambda (name d) (cl-incf writes)
                 (make-directory my/session-directory t)
                 (with-temp-file (my/session--file name) (prin1 d (current-buffer))))))
      (my/session-autosave)
      (setq data (plist-put data :saved 2))     ; only the time moved
      (my/session-autosave)
      (should (= writes 1))
      (setq data (plist-put data :tabs '((:project "/y/"))))
      (my/session-autosave)
      (should (= writes 2)))))

;;; test-session.el ends here
