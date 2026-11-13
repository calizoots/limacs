;;; tests/test-claude-follow.el  -*- lexical-binding: t; -*-

;; following Claude's edits: the hook, reading what it did, showing it

(require 'my-claude-follow)
(require 'activity-bar)

(defmacro my-test-with-spool (&rest body)
  "BODY with the spool in the sandbox."
  `(let ((my/claude-follow--spool (file-name-as-directory
                                   (make-temp-file "claude-spool-" t))))
     (unwind-protect (progn (my/claude-follow--write-settings) ,@body)
       (my/claude-follow--cleanup))))

(ert-deftest claude-follow/the-hook-drops-each-edit-whole ()
  (my-test-with-spool
   ;; the settings Claude loads point its hook at the spool
   (let* ((settings (with-temp-buffer
                      (insert-file-contents (my/claude-follow--settings-file))
                      (json-parse-buffer :object-type 'alist :array-type 'list)))
          (entry (car (alist-get 'PostToolUse (alist-get 'hooks settings))))
          (command (alist-get 'command (car (alist-get 'hooks entry)))))
     (should (equal (alist-get 'matcher entry) "Edit|Write|MultiEdit|NotebookEdit|Bash"))
     ;; following off: the hook leaves nothing
     (with-temp-buffer
       (insert "{\"tool_name\":\"Bash\"}")
       (call-process-region (point-min) (point-max) "sh" nil nil nil "-c" command))
     (should-not (directory-files my/claude-follow--spool nil "\\.json\\'"))
     ;; on: run it the way Claude would, the event on its stdin
     (with-temp-file (my/claude-follow--on-file))
     (with-temp-buffer
       (insert "{\"tool_name\":\"Edit\",\"tool_input\":{\"file_path\":\"/x\",\"new_string\":\"hi\"}}")
       (should (zerop (call-process-region (point-min) (point-max) "sh" nil nil nil "-c" command))))
     (let ((files (directory-files my/claude-follow--spool t "\\.json\\'")))
       (should (= (length files) 1))
       (should-not (directory-files my/claude-follow--spool nil "\\.tmp\\'"))
       (should (equal (my/claude-follow--edits (my/claude-follow--read (car files)))
                      '(("/x" "hi"))))
       (should-not (file-exists-p (car files)))))))      ; read once, then gone

(ert-deftest claude-follow/what-each-tool-changed ()
  (should (equal (my/claude-follow--edits
                  '((tool_name . "MultiEdit")
                    (tool_input (file_path . "/a") (edits ((new_string . "one")) ((new_string . "two"))))))
                 '(("/a" "one" "two"))))
  (should (equal (my/claude-follow--edits '((tool_name . "Write") (tool_input (file_path . "/a"))))
                 '(("/a" . diff))))
  (should-not (my/claude-follow--edits '((tool_name . "Edit") (tool_input)))))

(ert-deftest claude-follow/a-shell-command-shows-what-it-changed ()
  ;; sed / a script changed files: git status names them, once each
  (my-test-with-repo dir
    (let ((my/claude-follow--seen (make-hash-table :test #'equal))
          (event (list (cons 'tool_name "Bash") (cons 'cwd dir))))
      (should-not (my/claude-follow--edits event))         ; nothing changed yet
      (my-test-write dir "README.md" "hello\nchanged by sed\n")
      (my-test-write dir "new.txt" "made by a script\n")
      (let ((files (mapcar #'car (my/claude-follow--edits event))))
        (should (member (expand-file-name "README.md" dir) files))
        (should (member (expand-file-name "new.txt" dir) files)))
      ;; shown once: the next command doesn't bring it back unchanged
      (let ((readme (expand-file-name "README.md" dir)))
        (puthash readme (float-time (file-attribute-modification-time (file-attributes readme)))
                 my/claude-follow--seen)
        (should-not (member readme (mapcar #'car (my/claude-follow--edits event))))))))

(ert-deftest claude-follow/finds-what-changed-without-new-text ()
  (with-temp-buffer
    (insert "one\ntwo\nthree\n")
    (let ((old "one\n2\nthree\n"))
      (should (equal (buffer-substring (car (my/claude-follow--diff-region old))
                                       (cdr (my/claude-follow--diff-region old)))
                     "two"))))
  ;; only deleted: the line it came out of
  (with-temp-buffer
    (insert "one\nthree\n")
    (should (equal (my/claude-follow--diff-region "one\ntwo\nthree\n") '(5 . 11))))
  ;; not open before: git's diff of it
  (my-test-with-repo dir
    (let ((file (my-test-write dir "README.md" "hello\nadded\n")))
      (with-current-buffer (find-file-noselect file)
        (unwind-protect
            (should (equal (mapcar (lambda (r) (buffer-substring (car r) (cdr r)))
                                   (my/claude-follow--regions (current-buffer) 'diff nil))
                           '("added\n")))
          (kill-buffer))))))

(ert-deftest claude-follow/claude-gets-the-settings-once ()
  (let ((claude-code-ide-cli-extra-flags "--model x"))
    (my/claude-follow--add-flag)
    (my/claude-follow--add-flag)
    (should (equal claude-code-ide-cli-extra-flags (concat "--model x " (my/claude-follow--flag))))))

(ert-deftest claude-follow/the-change-comes-into-view-lit ()
  (my-test-with-dir dir
    (let* ((file (my-test-write dir "a.txt" "first\nsecond\n"))
           (other (get-buffer-create "*notes*"))
           (claude (get-buffer-create "*claude-code[t]*")))
      (unwind-protect
          (save-window-excursion
            (my-test-plain-windows)
            (switch-to-buffer other)
            (let ((code (selected-window))
                  (side (display-buffer-in-side-window claude '((side . right)))))
              (select-window side)                  ; you're talking to Claude
              (find-file-noselect file)
              ;; Claude edits it on disk
              (sleep-for 0.01)
              (my-test-write dir "a.txt" "first\nsecond\nthird added\n")
              (my/claude-follow--show (list file "third added\n"))
              (should (eq (window-buffer code) (get-file-buffer file)))
              (should (eq (selected-window) side))   ; focus stays with Claude
              (with-current-buffer (get-file-buffer file)
                (should (string-match-p "third added" (buffer-string)))  ; read again
                (let ((ov (car my/claude-follow--overlays)))
                  (should (equal (buffer-substring (overlay-start ov) (overlay-end ov))
                                 "third added\n"))))
              (my/claude-follow--unlight)
              ;; typing in the code window yourself: it isn't taken
              (select-window code)
              (switch-to-buffer other)
              (my/claude-follow--show (list file "first"))
              (should (eq (window-buffer code) other))))
        (my/claude-follow--unlight)
        (kill-buffer other)
        (kill-buffer claude)
        (when (get-file-buffer file) (kill-buffer (get-file-buffer file)))))))

(ert-deftest claude-follow/edits-wait-their-turn ()
  (let ((shown '()) (timers 0))
    (cl-letf (((symbol-function 'my/claude-follow--show) (lambda (e) (push (car e) shown)))
              ((symbol-function 'run-at-time) (lambda (&rest _) (cl-incf timers) 'timer)))
      (let ((my/claude-follow--queue (list '("/a") '("/b")))
            (my/claude-follow--timer nil))
        (my/claude-follow--next)
        (should (equal shown '("/a")))           ; one at a time
        (my/claude-follow--next)
        (should (equal shown '("/b" "/a")))
        (my/claude-follow--next)                 ; nothing left: stops
        (should-not my/claude-follow--timer)
        (should (= timers 2))))))

(ert-deftest claude-follow/a-dropped-edit-is-read-and-queued ()
  ;; batch Emacs gets no file-watch events, so the one inotify sends for
  ;; the hook's mv is handed over directly
  (my-test-with-spool
   (let ((shown nil)
         (tmp (expand-file-name "1.tmp" my/claude-follow--spool))
         (json (expand-file-name "1.json" my/claude-follow--spool)))
     (with-temp-file json
       (insert "{\"tool_name\":\"Write\",\"tool_input\":{\"file_path\":\"/w.txt\"}}"))
     (cl-letf (((symbol-function 'my/claude-follow--show) (lambda (e) (setq shown e)))
               ((symbol-function 'run-at-time) (lambda (&rest _) 'timer)))
       (let ((my/claude-follow--timer nil) (my/claude-follow--queue nil)
             (my/claude-follow-mode t))
         (my/claude-follow--spooled (list 'watch 'renamed tmp json))
         (should (equal shown '("/w.txt" . diff)))
         (should-not (file-exists-p json))
         ;; off: dropped without showing
         (setq shown nil my/claude-follow--timer nil my/claude-follow-mode nil)
         (with-temp-file json (insert "{\"tool_name\":\"Write\",\"tool_input\":{\"file_path\":\"/w.txt\"}}"))
         (my/claude-follow--spooled (list 'watch 'created json))
         (should-not shown)
         (should-not (file-exists-p json)))))))

(ert-deftest claude-follow/polls-when-it-cant-watch ()
  (my-test-with-spool
   (let ((seen nil))
     (cl-letf (((symbol-function 'file-notify-add-watch) (lambda (&rest _) (error "no inotify")))
               ((symbol-function 'my/claude-follow--spooled) (lambda (e) (push (nth 2 e) seen))))
       (unwind-protect
           (progn
             (my/claude-follow-mode 1)
             (should my/claude-follow--poll-timer)
             (with-temp-file (expand-file-name "2.json" my/claude-follow--spool))
             (my/claude-follow--poll)
             (should (equal seen (list (expand-file-name "2.json" my/claude-follow--spool)))))
         (my/claude-follow-mode -1)
         (should-not my/claude-follow--poll-timer))))))

;;; test-claude-follow.el ends here
