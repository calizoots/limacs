;;; tests/test-projects.el  -*- lexical-binding: t; -*-

;; projects, drives, sessions, containers and search entries

(require 'projects)
(require 'my-drives)
(require 'my-session)
(require 'my-containers)
(require 'my-search)

(ert-deftest projects/create-is-idempotent ()
  (my-test-with-dir dir
    (let ((my/projects nil))
      (let ((a (my/project-create dir))
            (b (my/project-create (directory-file-name dir))))
        (should (eq a b))
        (should (equal (plist-get a :root) dir))
        (should (equal (plist-get a :name) (file-name-nondirectory (directory-file-name dir))))))))

(require 'my-task)

(ert-deftest projects/closing-says-what-it-would-lose-first ()
  (my-test-with-dir dir
    (let* ((my/projects nil)
           (project (my/project-create dir))
           (file (my-test-write dir "a.txt" "x\n"))
           (edited (find-file-noselect file))
           (shell (get-buffer-create "*shell: proj*"))
           (proc nil) (task nil) (asked nil) (answer nil) (checked '())
           (check (lambda () (push (buffer-name) checked) t)))
      (with-current-buffer edited (insert "unsaved"))
      (with-current-buffer shell
        (setq default-directory dir)
        (setq proc (start-process "proj-shell" shell "sleep" "30")))
      (setq task (my/task-start :name "dev" :command '("sleep" "30") :directory dir :project dir))
      (add-hook 'kill-buffer-query-functions check)
      (unwind-protect
          (cl-letf (((symbol-function 'yes-or-no-p) (lambda (q) (setq asked q) answer))
                    ((symbol-function 'save-some-buffers) #'ignore)
                    ((symbol-function 'my/project--require) (lambda () project)))
            (save-window-excursion
              (my-test-plain-windows)
              (my/project-set-current project)
              ;; no: everything stays
              (my/project-close)
              (should (string-match-p "unsaved: a.txt" asked))
              (should (string-match-p "stops .*\\*shell: proj\\*.*dev" asked))
              (should (buffer-live-p edited))
              (should (process-live-p proc))
              (should (my/task-live-p task))
              ;; yes: closed, the task stopped, other checks still asked
              (setq answer t)
              (my/project-close)
              (should-not (buffer-live-p edited))
              (should-not (buffer-live-p shell))
              (should (eq (my/task-status task) 'cancelled))
              (should (member "a.txt" checked))))
        (remove-hook 'kill-buffer-query-functions check)
        (when (process-live-p proc) (delete-process proc))
        (when (buffer-live-p shell) (kill-buffer shell))
        (when (buffer-live-p edited)
          (with-current-buffer edited (set-buffer-modified-p nil))
          (kill-buffer edited))
        (my-test-task-wait 5 (lambda () (my/task-stopped-p task)))))))

(ert-deftest drives/symlinks-are-followed ()
  (my-test-with-dir dir
    (let* ((mount (file-name-as-directory (expand-file-name "mnt" dir)))
           (my/drives (list (list :name "t" :mount mount))))
      (make-directory (expand-file-name "code" mount) t)
      (make-symbolic-link (expand-file-name "code" mount) (expand-file-name "link" dir))
      (should (equal (plist-get (my/drive-for-path (expand-file-name "link/x.rs" dir)) :name) "t"))
      (should-not (my/drive-for-path "/etc/hosts")))))

(ert-deftest drives/mounted-reads-the-mount-table ()
  ;; / is mounted everywhere (/proc only on Linux)
  (should (my/drive-mounted-p '(:mount "/")))
  (should-not (my/drive-mounted-p '(:mount "/definitely/not/mounted/"))))

(ert-deftest session/describes-buffers-it-can-bring-back ()
  (my-test-with-dir dir
    (let ((file (my-test-write dir "a.txt" "x")))
      (let ((b (find-file-noselect file)))
        (unwind-protect
            (should (equal (my/session--describe b) (list 'file file)))
          (kill-buffer b))))
    (with-temp-buffer
      (rename-buffer "not something we restore" t)
      (should-not (my/session--describe (current-buffer))))))

(ert-deftest containers/run-args ()
  (let ((args (my/containers--run-args '(:name "pg" :image "postgres:17" :ports ("5433:5432")
                                         :env ("A=1") :command ("postgres" "-c" "fsync=off")))))
    (should (equal (seq-take args 4) '("run" "-d" "--name" "pg")))
    (should (member "5433:5432" args))
    (should (member "A=1" args))
    ;; the image comes before the command
    (should (< (seq-position args "postgres:17") (seq-position args "fsync=off")))))

(ert-deftest containers/definitions-are-read ()
  (my-test-with-dir dir
    (let ((file (my-test-write dir ".emacs-containers.eld" "((:name \"pg\" :image \"postgres:17\"))")))
      (should (equal (plist-get (car (my/containers--read-file file)) :name) "pg")))))

(ert-deftest search/quick-entries-match-plain-words ()
  (let ((labels (mapcar #'substring-no-properties
                        (funcall (plist-get my/search--source-quick :items)))))
    (dolist (word '("volume" "louder" "push" "scratch" "theme"))
      (should (seq-some (lambda (l) (string-match-p word l)) labels)))))

(ert-deftest search/volume-menu ()
  (let* ((entry (assoc "Volume" my/search-quick))
         (labels (mapcar #'car (funcall (nth 2 entry)))))
    (should (equal labels '("Up 5" "Up 10" "Down 5" "Down 10" "Set volume…" "Mute")))))

(ert-deftest search/airpods-menu ()
  ;; SPC SPC: the modes, the page, the mic, connecting; found by "anc" too
  (let* ((entry (assoc "AirPods" my/search-quick))
         (items (funcall (nth 2 entry))))
    (should (string-match-p "anc" (nth 1 entry)))
    (should (equal (mapcar #'car items)
                   '("Noise cancellation" "Transparency" "Adaptive" "Noise control off"
                     "AirPods page (battery…)" "Microphone…" "Connect" "Disconnect")))
    ;; a mode item sets that mode
    (let ((set nil))
      (cl-letf (((symbol-function 'my/airpods-set-mode) (lambda (m) (setq set m))))
        (funcall (cadr (assoc "Transparency" items)))
        (should (eq set 'transparency))))))

(ert-deftest search/flatten-submenus ()
  (should (equal (mapcar #'car (my/search--flatten '(("A" ignore) ("B" :sub (("C" ignore))) "--")))
                 '("A" "B › C"))))

(ert-deftest search/slash-picks-a-kind-by-name ()
  (let ((kind (lambda (word) (my/search--kind-for word my/search-sources))))
    (should (eq (funcall kind "buffers") ?b))
    (should (eq (funcall kind "buf") ?b))
    (should (eq (funcall kind "tabs") ?t))
    ;; both "files" kinds: Project files (f) over Recent files (r)
    (should (eq (funcall kind "files") ?f))
    (should (eq (funcall kind "recent") ?r))
    (should (eq (funcall kind "actions") ?a))
    ;; Volume, Music, AirPods, Settings...
    (should (eq (funcall kind "quick") ?q))
    (should (eq (funcall kind "music") ?m))
    (should (eq (funcall kind "songs") ?m))
    (should-not (funcall kind "zebra")))
  ;; this project's search has its own kinds
  (should (eq (my/search--kind-for "text" (my/search--project-sources)) ?t)))

(ert-deftest search/actions-leave-out-what-quick-has ()
  (let* ((quick (my/search--quick-commands))
         (actions (funcall (plist-get my/search--source-actions :items))))
    ;; Music › Play / pause, Settings, Problems...
    (should (memq 'my/music-toggle quick))
    (should (memq 'my/problems-toggle-panel quick))
    (should-not (member "my/music-toggle" actions))
    (should-not (member "my/problems-toggle-panel" actions))
    ;; everything else is still there
    (should (member "find-file" actions))))

(ert-deftest search/lists-go-back-to-the-search-as-it-was ()
  (let* ((again nil)
         (my/search--again (lambda (input kind) (setq again (list input kind))))
         (my/search--last '("vol" . ?q))
         (my/search--quick nil)
         (ran nil)
         (items `(("Up 5" ,(lambda () (interactive) (setq ran 'up))))))
    ;; ‹ Back is offered last
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt table &rest _)
                 (let ((all (all-completions "" table)))
                   (should (equal all (list "Up 5" my/search-back-label)))
                   (car (last all))))))
      (my/search--choose "Volume" items))
    ;; same kind, nothing typed
    (should (equal again '(nil ?q)))
    (should-not ran)
    ;; backspace on an empty prompt goes back too; with text it deletes
    (setq again nil)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _)
                 (with-temp-buffer
                   (insert "u")
                   (cl-letf (((symbol-function 'minibuffer-contents-no-properties) #'buffer-string))
                     (my/search-back-or-delete)
                     (should (equal (buffer-string) ""))
                     (my/search-back-or-delete)
                     "Up 5")))))
      (my/search--choose "Volume" items))
    (should (equal again '(nil ?q)))
    ;; C-RET does the first thing, no list
    (setq again nil)
    (let ((my/search--quick t))
      (my/search--choose "Volume" items))
    (should (eq ran 'up))
    (should-not again)))

(ert-deftest search/enter-on-a-bare-slash-word-goes-to-that-kind ()
  (let ((my/search--kinds my/search-sources)
        (narrowed nil) (exited nil))
    (cl-letf (((symbol-function 'consult-narrow) (lambda (k) (setq narrowed k)))
              ((symbol-function 'vertico-exit) (lambda () (setq exited t)))
              ((symbol-function 'minibuffer-contents-no-properties) #'buffer-string)
              ((symbol-function 'delete-minibuffer-contents) #'erase-buffer))
      (with-temp-buffer
        (insert "/quick")
        (my/search-enter)
        (should (eq narrowed ?q))
        (should (equal (buffer-string) ""))
        (should-not exited)
        ;; anything else picks as usual
        (setq narrowed nil)
        (insert "/quick vol")
        (my/search-enter)
        (should exited)
        (should-not narrowed)))))

(ert-deftest search/plus-keeps-one-file-type ()
  (require 'orderless)
  (let* ((orderless-style-dispatchers (list #'my/search--extension))
         (completion-styles '(orderless))
         ;; consult's hidden source tag on the end of each result
         (tag (lambda (s) (concat s (char-to-string consult--tofu-char))))
         (cands (mapcar tag '("lisp/my-search.el" "src/main.rs" "notes.elc" "init.el" "a.el.bak"))))
    (should (equal (orderless-filter "+.el" cands)
                   (mapcar tag '("lisp/my-search.el" "init.el"))))
    (should (equal (orderless-filter "+el" cands) (orderless-filter "+.el" cands)))
    ;; with other words
    (should (equal (orderless-filter "+.el search" cands)
                   (list (funcall tag "lisp/my-search.el"))))))

;;; test-projects.el ends here
