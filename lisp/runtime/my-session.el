;;; runtime/my-session.el  -*- lexical-binding: t; -*-

;; sessions: save and restore every tab, and pick one at startup

;; A session is every tab with its windows, project, pin, Run panel and
;; NeoTree.  The current one is saved as "last" every few minutes and on
;; quit (the one before it is kept as "previous").  Save it under a name
;; to keep a workspace ("rust", "music + mail") and load it any time.
;;
;; At startup a picker offers the last session (RET), your saved ones,
;; or a fresh start.  Restoring asks for drives that are missing: plug
;; in the USB drive, unlock the VeraCrypt part (see my-drives).  Tabs
;; whose drive you skip are left out.
;;
;; Buffers are rebuilt from what they showed: files and folders reopen,
;; terminals start again in the same folder, the music page, Run panel,
;; Services, Source Control, Problems, Settings, Welcome and lyrics come
;; back, and Claude Code starts again in its project carrying on the
;; conversation it was in (Settings › Sessions).  Panels keep their
;; place, and ones moved to a tab or a window of their own come back
;; there.
;;
;; Beyond the windows, a session keeps "parts": state other modules ask
;; it to keep (`my/session-define-part').  Today:
;;
;;   music      the queue, the track and where in it, playing or paused,
;;              volume, shuffle and repeat (my-music.el)
;;   tree       which folders were open in each project's NeoTree (my-tree.el)
;;   scratch    the text of scratch buffers (buffers.el)
;;   servers    which servers were running, started again if you like
;;              (my-run.el; Settings › Sessions)
;;   files      files open but not on screen, and where you were in
;;              them: they open again in idle moments, a few at a time,
;;              and their language server starts when you first show one
;;
;; Keys (normal state)
;; ---------------------------------------------------------------------
;;   SPC q l  load a session (same picker as at startup)
;;   SPC q s  save this session under a name
;;   SPC q r  restore the last session
;;   SPC q d  delete a saved session

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'tab-bar)
(require 'my-drives)

(defvar my/panel-room-off)              ; activity-bar.el

(defvar my/session-directory (locate-user-emacs-file "sessions/")
  "Where sessions are kept, one NAME.eld each.")

(defvar my/session-autosave-seconds 300
  "Save the session as \"last\" this often (and on quit).")

(defvar my/session-startup-picker t
  "Non-nil: offer the session picker when Emacs starts without files.")

(defvar my/session--active nil
  "Non-nil once this Emacs has a session worth saving.
Stays nil while the startup picker is open, so a crash there can't
overwrite the last session with an empty one.")

(defvar my/session--rotated nil
  "Non-nil once \"last\" was copied to \"previous\" this run.")

(defvar my/session-current nil
  "Name of the session loaded last, the default for SPC q s.")

(defvar my/session-restart-claude t
  "Non-nil: Claude Code that was open starts again (continuing its conversation).")

;; what makes a window a panel is kept with the layout
(dolist (param '(my-activity-git my-activity-terminal my-run-panel my-containers-panel
                 my-problems-panel no-delete-other-windows no-other-window))
  (add-to-list 'window-persistent-parameters (cons param 'writable)))

;;; parts: more than windows
;; ---------------------------------------------------------------------

(defvar my/session--skipped-p (lambda (_) nil)
  "While parts restore: whether a path's drive was skipped.")

(defvar my/session-parts nil
  "State sessions keep besides windows: (NAME . PROPS), see `my/session-define-part'.")

(defun my/session-define-part (name &rest props)
  "Have sessions keep part NAME.  PROPS:
:save     a function returning the part's data (nil: nothing to keep)
:restore  a function given that data, to put it back
:when     `before' to restore before the tabs (buffers their windows
          show), else after them
:paths    a function given the data, returning (PATH . PURPOSE) it
          needs, so missing drives are asked for first
:describe a function given the data, returning a few words for the
          session picker (\"♪ Song\")"
  (setf (alist-get name my/session-parts) props))

(defun my/session--save-parts ()
  (let (parts)
    (pcase-dolist (`(,name . ,props) my/session-parts)
      (let ((data (condition-case err (funcall (plist-get props :save))
                    (error (message "Session: couldn't save %s: %s" name (error-message-string err)) nil))))
        (when data (push (cons name data) parts))))
    (nreverse parts)))

(defun my/session--restore-parts (data when)
  "Put back DATA's parts that restore at WHEN (`before' or `after')."
  (pcase-dolist (`(,name . ,saved) (plist-get data :parts))
    (let ((props (alist-get name my/session-parts)))
      (when (and props (eq (if (eq (plist-get props :when) 'before) 'before 'after) when))
        (condition-case err (funcall (plist-get props :restore) saved)
          (error (message "Session: couldn't restore %s: %s" name (error-message-string err))))))))

(defun my/session--part-paths (data)
  (let (paths)
    (pcase-dolist (`(,name . ,saved) (plist-get data :parts))
      (when-let ((fn (plist-get (alist-get name my/session-parts) :paths)))
        (setq paths (append paths (ignore-errors (funcall fn saved))))))
    paths))

(defun my/session--part-words (data)
  "What DATA's parts say about themselves, for the picker."
  (let (words)
    (pcase-dolist (`(,name . ,saved) (plist-get data :parts))
      (when-let* ((fn (plist-get (alist-get name my/session-parts) :describe))
                  (text (ignore-errors (funcall fn saved))))
        (push text words)))
    (nreverse words)))

;;; files
;; ---------------------------------------------------------------------

(defun my/session--file (name)
  (expand-file-name (concat name ".eld") my/session-directory))

(defun my/session--read (name)
  (let ((file (my/session--file name)))
    (when (file-exists-p file)
      (ignore-errors
        (with-temp-buffer
          (insert-file-contents file)
          (read (current-buffer)))))))

(defun my/session--write (name data)
  (make-directory my/session-directory t)
  (let ((print-length nil) (print-level nil) (print-circle nil))
    (with-temp-file (my/session--file name)
      (insert ";; -*- mode: lisp-data -*-\n")
      (prin1 data (current-buffer))
      (insert "\n"))))

(defun my/session-names ()
  "Saved sessions, newest first (\"last\" and \"previous\" included)."
  (when (file-directory-p my/session-directory)
    (mapcar (lambda (file) (file-name-base file))
            (sort (directory-files my/session-directory t "\\.eld\\'")
                  (lambda (a b) (time-less-p (file-attribute-modification-time (file-attributes b))
                                             (file-attribute-modification-time (file-attributes a))))))))

;;; what a buffer was
;; ---------------------------------------------------------------------

(defvar my/run-panel--root)
(defvar my/containers--root)
(defvar my/music-directory)
(defvar my/services-buffer)
(defvar my/services--timer)
(defvar my/services-interval)
(defvar my/git--root)
(defvar my/problems--root)
(defvar my/problems-buffer)
(defvar my/splash-buffer)
(declare-function my/claude-session-buffer "my-claude")
(declare-function my/claude-root-of "my-claude")

(defun my/session--describe (buffer)
  "How to bring BUFFER back, as a list (KIND ARG), or nil if we can't."
  (with-current-buffer buffer
    (cond
     ((derived-mode-p 'neotree-mode) '(neotree))
     (buffer-file-name (list 'file buffer-file-name))
     ((derived-mode-p 'dired-mode) (list 'dired (expand-file-name default-directory)))
     ((derived-mode-p 'my/music-mode 'my/music-library-mode) '(music))
     ((derived-mode-p 'my/run-panel-mode 'my/task-log-mode)
      (list 'run (or (bound-and-true-p my/run-panel--root) default-directory)))
     ((derived-mode-p 'my/services-mode) '(services))
     ((derived-mode-p 'my/containers-mode)
      (list 'containers (and (stringp (bound-and-true-p my/containers--root)) my/containers--root)))
     ((derived-mode-p 'my/git-mode) (list 'git my/git--root))
     ((derived-mode-p 'my/problems-mode) (list 'problems (bound-and-true-p my/problems--root)))
     ((derived-mode-p 'my/splash-mode) '(welcome))
     ((derived-mode-p 'my/settings-mode) '(settings))
     ((derived-mode-p 'my/music-lyrics-mode) '(lyrics))
     ;; before terminals: it runs in one
     ((and (fboundp 'my/claude-root-of) (my/claude-root-of buffer))
      (list 'claude (my/claude-root-of buffer)))
     ((derived-mode-p 'ghostel-mode 'vterm-mode 'shell-mode 'eshell-mode)
      (list 'terminal (expand-file-name default-directory)))
     ((equal (buffer-name) "*scratch*") '(scratch))
     ;; other scratch buffers: their text is kept by the scratch part
     ((string-prefix-p "*scratch" (buffer-name)) (list 'scratch (buffer-name))))))

(defun my/session--desc-path (desc)
  "The file or folder DESC needs, if any."
  (pcase desc
    (`(,(or 'file 'dired 'run 'terminal 'git 'claude) ,path) path)
    ('(music) (and (boundp 'my/music-directory) my/music-directory))))

(defun my/session--services-buffer ()
  (let ((buf (get-buffer-create my/services-buffer)))
    (with-current-buffer buf
      (unless (derived-mode-p 'my/services-mode) (my/services-mode)))
    (ignore-errors (my/services-refresh))
    (unless my/services--timer
      (setq my/services--timer (run-at-time my/services-interval my/services-interval
                                            #'my/services--tick)))
    buf))

(defun my/session--terminal (dir)
  (let ((default-directory (file-name-as-directory dir)))
    (save-window-excursion
      (call-interactively (if (fboundp 'ghostel) #'ghostel #'shell))
      (current-buffer))))

(defun my/session--recreate (desc)
  "A live buffer for DESC, or nil."
  (pcase desc
    (`(file ,file) (and (file-exists-p file) (find-file-noselect file)))
    (`(dired ,dir) (and (file-directory-p dir) (dired-noselect dir)))
    ('(music) (and (fboundp 'my/music-page--buffer)
                   (progn (my/music--ensure-library) (my/music-page--buffer))))
    (`(run ,root) (and (fboundp 'my/run-panel--buffer) (file-directory-p root)
                       (my/run-panel--buffer root)))
    ('(services) (and (fboundp 'my/services-mode) (my/session--services-buffer)))
    (`(containers ,root) (and (fboundp 'my/containers--buffer) (my/containers--buffer root)))
    (`(terminal ,dir) (and (file-directory-p dir) (my/session--terminal dir)))
    (`(git ,root) (and (fboundp 'my/git--buffer) (file-directory-p root) (my/git--buffer root)))
    (`(problems ,root)
     (and (fboundp 'my/problems-mode)
          (with-current-buffer (get-buffer-create my/problems-buffer)
            (unless (derived-mode-p 'my/problems-mode) (my/problems-mode))
            (setq my/problems--root root default-directory (or root default-directory))
            (ignore-errors (my/problems--render t))
            (current-buffer))))
    ('(welcome) (and (fboundp 'my/splash-buffer) (my/splash-buffer)))
    ('(settings) (and (fboundp 'my/settings-mode)
                      (with-current-buffer (get-buffer-create "*Settings*")
                        (unless (derived-mode-p 'my/settings-mode) (my/settings-mode))
                        (current-buffer))))
    ('(lyrics) (and (fboundp 'my/music-lyrics--buffer)
                    (prog1 (my/music-lyrics--buffer) (ignore-errors (my/music-lyrics--start)))))
    (`(claude ,root) (and my/session-restart-claude (fboundp 'my/claude-session-buffer)
                          (file-directory-p root) (my/claude-session-buffer root)))
    ('(scratch) (get-scratch-buffer-create))
    (`(scratch ,name) (get-buffer name))))

;;; window states
;; ---------------------------------------------------------------------

(defun my/session--buffer-entries (state)
  "Every (buffer NAME . PROPS) entry in window STATE."
  (let (found)
    (cl-labels ((walk (x)
                  (when (consp x)
                    (if (and (eq (car x) 'buffer) (stringp (cadr x)))
                        (push x found)
                      (walk (car x))
                      (walk (cdr x))))))
      (walk state))
    (nreverse found)))

;;; saving
;; ---------------------------------------------------------------------

(defun my/session--tab-data (tab current-p)
  (let* ((params (cdr tab))
         (state (if current-p
                    (window-state-get (frame-root-window) 'writable)
                  (alist-get 'ws params)))
         (names (delete-dups (mapcar #'cadr (my/session--buffer-entries state))))
         (project (and (fboundp 'my/project-by-id)
                       (alist-get 'my-project-id params)
                       (my/project-by-id (alist-get 'my-project-id params)))))
    (list :name (alist-get 'name params)
          :explicit (alist-get 'explicit-name params)
          :pinned (alist-get 'my/pinned params)
          :project (plist-get project :root)
          :id (alist-get 'my/tab-id params)
          ;; a panel moved to this tab: (KIND . HOME-TAB-ID)
          :panel (and (alist-get 'my/panel-tab params)
                      (seq-some (lambda (name)
                                  (when-let* ((buffer (get-buffer name))
                                              (kind (buffer-local-value 'my/panel--kind buffer)))
                                    (cons kind (buffer-local-value 'my/panel--home buffer))))
                                names))
          :windows state
          :buffers (mapcar (lambda (name)
                             (cons name (and (get-buffer name)
                                             (my/session--describe (get-buffer name)))))
                           names))))

(defvar my/panel--kind)
(defvar my/panel--home)

(defun my/session--panel-frames ()
  "Panels moved to a window of their own: (:buffer DESC :kind KIND :home ID)."
  (delq nil
        (mapcar (lambda (frame)
                  (when (frame-parameter frame 'my/panel-frame)
                    (let ((buffer (window-buffer (frame-first-window frame))))
                      (when-let ((desc (my/session--describe buffer)))
                        (list :buffer desc
                              :kind (buffer-local-value 'my/panel--kind buffer)
                              :home (buffer-local-value 'my/panel--home buffer)
                              :size (cons (frame-text-width frame) (frame-text-height frame)))))))
                (frame-list))))

(defun my/session--frame-data ()
  "The main window's size, or that it was maximized / full screen."
  (let ((frame (selected-frame)))
    (list :fullscreen (frame-parameter frame 'fullscreen)
          :size (cons (frame-text-width frame) (frame-text-height frame)))))

(defun my/session--data ()
  (let ((current (tab-bar--current-tab-index)))
    (list :version 3
          :saved (float-time)
          :current current
          :frame (my/session--frame-data)
          :tabs (seq-map-indexed (lambda (tab i) (my/session--tab-data tab (= i current)))
                                 (funcall tab-bar-tabs-function))
          :panel-frames (my/session--panel-frames)
          :parts (my/session--save-parts))))

(defun my/session--empty-p (data)
  "Non-nil if DATA is just a lone scratch tab (not worth saving)."
  (let ((tabs (plist-get data :tabs)))
    (and (= (length tabs) 1)
         (not (plist-get (car tabs) :project))
         (seq-every-p (lambda (entry) (member (cdr entry) '(nil (scratch))))
                      (plist-get (car tabs) :buffers)))))

(defvar my/session--last-written nil
  "What autosave wrote last, without its time: the same isn't written twice.")

(defun my/session-autosave ()
  "Save the session as \"last\" (the one before is kept as \"previous\").
Nothing is written when nothing changed since the last time."
  (when my/session--active
    (let ((data (ignore-errors (my/session--data))))
      (when (and data (not (my/session--empty-p data)))
        (let ((same (let ((print-length nil) (print-level nil))
                      (prin1-to-string (plist-put (copy-sequence data) :saved nil)))))
          (unless (and (equal same my/session--last-written)
                       (file-exists-p (my/session--file "last")))
            (unless my/session--rotated
              (setq my/session--rotated t)
              (when (file-exists-p (my/session--file "last"))
                (copy-file (my/session--file "last") (my/session--file "previous") t)))
            (my/session--write "last" data)
            (setq my/session--last-written same)))))))

(defun my/session-save (name)
  "Save every tab as session NAME."
  (interactive
   (list (completing-read (format-prompt "Save session as" my/session-current)
                          (seq-remove (lambda (n) (member n '("last" "previous")))
                                      (my/session-names))
                          nil nil nil nil my/session-current)))
  (setq name (string-trim name))
  (when (or (string-empty-p name) (member name '("last" "previous")))
    (user-error "Pick another name"))
  (when (and (file-exists-p (my/session--file name))
             (not (equal name my/session-current))
             (not (y-or-n-p (format "Replace session %s? " name))))
    (user-error "Not saved"))
  (my/session--write name (my/session--data))
  (setq my/session-current name
        my/session--active t)
  (message "Saved session %s" name))

;;; restoring
;; ---------------------------------------------------------------------

(defvar my/session--gone " *session: gone*"
  "Stands in for buffers that couldn't come back; its windows are removed.")

(defun my/session--fallback-buffer (root)
  (or (and root (file-directory-p root) (dired-noselect root))
      (get-scratch-buffer-create)))

(defun my/session--restore-tab (tab skipped-p)
  "Fill the current tab from TAB data.
SKIPPED-P tells whether a path's drive was skipped."
  (let* ((root (plist-get tab :project))
         (root (and root (file-directory-p root) root))
         (neotree nil)
         (map (mapcar
               (lambda (entry)
                 (let* ((desc (cdr entry))
                        (path (my/session--desc-path desc))
                        (buffer (cond ((equal desc '(neotree)) (setq neotree t) nil)
                                      ((and path (funcall skipped-p path)) nil)
                                      (t (ignore-errors (my/session--recreate desc))))))
                   (cons (car entry) (and (buffer-live-p buffer) (buffer-name buffer)))))
               (plist-get tab :buffers)))
         (state (copy-tree (plist-get tab :windows)))
         (gone (get-buffer-create my/session--gone)))
    ;; the project first: buffers and the tree belong to it
    (when (and root (fboundp 'my/project-set-current))
      (my/project-set-current (my/project-create root)))
    (when state
      (dolist (entry (my/session--buffer-entries state))
        (setcar (cdr entry) (or (cdr (assoc (cadr entry) map)) my/session--gone)))
      (condition-case err
          (window-state-put state (frame-root-window) 'safe)
        (error (message "Session: couldn't lay out tab %s: %s"
                        (plist-get tab :name) (error-message-string err))
               (delete-other-windows)
               (switch-to-buffer (my/session--fallback-buffer root)))))
    ;; windows whose buffer didn't come back go away
    (dolist (window (window-list nil 'nomini))
      (when (and (window-live-p window) (eq (window-buffer window) gone))
        (if (or (one-window-p t) (not (ignore-errors (delete-window window) t)))
            (set-window-buffer window (my/session--fallback-buffer root)))))
    (when (window-live-p (get-buffer-window gone))
      (switch-to-buffer (my/session--fallback-buffer root)))
    (kill-buffer gone)
    (my/session--draw-pages)
    (my/session--restore-tab-params tab)
    (when (plist-get tab :explicit)
      (tab-bar-rename-tab (plist-get tab :name)))
    (when (and neotree root (fboundp 'my/neotree-open))
      (save-selected-window (ignore-errors (my/neotree-open))))))

(defun my/session--restore-tab-params (tab)
  "TAB's id, and the panel it holds if one was moved here."
  (let ((current (tab-bar--current-tab-find)))
    (when (plist-get tab :id)
      (setf (alist-get 'my/tab-id (cdr current)) (plist-get tab :id)))
    (pcase (plist-get tab :panel)
      (`(,kind . ,home)
       (when-let ((window (seq-find (lambda (w) (not (window-parameter w 'window-side)))
                                    (window-list nil 'nomini))))
         (with-current-buffer (window-buffer window)
           (setq my/panel--kind kind my/panel--home home))
         (setf (alist-get 'my/panel-tab (cdr current)) t))))
    (tab-bar-tabs-set (funcall tab-bar-tabs-function))))

(defun my/session--restore-frame (frame-data)
  (when frame-data
    (if (plist-get frame-data :fullscreen)
        (set-frame-parameter nil 'fullscreen (plist-get frame-data :fullscreen))
      (set-frame-parameter nil 'fullscreen nil)
      (pcase (plist-get frame-data :size)
        (`(,w . ,h) (ignore-errors (set-frame-size nil w h t)))))))

(declare-function my/panel--make-frame "activity-bar")

(defun my/session--restore-panel-frames (frames skipped-p)
  "Panels that had a window of their own get it back."
  (dolist (entry frames)
    (let* ((desc (plist-get entry :buffer))
           (path (my/session--desc-path desc))
           (buffer (and (fboundp 'my/panel--make-frame)
                        (not (and path (funcall skipped-p path)))
                        (ignore-errors (my/session--recreate desc)))))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (setq my/panel--kind (plist-get entry :kind)
                my/panel--home (plist-get entry :home)))
        (save-selected-window
          (ignore-errors (my/panel--make-frame buffer (plist-get entry :size))))))))

(defun my/session--draw-pages ()
  "Pages that draw for their window's width do so, now they have one."
  (dolist (window (window-list nil 'nomini))
    (with-current-buffer (window-buffer window)
      (cond ((derived-mode-p 'my/splash-mode) (ignore-errors (my/splash-show window)))
            ((derived-mode-p 'my/settings-mode)
             (with-selected-window window (ignore-errors (my/settings--render))))))))

(defun my/session--needed-paths (data)
  "(PATH . PURPOSE) for everything DATA needs."
  (let (paths)
    (dolist (tab (plist-get data :tabs))
      (let ((purpose (or (and (plist-get tab :project)
                              (file-name-nondirectory (directory-file-name (plist-get tab :project))))
                         (plist-get tab :name))))
        (when (plist-get tab :project)
          (push (cons (plist-get tab :project) purpose) paths))
        (dolist (entry (plist-get tab :buffers))
          (when-let ((path (my/session--desc-path (cdr entry))))
            (push (cons path (if (equal (cdr entry) '(music)) "Music" purpose)) paths)))))
    (append (nreverse paths) (my/session--part-paths data))))

(defun my/session-load (name)
  "Replace the tabs with session NAME's."
  (interactive (list (my/session--read-name "Load session: ")))
  (let ((data (or (my/session--read name)
                  (user-error "No session called %s" name))))
    (let* ((skipped (my/drive-ensure-paths (my/session--needed-paths data)))
           (skipped-p (lambda (path) (memq (my/drive-for-path path) skipped)))
           ;; tabs whose project is on a skipped drive (or gone) stay out
           (tabs (seq-remove (lambda (tab)
                               (let ((root (plist-get tab :project)))
                                 (and root (or (funcall skipped-p root)
                                               (not (file-directory-p root))))))
                             (plist-get data :tabs)))
           (current (min (or (plist-get data :current) 0) (max 0 (1- (length tabs)))))
           (tab-bar-new-tab-choice t)
           ;; the session's panels come back as they were, whatever the window limit
           (my/panel-room-off t))
      (unless tabs (user-error "Nothing in %s could be opened" name))
      (tab-bar-mode 1)
      (my/session--restore-frame (plist-get data :frame))
      ;; windows of their own (panels moved out) go; theirs come back below
      (dolist (frame (frame-list))
        (when (frame-parameter frame 'my/panel-frame) (delete-frame frame)))
      ;; start from one plain tab, out of any side panel
      (tab-bar-close-other-tabs)
      (my/session--leave-side-window)
      (let ((tab (my/project-current-tab-safe)))
        (setf (alist-get 'my/pinned (cdr tab)) nil
              (alist-get 'my-project-id (cdr tab)) nil
              (alist-get 'explicit-name (cdr tab)) nil))
      (delete-other-windows)
      ;; parts the tabs' buffers need (scratch text) come first
      (my/session--restore-parts data 'before)
      (cl-loop for tab in tabs for i from 0 do
               (unless (zerop i) (tab-bar-new-tab-to -1) (my/session--leave-side-window))
               (my/session--restore-tab tab skipped-p))
      ;; pins last, so making tabs didn't shuffle them
      (let ((all (funcall tab-bar-tabs-function)))
        (cl-loop for tab in tabs for data-tab in all do
                 (setf (alist-get 'my/pinned (cdr data-tab)) (plist-get tab :pinned)))
        (tab-bar-tabs-set all))
      (when (fboundp 'my/tab-keep-pinned-right) (my/tab-keep-pinned-right))
      (tab-bar-select-tab (1+ current))
      (my/session--restore-panel-frames (plist-get data :panel-frames) skipped-p)
      ;; the rest (music, the trees' folders, servers) once the tabs are there
      (let ((my/session--skipped-p skipped-p))
        (my/session--restore-parts data 'after))
      (force-mode-line-update t)
      (unless (member name '("last" "previous"))
        (setq my/session-current name))
      (setq my/session--active t)
      (message "Restored %s (%d tab%s)%s" name (length tabs) (if (= (length tabs) 1) "" "s")
               (if skipped
                   (format ", skipped %s" (mapconcat (lambda (d) (plist-get d :title)) skipped " and "))
                 "")))))

(defun my/session-path-skipped-p (path)
  "Non-nil if PATH's drive was skipped while loading this session."
  (funcall my/session--skipped-p path))

(defun my/session--leave-side-window ()
  "Select a normal window if a panel (Run, Claude, containers...) has focus."
  (when (or (window-parameter (selected-window) 'window-side)
            (window-parameter (selected-window) 'my/column))
    (when-let ((main (seq-find (lambda (w) (not (or (window-parameter w 'window-side)
                                                    (window-parameter w 'my/column))))
                               (window-list nil 'nomini))))
      (select-window main))))

(defun my/project-current-tab-safe ()
  (nth (tab-bar--current-tab-index) (funcall tab-bar-tabs-function)))

(defun my/session-restore-last ()
  "Restore the last session."
  (interactive)
  (my/session-load "last"))

(defun my/session-delete (name)
  "Delete saved session NAME."
  (interactive (list (my/session--read-name "Delete session: " t)))
  (when (y-or-n-p (format "Delete session %s? " name))
    (delete-file (my/session--file name))
    (when (equal name my/session-current) (setq my/session-current nil))
    (message "Deleted session %s" name)))

;;; the picker
;; ---------------------------------------------------------------------

(defun my/session--ago (time)
  (let ((s (- (float-time) time)))
    (cond ((< s 90) "just now")
          ((< s 3600) (format "%d min ago" (/ s 60)))
          ((< s 86400) (format "%dh ago" (/ s 3600)))
          ((< s (* 7 86400)) (format "%d days ago" (/ s 86400)))
          (t (format-time-string "%e %b" time)))))

(defun my/session--summary (name)
  "One line about session NAME: its tabs and when it was saved."
  (let* ((data (my/session--read name))
         (tabs (plist-get data :tabs))
         (names (delete-dups
                 (mapcar (lambda (tab)
                           (or (and (plist-get tab :project)
                                    (file-name-nondirectory
                                     (directory-file-name (plist-get tab :project))))
                               (plist-get tab :name)))
                         tabs)))
         (missing (delete-dups
                   (delq nil (mapcar (lambda (entry)
                                       (let ((drive (my/drive-for-path (car entry))))
                                         (and drive (not (my/drive-mounted-p drive)) drive)))
                                     (my/session--needed-paths data))))))
    (concat (format "%d tab%s · " (length tabs) (if (= (length tabs) 1) "" "s"))
            (string-join (seq-take names 5) ", ")
            (if (> (length names) 5) ", …" "")
            (mapconcat (lambda (words) (concat " · " words)) (my/session--part-words data) "")
            " · " (my/session--ago (or (plist-get data :saved) 0))
            (if missing
                (propertize (concat "  needs " (mapconcat (lambda (d) (plist-get d :name)) missing " + "))
                            'face 'warning)
              ""))))

(defun my/session--label (name)
  (pcase name
    ("last" "Last session")
    ("previous" "Session before that")
    (_ name)))

(defun my/session--read-name (prompt &optional named-only)
  (let* ((names (seq-remove (lambda (n) (and named-only (member n '("last" "previous"))))
                            (my/session-names)))
         ;; last first, then your named ones, then previous
         (names (append (and (member "last" names) '("last"))
                        (seq-remove (lambda (n) (member n '("last" "previous"))) names)
                        (and (member "previous" names) '("previous"))))
         (table (mapcar (lambda (name)
                          (cons (concat (my/session--label name) "  "
                                        (propertize (my/session--summary name) 'face 'shadow))
                                name))
                        names)))
    (unless table (user-error "No saved sessions yet (SPC q s saves one)"))
    (cdr (assoc (completing-read prompt
                                 (lambda (string pred action)
                                   (if (eq action 'metadata)
                                       '(metadata (display-sort-function . identity)
                                                  (cycle-sort-function . identity))
                                     (complete-with-action action table string pred)))
                                 nil t)
                table))))

(defvar my/session--fresh "Fresh start")

(defun my/session-pick ()
  "Choose a session to open: the last one, a saved one, or a fresh start."
  (interactive)
  (let* ((names (my/session-names))
         (names (append (and (member "last" names) '("last"))
                        (seq-remove (lambda (n) (member n '("last" "previous"))) names)
                        (and (member "previous" names) '("previous"))))
         (table (append
                 (mapcar (lambda (name)
                           (cons (concat (my/session--label name) "  "
                                         (propertize (my/session--summary name) 'face 'shadow))
                                 name))
                         names)
                 (list (cons my/session--fresh nil))))
         (choice (cdr (assoc (completing-read
                              "Open session: "
                              (lambda (string pred action)
                                (if (eq action 'metadata)
                                    '(metadata (display-sort-function . identity)
                                               (cycle-sort-function . identity))
                                  (complete-with-action action table string pred)))
                              nil t)
                             table))))
    (if choice
        (my/session-load choice)
      (setq my/session--active t)
      ;; a fresh start opens on the Welcome page
      (when (fboundp 'my/splash-show) (my/splash-show)))))

(defun my/session-pick-popup ()
  "`my/session-pick' in the vertico popup."
  (interactive)
  (if (fboundp 'my/with-vertico)
      (my/with-vertico #'my/session-pick)
    (call-interactively #'my/session-pick)))

(with-eval-after-load 'vertico-multiform
  (dolist (command '(my/session-pick my/session-pick-popup my/session-load
                     my/session-delete my/session-save))
    (add-to-list 'vertico-multiform-commands (list command 'posframe))))

;;; files open off screen
;; ---------------------------------------------------------------------

(defvar my/session-hidden-files-max 40
  "At most this many files open but not on screen are kept.")

(defvar my/session--opening nil "Files still to open again: (FILE . POINT).")
(defvar my/session--opening-timer nil)
(defvar my/session--opening-quietly nil "Non-nil while a file opens quietly.")
(defvar-local my/session--lsp-later nil
  "Non-nil: this buffer opened quietly; its language server starts when it's shown.")

(defun my/session--shown-files ()
  "Files some tab shows in a window."
  (let (files)
    (dolist (tab (funcall tab-bar-tabs-function))
      (let ((state (if (eq (car tab) 'current-tab)
                       (window-state-get (frame-root-window) 'writable)
                     (alist-get 'ws (cdr tab)))))
        (dolist (entry (my/session--buffer-entries state))
          (when-let ((buffer (get-buffer (cadr entry))))
            (when (buffer-file-name buffer) (push (buffer-file-name buffer) files))))))
    files))

(defun my/session--files-save ()
  (let ((shown (my/session--shown-files))
        (files '()))
    (dolist (buffer (buffer-list))
      (let ((file (buffer-file-name buffer)))
        (when (and file (not (member file shown)) (not (file-remote-p file))
                   (< (length files) my/session-hidden-files-max))
          (push (cons file (with-current-buffer buffer (point))) files))))
    (nreverse files)))

(defun my/session--quiet-lsp (fn &rest args)
  "While files open quietly, `lsp' waits until the buffer is shown."
  (if my/session--opening-quietly
      (setq my/session--lsp-later t)
    (apply fn args)))

(defun my/session--lsp-when-shown (frame)
  "Start the language server of buffers that opened quietly, once shown."
  (dolist (window (window-list frame 'nomini))
    (let ((buffer (window-buffer window)))
      (when (buffer-local-value 'my/session--lsp-later buffer)
        (with-current-buffer buffer
          (setq my/session--lsp-later nil)
          (when (fboundp 'lsp) (ignore-errors (lsp))))))))

(add-hook 'window-buffer-change-functions #'my/session--lsp-when-shown)
(with-eval-after-load 'lsp-mode
  (advice-add 'lsp :around #'my/session--quiet-lsp))

(defun my/session--open-some ()
  "Open the next few files waiting to come back."
  (let ((n 0))
    (while (and my/session--opening (< n 4))
      (pcase-let ((`(,file . ,point) (pop my/session--opening)))
        ;; (a drive that wasn't plugged in: not readable, left out)
        (when (and (file-readable-p file) (not (get-file-buffer file)))
          (cl-incf n)
          (let ((my/session--opening-quietly t)
                (inhibit-message t))
            (when-let ((buffer (ignore-errors (find-file-noselect file t))))
              (with-current-buffer buffer
                (goto-char (min (max point 1) (point-max))))))))))
  (setq my/session--opening-timer nil)
  ;; more: carry on while Emacs stays idle (an idle timer fires once per pause)
  (when my/session--opening
    (my/session--open-later (time-add (or (current-idle-time) 0) 0.1))))

(defun my/session--open-later (idle)
  (setq my/session--opening-timer (run-with-idle-timer idle nil #'my/session--open-some)))

(defun my/session--files-restore (files)
  (when my/session--opening-timer (cancel-timer my/session--opening-timer))
  (setq my/session--opening files
        my/session--opening-timer nil)
  (when files (my/session--open-later 0.5)))

(my/session-define-part 'files
  :save #'my/session--files-save
  :restore #'my/session--files-restore)

;;; startup and autosave
;; ---------------------------------------------------------------------

(defun my/session--started-with-files-p ()
  (seq-some (lambda (buffer)
              (with-current-buffer buffer
                (or buffer-file-name (derived-mode-p 'dired-mode))))
            (buffer-list)))

(defun my/session--startup ()
  (if (and my/session-startup-picker
           (not noninteractive)
           (not (daemonp))
           (not (my/session--started-with-files-p))
           (my/session-names))
      (run-at-time 0.3 nil
                   (lambda ()
                     (condition-case nil
                         (my/session-pick-popup)
                       (quit (setq my/session--active t)))))
    (setq my/session--active t)))

(add-hook 'emacs-startup-hook #'my/session--startup 90)
(add-hook 'kill-emacs-hook #'my/session-autosave)
(defvar my/session--autosave-timer nil)

(defun my/session-restart-autosave ()
  "(Re)start saving every `my/session-autosave-seconds'."
  (when my/session--autosave-timer (cancel-timer my/session--autosave-timer))
  (setq my/session--autosave-timer
        (run-at-time my/session-autosave-seconds my/session-autosave-seconds #'my/session-autosave)))

(my/session-restart-autosave)

;;; keys
;; ---------------------------------------------------------------------

(with-eval-after-load 'evil
  (evil-define-key 'normal 'global
    (kbd "<leader>ql") #'my/session-pick-popup
    (kbd "<leader>qs") (lambda () (interactive) (my/with-vertico #'my/session-save))
    (kbd "<leader>qr") #'my/session-restore-last
    (kbd "<leader>qd") (lambda () (interactive) (my/with-vertico #'my/session-delete))))

(with-eval-after-load 'which-key
  (which-key-add-key-based-replacements "SPC q" "session")
  (which-key-add-key-based-replacements "SPC q l" "load session")
  (which-key-add-key-based-replacements "SPC q s" "save session as")
  (which-key-add-key-based-replacements "SPC q r" "restore last")
  (which-key-add-key-based-replacements "SPC q d" "delete session"))

(provide 'my-session)

;;; my-session.el ends here
