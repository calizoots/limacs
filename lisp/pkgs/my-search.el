;;; pkgs/my-search.el  -*- lexical-binding: t; -*-

;; Search Everywhere, like JetBrains' double-Shift

;; One prompt for everything you might be looking for: open tabs and
;; buffers, recent files, the current project's files, symbols in the
;; file you came from, projects, run configurations, commands and music.
;; Results are grouped by kind; TAB / S-TAB step through the kinds
;; (All → Tabs → Buffers → ...), or type a kind's letter and a space
;; ("f " files only, "a " actions only...).  Backspace on an empty
;; prompt goes back to All.
;;
;;   SPC SPC   search everywhere
;;   SPC p SPC search only this project: its buffers, files (recent first),
;;             symbols across the project (language server), run configs
;;             and cargo tests, and the text of every file (t, ripgrep)
;;   SPC m /   search music (also / on the music page): songs, artists and
;;             playlists; picking one lists what to do (RET RET plays)
;;   C-RET     pick and do the first option straight away
;;
;; Typed into either search:
;;
;;   /word SPC  only that kind, by its name: /buffers, /buf, /files,
;;              /tabs, /music, /run...
;;   +.el       only what ends in .el (+el works too); with other words:
;;              "+.rs main"
;;
;; Built on consult's multi-source reading, shown in the vertico popup.

(require 'cl-lib)
(require 'subr-x)
(require 'consult)
(require 'consult-imenu)
(require 'recentf)

;; set from vertico and its popup (let-bound below, so they must be special)
(defvar vertico-posframe-width)
(defvar vertico-posframe-height)
(defvar vertico-count)
(defvar orderless-style-dispatchers)
(declare-function vertico-exit "vertico")
(defvar my/music-mode-map)

;;; settings
;; ---------------------------------------------------------------------

(defvar my/search-file-cache-seconds 30
  "How long a project's file list is reused before listing it again.")

(defvar my/search-max-files 50000
  "Stop listing a project's files after this many.")

;; recent files feed the "Recent" group (the list is saved in recentf,
;; which is gitignored)
(setq recentf-max-saved-items 300
      recentf-auto-cleanup 'never)   ; don't touch unplugged drives at startup
(recentf-mode 1)

;;; where the search started
;; ---------------------------------------------------------------------

(defvar my/search--origin nil
  "Buffer the search was started from (symbols come from it).")

(defvar my/search--root nil
  "Project root of the tab the search was started from, or nil.")

(defun my/search--project-root ()
  (or (and (fboundp 'my/project-root) (my/project-root))
      (when-let ((project (project-current nil)))
        (project-root project))))

;;; sources
;; ---------------------------------------------------------------------

;; tabs

(defvar my/search--source-tabs
  `( :name "Tabs" :narrow ?t :category my-tab
     :items
     ,(lambda ()
        (let ((i 0))
          (mapcar (lambda (tab)
                    (cl-incf i)
                    (let ((label (if (fboundp 'my/tab--label)
                                     (my/tab--label tab (my/tab--project tab))
                                   (alist-get 'name (cdr tab)))))
                      (cons label i)))
                  (funcall tab-bar-tabs-function))))
     :annotate ,(lambda (n) (format "  tab %d" n))
     :action ,#'tab-bar-select-tab))

;; buffers: consult's own source (preview included), minus the noise

(defvar my/search--source-buffers
  (append (list :name "Buffers" :narrow ?b
                ;; no preview: showing a terminal or panel buffer pops its window open
                :preview-key nil)
          (cl-loop for (k v) on consult-source-buffer by #'cddr
                   unless (memq k '(:name :narrow :default :preview-key))
                   append (list k v))))

;; recent files

(defvar my/search--source-recent
  `( :name "Recent files" :narrow ?r :category file
     :state ,#'consult--file-state
     :items
     ,(lambda ()
        (let ((open (mapcar #'buffer-file-name (buffer-list))))
          (seq-take
           (seq-remove (lambda (file) (member (expand-file-name file) open))
                       (mapcar #'abbreviate-file-name recentf-list))
           200)))))

;; the project's files

(defvar my/search--file-cache (make-hash-table :test #'equal)
  "Project root -> (TIME . FILES).")

(defun my/search--list-files (root)
  "Files under ROOT, relative to it, ignoring what .gitignore ignores."
  (let ((default-directory root))
    (with-temp-buffer
      (cond ((executable-find "fd")
             (call-process "fd" nil t nil "--type" "f" "--hidden" "--no-require-git" "--exclude" ".git"
                           ;; emacs backups, autosaves and lock files
                           "--exclude" "*~" "--exclude" "#*#" "--exclude" ".#*"
                           "--color" "never"))
            ((executable-find "rg")
             (call-process "rg" nil t nil "--files" "--hidden" "--no-require-git" "--glob" "!.git"
                           "--glob" "!*~" "--glob" "!#*#" "--glob" "!.#*"))
            (t (insert (mapconcat (lambda (f) (file-relative-name f root))
                                  (directory-files-recursively root "" nil) "\n"))))
      (let ((files (split-string (buffer-string) "\n" t)))
        (seq-take files my/search-max-files)))))

(defun my/search--project-files (root)
  (let ((hit (gethash root my/search--file-cache)))
    (if (and hit (< (- (float-time) (car hit)) my/search-file-cache-seconds))
        (cdr hit)
      (let ((files (my/search--list-files root)))
        (puthash root (cons (float-time) files) my/search--file-cache)
        files))))

(defvar my/search--source-files
  `( :name "Project files" :narrow ?f :category file
     :enabled ,(lambda () my/search--root)
     :state
     ,(lambda ()
        ;; candidates are relative to the project root
        (let ((preview (consult--file-state)))
          (lambda (action cand)
            (funcall preview action
                     (and cand (expand-file-name cand my/search--root))))))
     :items ,(lambda () (my/search--project-files my/search--root))))

;; symbols in the buffer the search started from

(defvar my/search--source-symbols
  `( :name "Symbols in this file" :narrow ?s :category my-symbol
     :enabled ,(lambda () (and (buffer-live-p my/search--origin)
                               (with-current-buffer my/search--origin
                                 (or buffer-file-name (derived-mode-p 'prog-mode)))))
     :items
     ,(lambda ()
        (with-current-buffer my/search--origin
          (mapcar (lambda (item) (cons (car item) (cdr item)))
                  (ignore-errors (consult-imenu--items)))))
     :annotate ignore
     :action
     ,(lambda (pos)
        (when (consp pos) (setq pos (car pos)))   ; some modes give (pos . extra)
        (switch-to-buffer (if (markerp pos) (marker-buffer pos) my/search--origin))
        (goto-char pos)
        (recenter))))

;; projects

(defvar my/search--source-projects
  `( :name "Projects" :narrow ?p :category my-project
     :enabled ,(lambda () (fboundp 'my/project-known-roots))
     :items
     ,(lambda ()
        (mapcar (lambda (root)
                  (cons (concat (file-name-nondirectory (directory-file-name root))
                                "  "
                                (propertize (abbreviate-file-name root) 'face 'shadow))
                        root))
                (my/project-known-roots)))
     :annotate ignore
     :action ,(lambda (root) (my/project-switch root))))

;; run configurations of the current project

(defvar my/search--source-run
  `( :name "Run" :narrow ?x :category my-run
     :enabled ,(lambda () (and my/search--root (fboundp 'my/run-configs)))
     :items
     ,(lambda ()
        (mapcar (lambda (spec)
                  (cons (concat (plist-get spec :name)
                                "  "
                                (propertize (my/run--command-string (plist-get spec :command))
                                            'face 'shadow))
                        spec))
                (ignore-errors (my/run-configs my/search--root))))
     :annotate ,(lambda (spec) (and (eq (plist-get spec :kind) 'server)
                                    (propertize "  server" 'face 'success)))
     :action ,(lambda (spec) (my/run-spec spec my/search--root))))

;; actions: every command, the ones you've used recently first

(defvar my/search--source-actions
  `( :name "Actions" :narrow ?a :category command
     :history extended-command-history
     :items
     ,(lambda ()
        (let ((seen (make-hash-table :test #'equal))
              recent rest)
          ;; what Quick already offers (Volume, Music, Settings...) isn't listed twice
          (dolist (command (my/search--quick-commands))
            (puthash (symbol-name command) t seen))
          (dolist (name extended-command-history)
            (when (and (not (gethash name seen)) (commandp (intern-soft name)))
              (puthash name t seen)
              (push name recent)))
          (mapatoms (lambda (sym)
                      (when (and (commandp sym)
                                 (not (get sym 'byte-obsolete-info))
                                 (not (gethash (symbol-name sym) seen)))
                        (push (symbol-name sym) rest))))
          (nconc (nreverse recent) rest)))
     :action
     ,(lambda (cand)
        (let ((command (intern cand)))
          (add-to-history 'extended-command-history cand)
          (setq this-command command)
          (command-execute command 'record)))))

;; music: songs, artists and playlists.  Picking one lists what you can
;; do with it (Play first, so RET RET plays); C-RET does the first thing
;; straight away.

(defvar my/search--quick nil
  "Non-nil when the result was picked with C-RET: skip the options list.")

(defun my/search-quick-exit ()
  "Pick the highlighted result and do its first option straight away."
  (interactive)
  (setq my/search--quick t)
  (vertico-exit))

(defun my/search--quick-commands ()
  "Every named command a Quick entry runs, itself or from its list."
  (let (commands)
    (dolist (entry (bound-and-true-p my/search-quick))
      (let ((what (nth 2 entry)))
        (if (and (symbolp what) what)
            (push what commands)
          (dolist (item (ignore-errors (my/search--flatten (funcall what))))
            (when (and (symbolp (cdr item)) (cdr item))
              (push (cdr item) commands))))))
    commands))

(defun my/search--flatten (items &optional prefix)
  "Menu ITEMS (see `my/menu') as a list of (LABEL . COMMAND)."
  (cl-loop for item in items
           append
           (pcase item
             (`(,label :sub ,sub)
              (my/search--flatten sub (concat prefix label " › ")))
             (`(,label ,command . ,props)
              (when (or (not (plist-member props :enable))
                        (eval (plist-get props :enable) t))
                (list (cons (concat prefix label) command)))))))

;; back out of a list to the search, as it was

(defvar my/search--again nil
  "Runs the open search again: called with the INPUT and NARROW it had.")

(defvar my/search--last nil
  "(INPUT . NARROW) of the search when a result was picked.")

(defvar my/search-back-label "‹ Back"
  "The last item of each list: back to the search.")

(defun my/search-back-or-delete ()
  "Backspace; on an empty prompt, back to the search instead."
  (interactive)
  (if (string-empty-p (minibuffer-contents-no-properties))
      (throw 'my/search-back t)
    (call-interactively #'delete-backward-char)))

(defvar-keymap my/search-choose-map
  "DEL" #'my/search-back-or-delete
  "<backspace>" #'my/search-back-or-delete)

(defun my/search--go-back ()
  "Back to the search, in the kind it was on, with an empty prompt."
  (funcall my/search--again nil (cdr my/search--last)))

(defun my/search--choose (title items)
  "Ask which of the menu ITEMS to do (the first one when C-RET was used).
The last item, and backspace on an empty prompt, go back to the search."
  (let* ((choices (my/search--flatten items))
         (back (and my/search--again (not my/search--quick)))
         (offered (if back (append choices (list (cons my/search-back-label 'back))) choices))
         (choice (if my/search--quick
                     (car choices)
                   (catch 'my/search-back
                     (assoc (minibuffer-with-setup-hook
                                (lambda ()
                                  (when back
                                    (use-local-map (make-composed-keymap my/search-choose-map
                                                                         (current-local-map)))))
                              (completing-read (format "%s: " title)
                                               (lambda (string pred action)
                                                 (if (eq action 'metadata)
                                                     '(metadata (display-sort-function . identity))
                                                   (complete-with-action action offered string pred)))
                                               nil t))
                            offered)))))
    (cond ((or (eq choice t) (eq (cdr-safe choice) 'back)) (my/search--go-back))
          (choice (call-interactively (cdr choice))))))

(defun my/search--music-ready-p ()
  (and (fboundp 'my/music--library-tracks)
       (boundp 'emms-cache-db)
       (> (hash-table-count emms-cache-db) 0)))

(defmacro my/search--do (&rest body)
  `(lambda () (interactive) ,@body))

(defun my/search--track-options (track)
  (ignore-errors (my/music-ensure-mounted))
  `(("Play" ,(my/search--do (my/music--append track t)))
    ("Play next" ,(my/search--do (my/music--insert-next (list track))))
    ("Add to queue" ,(my/search--do (my/music--append track)
                                    (message "Queued %s" (my/music--title track))))
    ("Add to playlist" :sub ,(my/music--playlist-items (list track)))
    ,@(my/music--track-items track)
    ("Open the music page" my/music)))

(defun my/search--artist-tracks (artist)
  (seq-filter (lambda (track) (equal (my/music--artist track) artist))
              (my/music--library-tracks)))

(defun my/search--artist-options (artist)
  (ignore-errors (my/music-ensure-mounted))
  (let ((tracks (my/search--artist-tracks artist)))
    `(("Play all" ,(my/search--do (my/music--queue tracks)))
      ("Shuffle all" ,(my/search--do (my/music--queue tracks t)))
      ("Play all next" ,(my/search--do (my/music--insert-next tracks)))
      ("Add all to queue" ,(my/search--do (dolist (track tracks) (my/music--append track))
                                          (message "Queued %s" (my/music--plural (length tracks) "track"))))
      ("Add all to playlist" :sub ,(my/music--playlist-items tracks))
      ("Show their tracks" ,(my/search--do (my/music--open-view nil artist))))))

(defun my/search--playlist-options (file)
  (ignore-errors (my/music-ensure-mounted))
  (let ((tracks (my/music--playlist-tracks file)))
    `(("Play" ,(my/search--do (my/music-load-playlist file)) :enable ,(and tracks t))
      ("Shuffle" ,(my/search--do (my/music--queue tracks t)) :enable ,(and tracks t))
      ("Play next" ,(my/search--do (my/music--insert-next tracks)) :enable ,(and tracks t))
      ("Add to queue" ,(my/search--do (dolist (track tracks) (my/music--append track))
                                      (message "Queued %s" (my/music--plural (length tracks) "track")))
       :enable ,(and tracks t))
      ("Open (edit, reorder)" ,(my/search--do (my/music--open-view file)))
      ("Rename…" ,(my/search--do (my/music-rename-playlist file)))
      ("Duplicate…" ,(my/search--do (my/music-duplicate-playlist file)))
      ("Delete…" ,(my/search--do (my/music-delete-playlist file))))))

(defvar my/search--source-songs
  `( :name "Songs" :narrow (?m . "Music") :category my-music
     :enabled my/search--music-ready-p
     :items
     ,(lambda ()
        (mapcar (lambda (track)
                  (cons (concat (my/music--title track) "  "
                                (propertize (my/music--artist track) 'face 'shadow))
                        track))
                (sort (my/music--library-tracks)
                      (lambda (a b) (string-collate-lessp (my/music--title a)
                                                          (my/music--title b) nil t)))))
     :annotate
     ,(lambda (track)
        ;; for (DISPLAY . VALUE) items consult passes the value
        (concat "  " (propertize (string-join
                                  (delq nil (list (emms-track-get track 'info-album)
                                                  (my/music--time (emms-track-get track 'info-playing-time))))
                                  " · ")
                                 'face 'shadow)))
     :action
     ,(lambda (track)
        (my/search--choose (my/music--title track) (my/search--track-options track)))))

(defvar my/search--source-artists
  `( :name "Artists" :narrow (?m . "Music") :category my-music
     :annotate ignore
     :enabled my/search--music-ready-p
     :items
     ,(lambda ()
        (let ((counts (make-hash-table :test #'equal)))
          (dolist (track (my/music--library-tracks))
            (cl-incf (gethash (my/music--artist track) counts 0)))
          (mapcar (lambda (artist)
                    (cons (concat artist "  "
                                  (propertize (my/music--plural (gethash artist counts) "song")
                                              'face 'shadow))
                          artist))
                  (sort (hash-table-keys counts) #'string-collate-lessp))))
     :action
     ,(lambda (artist)
        (my/search--choose artist (my/search--artist-options artist)))))

(defvar my/search--source-playlists
  `( :name "Playlists" :narrow (?m . "Music") :category my-music
     :annotate ignore
     :enabled ,(lambda () (and (fboundp 'my/music--playlists) (my/music--playlists)))
     :items
     ,(lambda ()
        (mapcar (lambda (file)
                  (cons (concat "≡ " (file-name-base file) "  "
                                (propertize (my/music--plural (my/music--playlist-size file) "track")
                                            'face 'shadow))
                        file))
                (my/music--playlists)))
     :action
     ,(lambda (file)
        (my/search--choose (file-name-base file) (my/search--playlist-options file)))))

;; quick: plain words for things that are commands underneath.  Type
;; "volume" (or "louder", "sound") and pick Volume for Up 5, Down 10,
;; Set volume...  Each entry is (NAME ALSO-MATCHES ITEMS), ITEMS being a
;; function returning menu items (see `my/menu'), or a command to run.

(defun my/search--vol (delta)
  (my/search--do (my/music-set-volume (+ my/music-volume delta))))

(defvar my/search-quick
  `(("Volume" "sound louder quieter loud quiet mute music"
     ,(lambda ()
        `(("Up 5" ,(my/search--vol 5))
          ("Up 10" ,(my/search--vol 10))
          ("Down 5" ,(my/search--vol -5))
          ("Down 10" ,(my/search--vol -10))
          ("Set volume…" my/music-set-volume)
          ("Mute" ,(my/search--do (my/music-set-volume 0))))))
    ("Music" "play pause song track next previous skip shuffle repeat lyrics output speakers headphones device"
     ,(lambda ()
        '(("Play / pause" my/music-toggle)
          ("Next song" my/music-next)
          ("Previous song" my/music-previous)
          ("Shuffle everything" my/music-shuffle-all)
          ("Shuffle on / off" my/music-toggle-shuffle)
          ("Repeat: cycle" my/music-cycle-repeat)
          ("Lyrics" my/music-lyrics)
          ("Audio output…" my/music-choose-output)
          ("Open the music page" my/music))))
    ("AirPods" "earbuds headphones noise cancellation anc transparency adaptive battery microphone mic"
     ,(lambda ()
        `(("Noise cancellation" ,(my/search--do (my/airpods-set-mode 'anc)))
          ("Transparency" ,(my/search--do (my/airpods-set-mode 'transparency)))
          ("Adaptive" ,(my/search--do (my/airpods-set-mode 'adaptive)))
          ("Noise control off" ,(my/search--do (my/airpods-set-mode 'off)))
          ("AirPods page (battery…)" my/airpods-page-toggle)
          ("Microphone…" my/audio-pick-mic)
          ("Connect" my/airpods-connect)
          ("Disconnect" my/airpods-disconnect))))
    ("Git" "commit push pull fetch branch stash source control"
     ,(lambda ()
        '(("Source Control panel" my/activity-git)
          ("Commit" my/git-commit)
          ("Push" my/git-push)
          ("Pull" my/git-pull)
          ("Sync (pull, then push)" my/git-sync)
          ("Fetch" my/git-fetch)
          ("Switch branch…" my/git-switch-branch)
          ("New branch…" my/git-new-branch)
          ("Stash changes…" my/git-stash)
          ("Pop the last stash" my/git-stash-pop))))
    ("Session" "workspace layout save load restore tabs"
     ,(lambda ()
        '(("Load a session…" my/session-pick-popup)
          ("Save this session as…" my/session-save))))
    ("Containers" "docker podman database postgres redis"
     ,(lambda ()
        '(("This project's containers (panel)" my/containers-panel-toggle)
          ("All containers (tab)" my/containers)
          ("Start this project's containers" my/containers-up)
          ("Stop this project's containers" my/containers-down))))
    ("Run" "build test cargo start launch"
     ,(lambda ()
        '(("Run…" my/run)
          ("Run the last one again" my/run-last)
          ("Build" my/run-build)
          ("Test" my/run-test)
          ("Run panel" my/run-panel-toggle))))
    ("Scratch" "new buffer untitled notes temp"
     ,(lambda ()
        `(("*scratch*" my/scratch)
          ("New scratch in this language" my/scratch-new)
          ("New scratch in…" ,(my/search--do (if (fboundp 'my/with-vertico)
                                                  (my/with-vertico #'my/scratch-new-in)
                                                (call-interactively #'my/scratch-new-in)))))))
    ("New project" "template create react rust cargo app service luhproc" my/new-project)
    ("Emacs Lisp scratch" "elisp scratch lisp eval" my/scratch-elisp)
    ("Theme" "colours colors look dark light" my/load-theme)
    ("Problems" "errors warnings diagnostics lint" my/problems-toggle-panel)
    ("Generated code" "build.rs out_dir codegen generated files" my/generated-pick)
    ("Settings" "preferences options config font indent tabs spaces pairs brackets drives"
     ,(lambda ()
        (cons '("Open Settings" my/settings-open)
              (mapcar (lambda (setting)
                        (list (format "%s › %s" (plist-get setting :section) (plist-get setting :title))
                              (let ((id (plist-get setting :id)))
                                (lambda () (interactive) (my/settings-open id)))))
                      (bound-and-true-p my/settings))))))
  "Quick entries for Search Everywhere: (NAME ALSO-MATCHES ITEMS-OR-COMMAND).")

(defun my/search--quick-items (items)
  "ITEMS without the ones whose command isn't loaded."
  (seq-filter (lambda (item)
                (pcase item
                  (`(,_ ,(and command (pred symbolp)) . ,_) (fboundp command))
                  (_ t)))
              items))

(defvar my/search--source-quick
  `( :name "Quick" :narrow ?q :category my-quick
     :items
     ,(lambda ()
        (mapcar (lambda (entry)
                  (concat (car entry) (propertize (concat "   " (cadr entry)) 'face 'shadow)))
                my/search-quick))
     :action
     ,(lambda (cand)
        (when-let ((entry (seq-find (lambda (e) (string-prefix-p (car e) cand)) my/search-quick)))
          (let ((what (nth 2 entry)))
            (if (and (symbolp what) (commandp what))
                (call-interactively what)
              (my/search--choose (car entry)
                                 (my/search--quick-items (funcall what)))))))))

(defvar my/search-sources
  '(my/search--source-tabs
    my/search--source-buffers
    my/search--source-recent
    my/search--source-files
    my/search--source-symbols
    my/search--source-run
    my/search--source-projects
    my/search--source-quick
    my/search--source-actions
    my/search--source-playlists
    my/search--source-artists
    my/search--source-songs)
  "What Search Everywhere looks through, in the order the groups show.")

;;; searching inside the project
;; ---------------------------------------------------------------------
;; SPC p SPC: only this project.  Its buffers, its files (recently opened
;; first), symbols across the whole project from the language server,
;; things to run (cargo tests included) and the text of every file.

(defun my/search--in-root-p (file)
  (and file my/search--root
       (string-prefix-p my/search--root (expand-file-name file))))

;; buffers

(defvar my/search-hidden-buffers
  '("\\`\\*lsp-log\\*" "\\`\\*NeoTree" "\\`\\*rust-analyzer" "::stderr\\*\\'"
    "\\`\\*Flycheck" "\\`\\*\\(Messages\\|Warnings\\|Compile-Log\\)\\*")
  "Buffers the project search leaves out (regexps on their names).")

(defvar my/search--source-project-buffers
  `( :name "Buffers" :narrow ?b :category buffer
     :history buffer-name-history
     ;; no preview: showing a terminal or panel buffer pops its window open
     :preview-key nil
     :state ,#'consult--buffer-state
     :items
     ,(lambda ()
        (consult--buffer-query :sort 'visibility
                               :directory my/search--root
                               :exclude (append my/search-hidden-buffers consult-buffer-filter)
                               :predicate #'my/search--project-buffer-p
                               :as #'consult--buffer-pair))))

(defun my/search--project-buffer-p (buffer)
  "Non-nil for BUFFER as part of a project: files, folders, terminals, logs.
Pages like Music or Services aren't, whatever folder they were opened from."
  (with-current-buffer buffer
    (or buffer-file-name
        (derived-mode-p 'dired-mode 'ghostel-mode 'vterm-mode 'shell-mode 'eshell-mode
                        'compilation-mode 'my/task-log-mode))))

;; files, the ones you opened lately first

(defun my/search--project-recent ()
  "Recently opened files of the project, relative to its root."
  (let (files)
    (dolist (file recentf-list (nreverse files))
      (when (my/search--in-root-p file)
        (push (file-relative-name (expand-file-name file) my/search--root) files)))))

(defvar my/search--source-project-files
  `( :name "Files" :narrow ?f :category file
     :state
     ,(lambda ()
        (let ((preview (consult--file-state)))
          (lambda (action cand)
            (funcall preview action
                     (and cand (expand-file-name cand my/search--root))))))
     :items
     ,(lambda ()
        (delete-dups (append (my/search--project-recent)
                             (my/search--project-files my/search--root))))))

;; symbols across the project, from the language server (lsp-mode)

(declare-function lsp-request-while-no-input "lsp-mode")
(declare-function lsp--uri-to-path "lsp-mode")
(defvar lsp-symbol-kinds)

(defun my/search--lsp-buffer ()
  "A buffer of the project with a language server running, or nil."
  (seq-find (lambda (buffer)
              (with-current-buffer buffer
                (and (bound-and-true-p lsp-mode)
                     (my/search--in-root-p buffer-file-name))))
            (cons my/search--origin (buffer-list))))

(defun my/search--symbol-query (input)
  ;; rust-analyzer only looks for types unless the query ends in #
  (if (derived-mode-p 'rust-mode 'rust-ts-mode)
      (concat input "#")
    input))

(defun my/search--lsp-get (object key)
  "KEY of a language server reply OBJECT (a hash table or a plist)."
  (if (hash-table-p object)
      (gethash (substring (symbol-name key) 1) object)
    (plist-get object key)))

(defun my/search--lsp-symbol (symbol)
  "SYMBOL from workspace/symbol as (DISPLAY FILE LINE COLUMN), or nil."
  (let* ((location (my/search--lsp-get symbol :location))
         (file (lsp--uri-to-path (my/search--lsp-get location :uri)))
         (start (my/search--lsp-get (my/search--lsp-get location :range) :start)))
    (when (and start (my/search--in-root-p file))
      (let ((line (1+ (my/search--lsp-get start :line)))
            (kind (alist-get (my/search--lsp-get symbol :kind) lsp-symbol-kinds ""))
            (container (my/search--lsp-get symbol :containerName)))
        (list (concat (my/search--lsp-get symbol :name) "  "
                      (propertize (string-join
                                   (delq nil (list (downcase kind)
                                                   (and (stringp container)
                                                        (not (string-empty-p container))
                                                        container)
                                                   (format "%s:%d" (file-relative-name file my/search--root)
                                                           line)))
                                   " · ")
                                  'face 'shadow))
              file line (my/search--lsp-get start :character))))))

(defun my/search--lsp-symbols (input)
  (when-let ((buffer (my/search--lsp-buffer)))
    (with-current-buffer buffer
      (let* ((non-essential t)   ; give up as soon as you type again
             (reply (ignore-errors
                      (lsp-request-while-no-input
                       "workspace/symbol" (list :query (my/search--symbol-query input))))))
        (when (sequencep reply)
          (my/search--rank-symbols
           input
           (mapcar (lambda (item) (cons (car item) (cdr item)))
                   (delq nil (mapcar #'my/search--lsp-symbol reply)))))))))

(defun my/search--rank-symbols (input symbols)
  "SYMBOLS with the names closest to INPUT first: exact, prefix, the rest."
  (let ((case-fold-search t))
    (cl-flet ((rank (symbol)
                (let ((name (car (split-string (car symbol) "  "))))
                  (cond ((string-equal-ignore-case name input) 0)
                        ((string-prefix-p input name t) 1)
                        ((string-search (downcase input) (downcase name)) 2)
                        (t 3)))))
      (sort symbols :key #'rank))))

(defun my/search--location-state ()
  "Preview and jump for candidates that are (FILE LINE COLUMN)."
  (let ((open (consult--temporary-files))
        (jump (consult--jump-state)))
    (lambda (action cand)
      (unless cand (funcall open))
      (funcall jump action
               (and cand
                    (consult--marker-from-line-column
                     (funcall (if (eq action 'return) #'consult--file-action open) (nth 0 cand))
                     (nth 1 cand) (or (nth 2 cand) 0)))))))

(defvar my/search--source-project-symbols
  `( :name "Symbols" :narrow ?s :category my-symbol
     :enabled ,(lambda () (my/search--lsp-buffer))
     :annotate ignore
     :state my/search--location-state
     :async ,(consult--dynamic-collection #'my/search--lsp-symbols :min-input 2 :highlight t)))

;; without a language server: the symbols of the file you came from
(defvar my/search--source-file-symbols
  (append (list :enabled (lambda () (and (not (my/search--lsp-buffer))
                                         (funcall (plist-get my/search--source-symbols :enabled)))))
          my/search--source-symbols))

;; things to run, cargo tests included

(defun my/search--cargo-tests ()
  "Each #[test] fn in the project as (NAME FILE LINE)."
  (when (and (file-exists-p (expand-file-name "Cargo.toml" my/search--root))
             (executable-find "rg"))
    (let ((default-directory my/search--root))
      (delq nil
            (mapcar (lambda (line)
                      (when (string-match "\\`\\(.*?\\):\\([0-9]+\\):\\(.+\\)\\'" line)
                        (list (match-string 3 line) (match-string 1 line)
                              (string-to-number (match-string 2 line)))))
                    (process-lines-ignore-status
                     "rg" "--no-heading" "--line-number" "--no-require-git" "--color=never"
                     "--multiline" "--only-matching" "--type" "rust" "--replace" "$1"
                     (concat "#\\[(?:tokio::|async_std::)?test[^\\]]*\\]\\s*"
                             "(?:#\\[[^\\]]*\\]\\s*)*(?:pub\\s+)?(?:async\\s+)?fn\\s+(\\w+)")))))))

(defvar my/search--source-project-run
  `( :name "Run" :narrow ?x :category my-run
     :enabled ,(lambda () (fboundp 'my/run-configs))
     :items
     ,(lambda ()
        (append
         (mapcar (lambda (spec)
                   (cons (concat (plist-get spec :name) "  "
                                 (propertize (my/run--command-string (plist-get spec :command))
                                             'face 'shadow))
                         spec))
                 (ignore-errors (my/run-configs my/search--root)))
         (mapcar (lambda (test)
                   (pcase-let ((`(,name ,file ,line) test))
                     (cons (concat "test " name "  "
                                   (propertize (format "%s:%d" file line) 'face 'shadow))
                           (list :name (concat "test " name) :source "cargo" :kind 'task
                                 :command (list "cargo" "test" name)
                                 :file (expand-file-name file my/search--root) :line line))))
                 (my/search--cargo-tests))))
     :annotate ,(lambda (spec) (and (eq (plist-get spec :kind) 'server)
                                    (propertize "  server" 'face 'success)))
     :action ,(lambda (spec) (my/run-spec spec my/search--root))))

;; the text of every file (ripgrep, as you type)

(defun my/search--source-text ()
  "A fresh text source (the ripgrep command is worked out per search)."
  (let ((builder (consult--ripgrep-make-builder (list "."))))
    (list :name "Text" :narrow ?t :category 'consult-grep
          :annotate #'ignore
          :state #'consult--grep-state
          :async (consult--process-collection builder
                   :transform (consult--grep-format builder)
                   :file-handler t))))

(defun my/search--project-sources ()
  (list 'my/search--source-project-buffers
        'my/search--source-project-files
        'my/search--source-project-symbols
        'my/search--source-file-symbols
        'my/search--source-project-run
        (my/search--source-text)))

;;; stepping through the kinds with TAB
;; ---------------------------------------------------------------------

(defun my/search--cycle (step)
  "Narrow to the next (STEP 1) or previous (STEP -1) kind; All sits between."
  (let* ((keys (cons nil (delete-dups (mapcar #'car (plist-get consult--narrow-config :keys)))))
         (index (or (cl-position consult--narrow keys) 0))
         (next (nth (mod (+ index step) (length keys)) keys)))
    (consult-narrow next)))

(defun my/search-next-kind ()
  (interactive)
  (my/search--cycle 1))

(defun my/search-previous-kind ()
  (interactive)
  (my/search--cycle -1))

(defvar-keymap my/search-map
  "TAB" #'my/search-next-kind
  "<tab>" #'my/search-next-kind
  "<backtab>" #'my/search-previous-kind
  "C-<return>" #'my/search-quick-exit
  "C-RET" #'my/search-quick-exit
  ;; /quick RET goes to Quick, like /quick SPC
  "RET" #'my/search-enter
  "<return>" #'my/search-enter)

;;; /kind and +.ext in the query
;; ---------------------------------------------------------------------

(defvar my/search--kinds nil
  "The sources of the search that's open, for /word.")

(defun my/search--kind-names (sources)
  "(KEY . NAME) for SOURCES: each one's name and its narrow label."
  (mapcan (lambda (source)
            (let* ((plist (if (symbolp source) (symbol-value source) source))
                   (narrow (plist-get plist :narrow))
                   (key (if (consp narrow) (car narrow) narrow)))
              (when key
                (delq nil (list (cons key (plist-get plist :name))
                                (and (consp narrow) (cons key (cdr narrow))))))))
          sources))

(defun my/search--kind-for (word sources)
  "The narrow key of the kind in SOURCES that WORD names, or nil.
Best first: the whole name, a whole word of it, the start of the name,
the start of a word; among equals, the one whose key is WORD's first
letter (/files: Project files, f, over Recent files, r)."
  (let* ((word (downcase word))
         (score (lambda (name)
                  (let ((name (downcase name))
                        (words (split-string (downcase name))))
                    (cond ((equal name word) 4)
                          ((member word words) 3)
                          ((string-prefix-p word name) 2)
                          ((seq-some (lambda (w) (string-prefix-p word w)) words) 1)
                          (t 0)))))
         (best nil) (best-score 0))
    (dolist (kind (my/search--kind-names sources))
      (let ((s (+ (* 2 (funcall score (cdr kind)))
                  (if (eq (car kind) (aref word 0)) 1 0))))
        (when (and (> (funcall score (cdr kind)) 0) (> s best-score))
          (setq best (car kind) best-score s))))
    best))

(defun my/search--slash-narrow ()
  "After \"/word \" at the start of the prompt: only that kind."
  (when (and my/search--kinds
             (string-match "\\`/\\([^ /]+\\) " (minibuffer-contents-no-properties)))
    (let ((word (match-string 1 (minibuffer-contents-no-properties)))
          (end (+ (minibuffer-prompt-end) (match-end 0))))
      (if-let ((key (my/search--kind-for word my/search--kinds)))
          (progn (delete-region (minibuffer-prompt-end) end)
                 (consult-narrow key))
        (message "No kind called %s (try /files, /buffers, /tabs, /music…)" word)))))

(defun my/search-enter ()
  "RET: on a bare \"/word\", go to that kind; otherwise pick as usual."
  (interactive)
  (let ((text (minibuffer-contents-no-properties)))
    (if-let ((key (and my/search--kinds
                       (string-match "\\`/\\([^ /]+\\)\\'" text)
                       (my/search--kind-for (match-string 1 text) my/search--kinds))))
        (progn (delete-minibuffer-contents)
               (consult-narrow key))
      (vertico-exit))))

(defun my/search--extension (pattern _index _total)
  "Orderless: +.el (or +el) keeps only what ends in .el."
  (when (string-match "\\`\\+\\.?\\([[:alnum:]_.-]+\\)\\'" pattern)
    ;; consult tags each result with hidden characters at its end
    (cons 'orderless-regexp
          (concat "\\." (regexp-quote (match-string 1 pattern))
                  consult--tofu-regexp "*\\'"))))

(defmacro my/search--with-query-tricks (sources &rest body)
  "Run BODY (a search over SOURCES) with /kind and +.ext understood."
  (declare (indent 1))
  `(let ((my/search--kinds ,sources)
         (orderless-style-dispatchers
          (cons #'my/search--extension (bound-and-true-p orderless-style-dispatchers))))
     (minibuffer-with-setup-hook
         (lambda ()
           (add-hook 'post-command-hook #'my/search--slash-narrow nil t)
           ;; for ‹ Back in the list a result opens
           (add-hook 'minibuffer-exit-hook
                     (lambda () (setq my/search--last (cons (minibuffer-contents-no-properties)
                                                            consult--narrow)))
                     nil t))
       ,@body)))

;;; the command
;; ---------------------------------------------------------------------

(defun my/search-everywhere (&optional narrow prompt initial)
  "Search tabs, buffers, files, symbols, projects, run configs, actions and music.
NARROW is a kind's letter to start in (?m music, ?f files...), PROMPT
replaces \"Search everywhere: \", INITIAL is text already typed."
  (interactive)
  (let* ((my/search--quick nil)
         (my/search--origin (if (minibufferp) (window-buffer (minibuffer-selected-window))
                              (current-buffer)))
         (my/search--root (my/search--project-root))
         (default-directory (or my/search--root default-directory))
         (my/search--last nil)
         (my/search--again (lambda (input kind) (my/search-everywhere kind prompt input))))
    (my/search--with-query-tricks my/search-sources
      (consult--multi my/search-sources
                      :prompt (or prompt "Search everywhere: ")
                      :keymap my/search-map
                      :initial initial
                      :initial-narrow narrow
                      :require-match t
                      :sort nil))))

(defun my/search--popup (fn)
  "Run FN in a wide vertico popup."
  (let ((vertico-posframe-width 110)
        (vertico-posframe-height 22)
        (vertico-count 20))
    (if (fboundp 'my/with-vertico)
        (my/with-vertico fn)
      (call-interactively fn))))

(defun my/search-everywhere-popup ()
  "`my/search-everywhere' in the vertico popup."
  (interactive)
  (my/search--popup #'my/search-everywhere))

(defun my/search-project (&optional narrow)
  "Search only the current project: buffers, files, symbols, run, text.
NARROW is a kind's letter to start in."
  (interactive)
  (let* ((my/search--quick nil)
         (my/search--origin (if (minibufferp) (window-buffer (minibuffer-selected-window))
                              (current-buffer)))
         (my/search--root (or (my/search--project-root)
                              (user-error "This tab has no project (SPC p o opens one)")))
         (my/search--root (file-name-as-directory (expand-file-name my/search--root)))
         (default-directory my/search--root)
         ;; the whole input goes to every group (no "#" prefix to type)
         (consult-async-split-style nil))
    (let ((sources (my/search--project-sources)))
      (my/search--with-query-tricks sources
        (consult--multi sources
                        :prompt (format "Search %s: "
                                        (file-name-nondirectory (directory-file-name my/search--root)))
                        :keymap my/search-map
                        :initial-narrow narrow
                        :require-match t
                        :sort nil)))))

(defun my/search-project-popup ()
  "`my/search-project' in the vertico popup."
  (interactive)
  (my/search--popup #'my/search-project))

(defun my/search-music ()
  "Search songs, artists and playlists, each with a list of what to do."
  (interactive)
  (when (fboundp 'my/music--ensure-library)
    (my/music--ensure-library))
  (my/search--popup #'my/search--music-1))

(defun my/search--music-1 ()
  (interactive)
  (my/search-everywhere ?m "Search music: "))

(with-eval-after-load 'vertico-multiform
  ;; the popup is chosen by the command the key ran, so list each entry point
  (dolist (command '(my/search-everywhere my/search-everywhere-popup
                    my/search-project my/search-project-popup
					  my/search-music my/search--music-1))
    (add-to-list 'vertico-multiform-commands (list command 'posframe))))

(with-eval-after-load 'evil
  (evil-define-key 'normal 'global
		   (kbd "<leader>SPC") #'my/search-everywhere-popup
		   (kbd "<leader>pSPC") #'my/search-project-popup
		   (kbd "<leader>m/") #'my/search-music)
  ;; on the music page / searches music the same way
  (with-eval-after-load 'my-music
    (evil-define-key 'normal my/music-mode-map "/" #'my/search-music)))

(with-eval-after-load 'which-key
  (which-key-add-key-based-replacements "SPC SPC" "search everywhere")
  (which-key-add-key-based-replacements "SPC p SPC" "search this project")
  (which-key-add-key-based-replacements "SPC m /" "search music"))

(provide 'my-search)

;;; my-search.el ends here
