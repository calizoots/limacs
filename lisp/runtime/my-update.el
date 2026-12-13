;;; runtime/my-update.el  -*- lexical-binding: t; -*-

;; Updates from the other machine: check, preview, then rebase on top

;; Every so often the config's repository is fetched quietly.  When
;; something new came in the echo area says so (once), and SPC g u shows
;; what updating would do before anything changes:
;;
;;   INCOMING           the commits that came in
;;   YOURS ON TOP       your commits, replayed after them (a rebase)
;;   YOUR UNSAVED WORK  stashed first, put back after
;;   conflicts          worked out with git merge-tree: nothing touched
;;
;; RET there updates: stash, rebase onto the upstream, pop.  A conflict
;; in the rebase stops in the git panel (Keep current / Take incoming /
;; Continue), and the stash waits until you're done.
;;
;; Any repository works (SPC g u in a project); the background check
;; watches `my/update-repos'.  It never asks for a password: a key
;; that isn't unlocked just means no check this time.
;;
;; Keys (the preview)
;; ---------------------------------------------------------------------
;;   RET  update (on a commit: show it)    d  the incoming changes
;;   s    the stashes (SPC g z anywhere)   g  check again     q  not now

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'my-git)

(declare-function evil-define-key "evil-core")
(declare-function evil-set-initial-state "evil-core")

(defvar my/update-repos (list user-emacs-directory)
  "Repositories checked for updates in the background.")

(defvar my/update-check-interval 3600
  "Seconds between background checks (nil: only once, at startup).")

(defvar my/update-check-delay 10
  "Seconds after startup before the first check.")

(defvar my/update--told (make-hash-table :test #'equal)
  "Repository root -> how many incoming commits it last had.")

(defvar my/update--timer nil)

;;; reading
;; ---------------------------------------------------------------------

(defun my/update--log (range)
  "Commits in RANGE (HEAD..@{u}), newest first, as plists."
  (mapcar (lambda (line)
            (pcase-let ((`(,hash ,subject ,time ,author) (split-string line "\x1f")))
              (list :hash hash :subject subject :author author
                    :ago (my/git--ago (string-to-number time)))))
          (split-string (or (my/git--out "log" "--format=%h%x1f%s%x1f%ct%x1f%an" range) "")
                        "\n" t)))

(defun my/update--dirty ()
  "Paths with work not in a commit: changed, staged or new."
  (let ((parts (split-string (or (my/git--out "status" "--porcelain=v1" "-z" "--untracked-files=all") "")
                             "\0" t))
        paths)
    (while parts
      (let ((p (pop parts)))
        (push (substring p 3) paths)
        ;; a rename or copy is followed by where it came from
        (when (memq (aref p 0) '(?R ?C)) (pop parts))))
    (nreverse paths)))

(defun my/update--conflicts (upstream)
  "Files rebasing onto UPSTREAM is expected to conflict in.
Worked out by git merge-tree, which touches nothing; `unknown' when
this git can't (older than 2.38)."
  (let ((result (my/git--call "merge-tree" "--write-tree" "--name-only" "--no-messages"
                              upstream "HEAD")))
    (pcase (car result)
      (0 nil)
      ;; the merged tree's id, then the conflicted files
      (1 (cdr (split-string (cdr result) "\n" t)))
      (_ 'unknown))))

(defun my/update--read (root)
  "What updating ROOT's branch from its upstream would do, as a plist."
  (let* ((default-directory root)
         (branch (string-trim (or (my/git--out "branch" "--show-current") "")))
         (upstream (when-let ((u (my/git--out "rev-parse" "--abbrev-ref" "--symbolic-full-name" "@{u}")))
                     (string-trim u))))
    (append
     (list :root root :branch (unless (string-empty-p branch) branch) :upstream upstream
           :op (my/git--operation))
     (when upstream
       (let* ((incoming (my/update--log "HEAD..@{u}"))
              (mine (my/update--log "@{u}..HEAD"))
              (dirty (my/update--dirty))
              (touched (when incoming
                         (split-string (or (my/git--out "diff" "--name-only" "HEAD...@{u}") "")
                                       "\n" t))))
         (list :incoming incoming :mine mine :dirty dirty
               ;; with nothing of yours on top it just moves up: nothing can clash
               :conflicts (and incoming mine (my/update--conflicts "@{u}"))
               :overlap (seq-intersection dirty touched)))))))

(defun my/update--name (root)
  "What to call ROOT in messages."
  (if (equal (file-truename root) (file-truename user-emacs-directory))
      "Config"
    (file-name-nondirectory (directory-file-name root))))

;;; the background check
;; ---------------------------------------------------------------------

(defun my/update--fetch (root then)
  "Fetch ROOT's remotes quietly, then call THEN (on success only)."
  (let* ((default-directory root)
         (process-environment (my/git--environment))
         ;; a timer never pops up a password window: no unlocked key, no check
         (process-environment (if (getenv "GIT_SSH_COMMAND") process-environment
                                (cons "GIT_SSH_COMMAND=ssh -o BatchMode=yes" process-environment))))
    (make-process
     :name "git-update-check" :noquery t :connection-type 'pipe
     :buffer nil :command (append '("git") my/git--global-args '("fetch" "--quiet"))
     :sentinel (lambda (proc _)
                 (when (and (not (process-live-p proc)) (eq 0 (process-exit-status proc)))
                   (funcall then))))))

(defun my/update--tell (root loud)
  "Say when ROOT has more incoming commits than last time (LOUD: always)."
  (let* ((default-directory root)
         (n (string-to-number (or (my/git--out "rev-list" "--count" "HEAD..@{u}") "0")))
         (before (gethash root my/update--told 0)))
    (puthash root n my/update--told)
    (my/git--render-root root)
    (cond ((and (> n 0) (or loud (> n before)))
           (message "%s: %d new from %s  (SPC g u to look)"
                    (my/update--name root) n
                    (string-trim (or (my/git--out "rev-parse" "--abbrev-ref" "@{u}") "upstream"))))
          (loud (message "%s is up to date" (my/update--name root))))))

(defun my/update-check (&optional roots loud)
  "Fetch ROOTS (or `my/update-repos') quietly and say if anything came in.
Called by hand, it says so when there's nothing too (LOUD)."
  (interactive (list nil t))
  (dolist (dir (or roots my/update-repos))
    (when-let ((root (and (file-directory-p dir) (my/git-root (expand-file-name dir)))))
      (unless (gethash root my/git--busy)
        (my/update--fetch root (lambda () (my/update--tell root loud)))))))

(defun my/update-start ()
  "Check `my/update-repos' soon, then every `my/update-check-interval'."
  (when (timerp my/update--timer) (cancel-timer my/update--timer))
  (setq my/update--timer
        (run-at-time my/update-check-delay my/update-check-interval #'my/update-check)))

;;; the preview
;; ---------------------------------------------------------------------

(defvar-local my/update--root nil "The repository this preview is about.")
(defvar-local my/update--data nil "What `my/update--read' said.")
(defvar-local my/update--checking nil "Non-nil while fetching for this preview.")

(define-derived-mode my/update-mode special-mode "Update"
  "What updating would do, before it does it."
  (setq truncate-lines t))

(defun my/update--pick-root ()
  "The repository SPC g u is about: this one when it has news, else one
that has, else this one, else the config."
  (let ((here (ignore-errors (my/git-root)))
        (news (lambda (root) (> (gethash root my/update--told 0) 0))))
    (or (and here (funcall news here) here)
        (seq-find news (hash-table-keys my/update--told))
        here
        (my/git-root user-emacs-directory))))

(defvar my/update-width 76 "Columns the Update and Stashes panels take on the right.")

(defvar my/update-keys "RET update  d incoming  s stashes  g check again  q close"
  "The Update panel's keys, for its title bar.")

(defun my/update--panel (buffer)
  "Show BUFFER as a panel in the right column (title bar and all), and go there."
  (let ((window (or (get-buffer-window buffer)
                    (display-buffer-in-side-window
                     buffer `((side . right) (slot . 1) (window-width . ,my/update-width))))))
    (select-window window)
    (when (fboundp 'my/panel-decorate) (my/panel-decorate))
    (when (fboundp 'my/activity-render) (my/activity-render))
    window))

(defun my/update-close ()
  "Close this panel."
  (interactive)
  (if (fboundp 'my/panel-close) (my/panel-close) (quit-window)))

(defun my/update ()
  "Show what updating would do (this repository, or the one with news).
RET there updates."
  (interactive)
  (let ((root (or (my/update--pick-root) (user-error "Not in a git repository")))
        (buffer (get-buffer-create "*update*")))
    (with-current-buffer buffer
      (unless (derived-mode-p 'my/update-mode) (my/update-mode))
      (setq my/update--root root
            default-directory root)
      (my/update-refresh t))
    (my/update--panel buffer)))

(defun my/update-refresh (&optional fetch)
  "Read the repository again and redraw (FETCH: fetch first, in the background)."
  (interactive (list t))
  (setq my/update--data (my/update--read my/update--root))
  (my/update--render)
  (when (and fetch (not my/update--checking))
    (let ((buffer (current-buffer)) (root my/update--root))
      (setq my/update--checking t)
      (my/update--render)
      (my/update--fetch root
                        (lambda ()
                          (puthash root (length (plist-get (my/update--read root) :incoming))
                                   my/update--told)
                          (when (buffer-live-p buffer)
                            (with-current-buffer buffer
                              (setq my/update--checking nil)
                              (my/update-refresh)))))
      ;; a fetch that fails never calls back: stop saying "checking"
      (run-at-time 30 nil (lambda ()
                            (when (buffer-live-p buffer)
                              (with-current-buffer buffer
                                (when my/update--checking
                                  (setq my/update--checking nil)
                                  (my/update--render)))))))))

(defun my/update--section (title count &optional note)
  (insert "\n " (propertize title 'face 'my/git-section))
  (when count (insert "  " (propertize (number-to-string count) 'face 'my/git-badge)))
  (when note (insert "    " (propertize note 'face 'my/git-dim)))
  (insert "\n"))

(defun my/update--commit-row (c)
  (let ((start (point)))
    (insert "   " (propertize (plist-get c :hash) 'face 'my/git-dim) "  "
            (plist-get c :subject) "  "
            (propertize (concat (plist-get c :ago) " · " (plist-get c :author)) 'face 'my/git-dim)
            "\n")
    (put-text-property start (point) 'my/update-commit c)))

(defun my/update--render ()
  "Draw the preview from `my/update--data'."
  (let* ((inhibit-read-only t)
         (d my/update--data)
         (line (line-number-at-pos))
         (incoming (plist-get d :incoming))
         (mine (plist-get d :mine))
         (dirty (plist-get d :dirty))
         (conflicts (plist-get d :conflicts))
         (overlap (plist-get d :overlap))
         (op (plist-get d :op)))
    (erase-buffer)
    ;; the title bar says UPDATE: here, which repository
    (insert "\n " (propertize (abbreviate-file-name my/update--root) 'face 'my/git-dim) "\n")
    (cond
     ((not (plist-get d :branch))
      (insert "\n   Not on a branch: nothing to update.\n"))
     ((not (plist-get d :upstream))
      (insert "\n   " (plist-get d :branch)
              " doesn't follow a remote branch: nothing to update from.\n"))
     (t
      (insert " " (propertize (plist-get d :branch) 'face 'my/git-section)
              (propertize (concat " ← " (plist-get d :upstream)) 'face 'my/git-dim)
              (if my/update--checking (propertize "   checking…" 'face 'my/git-dim) "")
              "\n")
      (when op
        (insert "\n " (propertize (format "A %s is going on: finish it in the git panel (SPC g s) first."
                                          (cadr (my/git--op-words op)))
                                  'face 'my/git-conflict)
                "\n"))
      (if (null incoming)
          (insert "\n   " (propertize "✓ Up to date" 'face 'my/git-added) "\n")
        (my/update--section "INCOMING" (length incoming))
        (mapc #'my/update--commit-row incoming)
        (when mine
          (my/update--section "YOURS ON TOP" (length mine) "replayed after them")
          (mapc #'my/update--commit-row mine))
        (when dirty
          (my/update--section "YOUR UNSAVED WORK" (length dirty) "stashed first, put back after")
          (dolist (path (seq-take dirty 12))
            (insert "   " (if (member path overlap)
                              (propertize path 'face 'my/git-conflict)
                            (propertize path 'face 'my/git-dim))
                    "\n"))
          (when (> (length dirty) 12)
            (insert (propertize (format "   … and %d more\n" (- (length dirty) 12)) 'face 'my/git-dim))))
        (insert "\n")
        (cond ((null mine)
               (insert "   " (propertize "✓ Nothing of yours to replay: your branch just moves up"
                                         'face 'my/git-added)
                       "\n"))
              ((eq conflicts 'unknown)
               (insert "   " (propertize "? Can't tell about conflicts (git 2.38 or newer can)"
                                         'face 'my/git-dim)
                       "\n"))
              (conflicts
               (insert "   " (propertize (format "⚠ %d %s expected: %s"
                                                 (length conflicts)
                                                 (if (cdr conflicts) "conflicts" "conflict")
                                                 (string-join conflicts ", "))
                                         'face 'my/git-conflict)
                       "\n"
                       (propertize "     you'd resolve them in the git panel, commit by commit\n"
                                   'face 'my/git-dim)))
              (t (insert "   " (propertize "✓ No conflicts expected" 'face 'my/git-added) "\n")))
        (when overlap
          (insert "   " (propertize (format "⚠ The update also changes %s: putting your work back may clash"
                                           (string-join overlap ", "))
                                   'face 'my/git-conflict)
                  "\n"
                  (propertize "     if it does, a copy stays in the stash\n" 'face 'my/git-dim))))))
    (goto-char (point-min))
    (forward-line (1- line))))

(defun my/update-ret ()
  "On a commit: show it.  Anywhere else: update."
  (interactive)
  (if-let ((c (get-text-property (point) 'my/update-commit)))
      (my/git--show (format "%s  %s" (plist-get c :hash) (plist-get c :subject))
                    my/update--root (list "show" "--stat" "-p" (plist-get c :hash)))
    (my/update-run)))

(defun my/update-show-incoming ()
  "Everything the incoming commits change, as one diff."
  (interactive)
  (my/git--show (format "Incoming: %s ← %s" (plist-get my/update--data :branch)
                        (plist-get my/update--data :upstream))
                my/update--root (list "diff" "--stat" "-p" "HEAD...@{u}")))

;;; updating
;; ---------------------------------------------------------------------

(defun my/update--stash-ref (message)
  "The stash@{N} saved as MESSAGE, or nil."
  (seq-some (lambda (line)
              (pcase-let ((`(,ref ,subject) (split-string line "\x1f")))
                (and (string-suffix-p (concat ": " message) subject) ref)))
            (split-string (or (my/git--out "stash" "list" "--format=%gd%x1f%gs") "") "\n" t)))

(defun my/update-run ()
  "Update: stash unsaved work, rebase onto the upstream, put the work back."
  (interactive)
  (let* ((root my/update--root)
         (d my/update--data)
         (conflicts (plist-get d :conflicts)))
    (unless (plist-get d :incoming) (user-error "Nothing to update"))
    (when (plist-get d :op)
      (user-error "Finish the %s going on first (SPC g s)" (cadr (my/git--op-words (plist-get d :op)))))
    (when (and (consp conflicts)
               (not (y-or-n-p (format "%d %s expected.  Update anyway? "
                                      (length conflicts) (if (cdr conflicts) "conflicts" "conflict")))))
      (user-error "Not updated"))
    ;; what's only in a buffer isn't in the stash: save it first
    (save-some-buffers nil (lambda () (and buffer-file-name
                                           (string-prefix-p (file-truename root) (file-truename buffer-file-name)))))
    (let ((default-directory root)
          (stash (when (my/update--dirty)
                   (format "before update %s" (format-time-string "%-d %b %H:%M:%S")))))
      (when stash (my/git--do "stash" "push" "--include-untracked" "-m" stash))
      (my/git--async root "Updating…" (list "rebase" "@{u}")
                     (lambda (ok) (my/update--after root ok stash)))
      (my/git--revert-after root))))

(defun my/update--after (root ok stash)
  "The rebase in ROOT ended (OK or not): put STASH back, say how it went."
  (let ((default-directory root)
        (waiting (when stash (format "  Your unsaved work waits in the stash \"%s\"." stash))))
    (cond
     ((not ok)
      (if (my/git--operation)
          (message "Update stopped on conflicts: resolve them in the git panel, then Continue.%s"
                   (or waiting ""))
        (message "Update failed ($ in the git panel says why).%s" (or waiting ""))))
     ((not stash) (message "Updated"))
     (t
      (let ((ref (my/update--stash-ref stash)))
        (cond ((and ref (eq 0 (car (my/git--call "stash" "pop" ref))))
               (message "Updated, and your unsaved work is back"))
              ((my/git--out "diff" "--name-only" "--diff-filter=U")
               (message "Updated.  Your work came back with conflicts: resolve them in the git panel (a copy stays in the stash)"))
              (t (message "Updated, but your work didn't go back.%s" waiting))))))
    (puthash root (string-to-number (or (my/git--out "rev-list" "--count" "HEAD..@{u}") "0"))
             my/update--told)
    (when-let ((buffer (get-buffer "*update*")))
      (with-current-buffer buffer
        (when (equal my/update--root root) (my/update-refresh))))))

;;; stashes
;; ---------------------------------------------------------------------
;; Every stash with what it holds and how old it is, in a panel on the
;; right (SPC g z, or s in the preview).  RET shows one in the code
;; area; a applies it and keeps it, p pops it, D drops it (after
;; asking), r renames it.

(defvar-local my/stashes--root nil "The repository whose stashes these are.")

(defvar my/stashes-keys "RET show  a apply  p pop  D drop  r rename  g refresh  q close"
  "The Stashes panel's keys, for its title bar.")

(define-derived-mode my/stashes-mode special-mode "Stashes"
  "The stashes of a repository."
  (setq truncate-lines t))

(defun my/stashes--read (root)
  "ROOT's stashes, newest first: plists of :ref :subject :ago :files."
  (let ((default-directory root))
    (mapcar (lambda (line)
              (pcase-let ((`(,ref ,subject ,time) (split-string line "\x1f")))
                (list :ref ref :subject subject
                      :ago (my/git--ago (string-to-number time))
                      :files (split-string (or (my/git--out "stash" "show" "--name-only"
                                                            "--include-untracked" ref)
                                               "")
                                           "\n" t))))
            (split-string (or (my/git--out "stash" "list" "--format=%gd%x1f%gs%x1f%ct") "") "\n" t))))

(defun my/stashes--label (subject)
  "\"On main: before update\" -> \"before update  (main)\"."
  (if (string-match "\\`\\(?:On\\|WIP on\\) \\([^:]+\\): \\(.*\\)\\'" subject)
      (format "%s  (%s)" (match-string 2 subject) (match-string 1 subject))
    subject))

(defun my/stashes (&optional root)
  "List the stashes of ROOT (this repository, or the one being updated)."
  (interactive)
  (let ((root (or root
                  (and (derived-mode-p 'my/update-mode) my/update--root)
                  (ignore-errors (my/git-root))
                  (user-error "Not in a git repository")))
        (buffer (get-buffer-create "*stashes*")))
    (with-current-buffer buffer
      (unless (derived-mode-p 'my/stashes-mode) (my/stashes-mode))
      (setq my/stashes--root root
            default-directory root)
      (my/stashes-refresh))
    (my/update--panel buffer)))

(defun my/stashes-refresh ()
  "Read the stashes again and redraw."
  (interactive)
  (let ((inhibit-read-only t)
        (line (line-number-at-pos))
        (stashes (my/stashes--read my/stashes--root)))
    (erase-buffer)
    ;; the title bar says STASHES: here, whose and how many
    (insert "\n " (propertize (abbreviate-file-name my/stashes--root) 'face 'my/git-dim)
            (if stashes (concat "  " (propertize (number-to-string (length stashes)) 'face 'my/git-badge)) "")
            "\n\n")
    (if (null stashes)
        (insert "   " (propertize "No stashes" 'face 'my/git-dim) "\n")
      (dolist (s stashes)
        (let ((start (point))
              (n (length (plist-get s :files))))
          (insert "   " (propertize (plist-get s :ref) 'face 'my/git-dim) "  "
                  (my/stashes--label (plist-get s :subject)) "  "
                  (propertize (format "%d %s · %s" n (if (= n 1) "file" "files") (plist-get s :ago))
                              'face 'my/git-dim)
                  "\n")
          (put-text-property start (point) 'my/stash s))))
    (goto-char (point-min))
    (forward-line (1- line))
    (unless (get-text-property (point) 'my/stash)
      (when-let ((first (text-property-not-all (point-min) (point-max) 'my/stash nil)))
        (goto-char first)))))

(defun my/stashes--at ()
  (or (get-text-property (point) 'my/stash) (user-error "Not on a stash")))

(defun my/stashes-show ()
  "Show the stash at point in the code area."
  (interactive)
  (let ((s (my/stashes--at)))
    (my/git--show (my/stashes--label (plist-get s :subject)) my/stashes--root
                  (list "stash" "show" "-p" "--include-untracked" (plist-get s :ref)))))

(defun my/stashes--then (what)
  "After WHAT changed the files: reload them, redraw everything."
  (my/git--revert-after my/stashes--root)
  (my/git--render-root my/stashes--root)
  (my/stashes-refresh)
  (message "%s" what))

(defun my/stashes-apply ()
  "Put the stash at point's changes back, keeping the stash."
  (interactive)
  (let ((s (my/stashes--at)) (default-directory my/stashes--root))
    (my/git--do "stash" "apply" (plist-get s :ref))
    (my/stashes--then "Applied (the stash is kept)")))

(defun my/stashes-pop ()
  "Put the stash at point's changes back and drop it."
  (interactive)
  (let ((s (my/stashes--at)) (default-directory my/stashes--root))
    (my/git--do "stash" "pop" (plist-get s :ref))
    (my/stashes--then "Popped")))

(defun my/stashes-drop ()
  "Throw the stash at point away, after asking."
  (interactive)
  (let ((s (my/stashes--at)) (default-directory my/stashes--root))
    (when (yes-or-no-p (format "Drop \"%s\" for good? " (my/stashes--label (plist-get s :subject))))
      (my/git--do "stash" "drop" (plist-get s :ref))
      (my/stashes-refresh)
      (my/git--render-root my/stashes--root))))

(defun my/stashes-rename (name)
  "Call the stash at point NAME (it moves to the top of the list)."
  (interactive (list (read-string "New name: "
                                  (car (split-string (my/stashes--label (plist-get (my/stashes--at) :subject))
                                                     "  (")))))
  (let* ((s (my/stashes--at)) (default-directory my/stashes--root)
         (commit (string-trim (my/git--do "rev-parse" (plist-get s :ref)))))
    (when (string-empty-p (string-trim name)) (user-error "No name"))
    ;; git can't rename one: store the same stash again under the new name, then drop the old
    (my/git--do "stash" "store" "-m" (string-trim name) commit)
    (my/git--do "stash" "drop" (my/stashes--ref-after-store (plist-get s :ref)))
    (my/stashes-refresh)
    (my/git--render-root my/stashes--root)))

(defun my/stashes--ref-after-store (ref)
  "Where REF (stash@{N}) is after one more stash went on top."
  (if (string-match "\\`stash@{\\([0-9]+\\)}\\'" ref)
      (format "stash@{%d}" (1+ (string-to-number (match-string 1 ref))))
    ref))

;;; keys
;; ---------------------------------------------------------------------

(define-key my/update-mode-map (kbd "RET") #'my/update-ret)
(define-key my/update-mode-map "d" #'my/update-show-incoming)
(define-key my/update-mode-map "g" #'my/update-refresh)
(define-key my/update-mode-map "s" #'my/stashes)
(define-key my/stashes-mode-map (kbd "RET") #'my/stashes-show)
(define-key my/stashes-mode-map "a" #'my/stashes-apply)
(define-key my/stashes-mode-map "p" #'my/stashes-pop)
(define-key my/stashes-mode-map "D" #'my/stashes-drop)
(define-key my/stashes-mode-map "r" #'my/stashes-rename)
(define-key my/stashes-mode-map "g" #'my/stashes-refresh)

(with-eval-after-load 'evil
  (evil-set-initial-state 'my/update-mode 'normal)
  (evil-define-key 'normal my/update-mode-map
    (kbd "RET") #'my/update-ret
    (kbd "<return>") #'my/update-ret
    "d" #'my/update-show-incoming
    "g" #'my/update-refresh
    "s" #'my/stashes
    "q" #'my/update-close)
  (evil-set-initial-state 'my/stashes-mode 'normal)
  (evil-define-key 'normal my/stashes-mode-map
    (kbd "RET") #'my/stashes-show
    (kbd "<return>") #'my/stashes-show
    "a" #'my/stashes-apply
    "p" #'my/stashes-pop
    "D" #'my/stashes-drop
    "r" #'my/stashes-rename
    "g" #'my/stashes-refresh
    "q" #'my/update-close)
  (evil-define-key 'normal 'global
    (kbd "<leader>gu") #'my/update
    (kbd "<leader>gz") #'my/stashes))

(with-eval-after-load 'which-key
  (which-key-add-key-based-replacements "SPC g u" "update (preview)")
  (which-key-add-key-based-replacements "SPC g z" "stashes"))

(unless noninteractive (my/update-start))

(provide 'my-update)

;;; my-update.el ends here
