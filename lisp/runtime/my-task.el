;;; runtime/my-task.el  -*- lexical-binding: t; -*-

;; background processes with a combined log

;; A task is one execution of a command.  Its stdout and stderr are written
;; to a single log buffer (stderr in red); stderr also goes to its own
;; buffer.  Emacs starts each one as a session and process-group leader
;; (its pid is the group's id), so stopping one stops whatever it
;; spawned too (npm -> node, cargo -> binary, ...):
;;
;;   stop      SIGTERM to the group; until nothing in it is left, and
;;             SIGKILL to what still is after `my/task-stop-timeout' (even
;;             when the leader already went: npm quits, node lingers).
;;             A group is only signalled while it still exists, so a
;;             reused pid is never hit.
;;   restart   the new run waits until the old one is entirely gone
;;             (a server's port is free again) before it starts.

(require 'cl-lib)
(require 'seq)
(require 'compile)
(require 'ansi-color)

;;; State

(cl-defstruct (my/task (:constructor my/task--create))
  id
  name
  command
  directory
  process
  buffer          ; combined stdout + stderr log
  error-buffer    ; stderr only
  status          ; pending running succeeded failed cancelled
  exit-code
  started-at
  finished-at
  on-success
  on-failure
  project         ; project root this task belongs to, or nil
  kind            ; `task' (runs and exits) or `server' (long-running)
  url             ; first local URL seen in the output
  group           ; its process group (= its pid), once started
  stopping)       ; non-nil while a stop waits for the group to go

(defvar my/task--next-id 0
  "Next task execution ID.")

(defvar my/task--registry (make-hash-table :test #'eql)
  "Registry of task executions, indexed by ID.")

(defvar my/task-changed-hook nil
  "Hook run with one argument, the task, whenever a task's status changes.")

(defvar my/task-stop-timeout 3
  "Seconds to wait after SIGTERM before killing a task with SIGKILL.")

(defvar my/task-keep-finished 300
  "Seconds a finished task (and its log buffers) stays in memory.
A log that is on screen stays until it isn't.  Running the same command
again drops the old run straight away.")

(defvar my/task-environment
  '("FORCE_COLOR=1" "CLICOLOR_FORCE=1" "CARGO_TERM_COLOR=always" "TERM=xterm-256color")
  "Extra environment for tasks, so tools keep their colors.")

(defface my/task-stderr '((t :inherit error :weight normal))
  "Face for stderr lines in a task log.")

(defface my/task-meta '((t :inherit shadow :slant italic))
  "Face for the header and footer lines of a task log.")

;;; Internal helpers

(defun my/task--changed (task)
  (run-hook-with-args 'my/task-changed-hook task))

(defun my/task--set-status (task status)
  "Set TASK's STATUS."
  (setf (my/task-status task) status)
  (my/task--changed task))

(defun my/task-duration (task)
  "Seconds TASK has been running, or ran for."
  (when (my/task-started-at task)
    (float-time (time-subtract (or (my/task-finished-at task) (current-time))
                               (my/task-started-at task)))))

(defun my/task-format-duration (seconds)
  (cond ((null seconds) "")
        ((< seconds 10) (format "%.1fs" seconds))
        ((< seconds 60) (format "%ds" seconds))
        ((< seconds 3600) (format "%dm %02ds" (/ seconds 60) (mod (round seconds) 60)))
        (t (format "%dh %02dm" (/ seconds 3600) (/ (mod (round seconds) 3600) 60)))))

(defvar-local my/task--stderr-ansi nil
  "ANSI color state for the stderr stream of this log buffer.")

(defconst my/task--url-regexp
  "https?://\\(?:localhost\\|127\\.0\\.0\\.1\\|0\\.0\\.0\\.0\\|\\[::1?\\]\\|[a-z0-9.-]+\\.local\\)\\(?::[0-9]+\\)?[^][ \t\n\"'<>]*")

(defun my/task--insert (task string &optional face)
  "Append STRING to TASK's log, optionally with FACE.
Windows (and the buffer's own point) that were at the end keep following."
  (let ((buf (my/task-buffer task)))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (let* ((inhibit-read-only t)
               (string (replace-regexp-in-string "\r\n" "\n" string))
               (string (replace-regexp-in-string "\r" "\n" string))
               (text (if (eq face 'my/task-stderr)
                         (let ((ansi-color-context my/task--stderr-ansi))
                           (prog1 (ansi-color-apply string)
                             (setq my/task--stderr-ansi ansi-color-context)))
                       (ansi-color-apply string)))
               (at-end (= (point) (point-max)))
               (following (seq-filter (lambda (w) (= (window-point w) (point-max)))
                                      (get-buffer-window-list buf nil t))))
          (when face
            (add-face-text-property 0 (length text) face t text))
          (save-excursion
            (goto-char (point-max))
            (insert text))
          (when at-end (goto-char (point-max)))
          (dolist (w following) (set-window-point w (point-max)))
          (unless (or face (my/task-url task))
            (let ((plain (substring-no-properties text)))
              (when (string-match my/task--url-regexp plain)
                (setf (my/task-url task)
                      (replace-regexp-in-string "[.,;:)]+\\'" "" (match-string 0 plain)))
                (my/task--changed task)))))))))

(defun my/task--finish (task status exit-code)
  "Finalize TASK with STATUS and EXIT-CODE."
  (unless (memq (my/task-status task)
                '(succeeded failed cancelled))
    (setf (my/task-status task) status
          (my/task-exit-code task) exit-code
          (my/task-finished-at task) (current-time))

    (my/task--insert
     task
     (format "\n%s · %s\n"
             (pcase status
               ('succeeded "✓ finished")
               ('cancelled "■ stopped")
               (_ (if exit-code (format "✗ exited with code %d" exit-code) "✗ failed")))
             (my/task-format-duration (my/task-duration task)))
     'my/task-meta)
    (my/task--changed task)

    (let ((callback
           (if (eq status 'succeeded)
               (my/task-on-success task)
             (my/task-on-failure task))))
      (when callback
        (condition-case err
            (funcall callback task)
          (error
           (message "Task callback error: %S" err)))))))

(defun my/task--sentinel (process _event)
  "Handle PROCESS completion."
  (when (memq (process-status process) '(exit signal))
    ;; drain stderr before writing the footer
    (when-let ((err-proc (process-get process 'my/task-stderr)))
      (while (and (process-live-p err-proc)
                  (accept-process-output err-proc 0.05)))
      (delete-process err-proc))
    (when-let ((task (process-get process 'my/task)))
      (let* ((code (process-exit-status process))
             (status (if (and (eq (process-status process) 'exit)
                              (zerop code))
                         'succeeded
                       'failed)))
        (my/task--finish task status code)))))

;;; Public API

(cl-defun my/task-start (&key name command directory
                              on-success on-failure
                              project kind wait-for)
  "Start an asynchronous task.

COMMAND must be a list of strings.
DIRECTORY defaults to `default-directory'.
PROJECT is the project root the task belongs to; KIND is `task' or `server'.
WAIT-FOR is tasks being stopped: this one starts once they're gone.

Return the task object."
  (unless (and (listp command)
               (stringp (car command))
               (cl-every #'stringp command))
    (user-error "COMMAND must be a nonempty list of strings"))

  (let* ((id (cl-incf my/task--next-id))
         (name (or name (car command)))
         (directory (expand-file-name
                     (or directory default-directory)))
         (buffer (generate-new-buffer
                  (format "*task:%s:%d*" name id)))
         (error-buffer (generate-new-buffer
                        (format " *task:%s:%d:stderr*" name id) t))
         (task (my/task--create
                :id id
                :name name
                :command command
                :directory directory
                :buffer buffer
                :error-buffer error-buffer
                :status 'pending
                :on-success on-success
                :on-failure on-failure
                :project project
                :kind (or kind 'task))))

    (puthash id task my/task--registry)

    (with-current-buffer buffer
      (when (fboundp 'my/task-log-mode) (my/task-log-mode))
      (setq-local my/task--id id)
      (let ((inhibit-read-only t))
        (insert (propertize (format "$ %s\n  in %s\n\n"
                                    (mapconcat #'shell-quote-argument command " ")
                                    (abbreviate-file-name directory))
                            'face 'my/task-meta))))

    (if (seq-every-p #'my/task-stopped-p wait-for)
        (my/task--launch task)
      (my/task--insert task "waiting for the previous run to stop…\n" 'my/task-meta)
      (my/task--launch-when-stopped task wait-for))
    task))

(defun my/task--launch-when-stopped (task others)
  "Start TASK once every one of OTHERS has stopped (at most a few seconds)."
  (let ((deadline (+ (float-time) my/task-stop-timeout 3))
        (timer nil))
    (setq timer
          (run-at-time 0.1 0.1
                       (lambda ()
                         (cond ((not (eq (my/task-status task) 'pending))
                                (cancel-timer timer))      ; stopped while waiting
                               ((or (seq-every-p #'my/task-stopped-p others)
                                    (> (float-time) deadline))
                                (cancel-timer timer)
                                (my/task--launch task))))))))

(defun my/task--launch (task)
  "Start TASK's process (it's `pending')."
  (let ((id (my/task-id task))
        (error-buffer (my/task-error-buffer task)))
    (condition-case err
        (let* ((default-directory (file-name-as-directory (my/task-directory task)))
               (process-environment (append my/task-environment process-environment))
               (err-proc
                (make-pipe-process
                 :name (format "task-%d-stderr" id)
                 :noquery t
                 :filter (lambda (_proc string)
                           (when (buffer-live-p error-buffer)
                             (with-current-buffer error-buffer
                               (save-excursion
                                 (goto-char (point-max))
                                 (insert string))))
                           (my/task--insert task string 'my/task-stderr))
                 :sentinel #'ignore))
               (process
                (make-process
                 :name (format "task-%d" id)
                 :buffer (my/task-buffer task)
                 :stderr err-proc
                 :command (my/task-command task)
                 :noquery t
                 :connection-type 'pipe
                 :filter (lambda (_proc string) (my/task--insert task string))
                 :sentinel #'my/task--sentinel)))
          (setf (my/task-process task) process
                (my/task-group task) (process-id process)
                (my/task-started-at task) (current-time))
          (process-put process 'my/task task)
          (process-put process 'my/task-stderr err-proc)
          (my/task--set-status task 'running)
          (my/task--forget-replaced task))
      (error
       (my/task--insert task (format "Failed to start: %s\n" (error-message-string err))
                        'my/task-stderr)
       (my/task--finish task 'failed nil)))))

(defun my/task-live-p (task)
  (eq (my/task-status task) 'running))

;;; stopping: the whole process group, and only it

(defun my/task--group-exists-p (group)
  "Whether anything is left in process GROUP (signal 0 only asks)."
  (and group (zerop (signal-process (- group) 0))))

(defun my/task--group-is-ours-p (group)
  "Whether GROUP is still a task's: a live process leads or belongs to a
group and session both numbered GROUP (what Emacs made it), so a pid
reused by something else since is never signalled."
  (seq-some (lambda (pid)
              (let ((attrs (process-attributes pid)))
                (and (eql (alist-get 'pgrp attrs) group)
                     (eql (alist-get 'sess attrs) group)
                     (not (equal (alist-get 'state attrs) "Z")))))
            (list-system-processes)))

(defun my/task--signal-group (group signal)
  (when (and group (my/task--group-exists-p group) (my/task--group-is-ours-p group))
    (ignore-errors (signal-process (- group) signal))))

(defun my/task-stopped-p (task)
  "Whether nothing of TASK runs any more (its whole group is gone)."
  (and (not (my/task-stopping task))
       (not (and (my/task-process task) (process-live-p (my/task-process task))))))

(defun my/task--stop (task)
  "SIGTERM TASK's group, wait for all of it to go, SIGKILL what doesn't."
  (let* ((process (my/task-process task))
         (group (my/task-group task))
         (start (float-time))
         (killed nil)
         (timer nil))
    (setf (my/task-stopping task) t)
    (my/task--signal-group group 'SIGTERM)
    (setq timer
          (run-at-time
           0.1 0.1
           (lambda ()
             (let ((waited (- (float-time) start)))
               (cond
                ((not (or (process-live-p process) (my/task--group-exists-p group)))
                 (cancel-timer timer)
                 (setf (my/task-stopping task) nil)
                 (my/task--changed task))
                ((and (not killed) (> waited my/task-stop-timeout))
                 (setq killed t)
                 (my/task--signal-group group 'SIGKILL))
                ((> waited (+ my/task-stop-timeout 2))
                 ;; something can't be killed (stuck in the kernel): let go
                 (cancel-timer timer)
                 (when (process-live-p process) (delete-process process))
                 (setf (my/task-stopping task) nil)
                 (my/task--changed task)))))))))

(defun my/task-cancel (task)
  "Stop TASK and everything it started."
  (interactive
   (list (my/task-read "Cancel task: ")))
  (pcase (my/task-status task)
    ;; waiting for an earlier run to stop: it just never starts
    ('pending (my/task--finish task 'cancelled nil))
    ('running
     ;; marked first, so the sentinel doesn't call the stop a failure
     (my/task--finish task 'cancelled nil)
     (when (my/task-process task) (my/task--stop task)))
    (_ (user-error "Task is not running"))))

(defun my/task-restart (task)
  "Stop TASK if running and start a fresh copy once it's gone.
Return the new task (`pending' until then)."
  (when (memq (my/task-status task) '(running pending))
    (my/task-cancel task))
  (my/task-start :name (my/task-name task)
                 :command (my/task-command task)
                 :directory (my/task-directory task)
                 :project (my/task-project task)
                 :kind (my/task-kind task)
                 :on-success (my/task-on-success task)
                 :on-failure (my/task-on-failure task)
                 :wait-for (list task)))

(defun my/task--stop-all-on-exit ()
  "Leaving Emacs: SIGTERM every running task's group (servers too)."
  (dolist (task (my/task-all))
    (when (and (my/task-live-p task) (my/task-group task))
      (my/task--signal-group (my/task-group task) 'SIGTERM))))

(add-hook 'kill-emacs-hook #'my/task--stop-all-on-exit)

(defvar my/task--health)               ; http checks, further down

(defun my/task-delete (task)
  "Forget a finished TASK and kill its buffers."
  (when (my/task-live-p task)
    (user-error "Stop the task first"))
  (unless (my/task-stopped-p task)
    (user-error "It's still stopping"))
  (remhash (my/task-id task) my/task--registry)
  (remhash (my/task-id task) my/task--health)
  (dolist (b (list (my/task-buffer task) (my/task-error-buffer task)))
    (when (buffer-live-p b) (kill-buffer b)))
  (my/task--changed task))

;;; forgetting old runs: replaced by a new one, or finished a while ago

(defun my/task--forgettable-p (task)
  (and (memq (my/task-status task) '(succeeded failed cancelled))
       (my/task-stopped-p task)))

(defun my/task--forget-replaced (task)
  "TASK just started: drop the finished earlier runs of the same command.
A window showing one of their logs shows TASK's log instead."
  (dolist (old (my/task-all))
    (when (and (not (eq old task))
               (< (my/task-id old) (my/task-id task))
               (equal (my/task-command old) (my/task-command task))
               (equal (my/task-project old) (my/task-project task))
               (equal (my/task-directory old) (my/task-directory task))
               (my/task--forgettable-p old))
      (when (buffer-live-p (my/task-buffer old))
        (dolist (w (get-buffer-window-list (my/task-buffer old) nil t))
          (set-window-buffer w (my/task-buffer task))))
      (my/task-delete old))))

(defun my/task--sweep ()
  "Drop tasks that finished over `my/task-keep-finished' seconds ago,
unless their log is on screen."
  (let ((now (float-time)))
    (dolist (task (my/task-all))
      (when (and (my/task--forgettable-p task)
                 (my/task-finished-at task)
                 (> (- now (float-time (my/task-finished-at task))) my/task-keep-finished)
                 (not (and (buffer-live-p (my/task-buffer task))
                           (get-buffer-window (my/task-buffer task) t))))
        (my/task-delete task)))))

(defvar my/task--sweep-timer nil)
(unless my/task--sweep-timer
  (setq my/task--sweep-timer (run-at-time 30 30 #'my/task--sweep)))

(defun my/task-get (id)
  "Return the task with ID."
  (gethash id my/task--registry))

(defun my/task-open-output (task)
  "Display the log for TASK."
  (interactive
   (list (my/task-read "Task output: ")))
  (pop-to-buffer (my/task-buffer task)))

(defun my/task-open-errors (task)
  "Display standard error for TASK."
  (interactive
   (list (my/task-read "Task errors: ")))
  (let ((buffer (my/task-error-buffer task)))
    (unless (buffer-live-p buffer)
      (user-error "No error buffer for this task"))
    (pop-to-buffer buffer)))

(defun my/task-all ()
  "Return all task executions, newest first."
  (let (tasks)
    (maphash (lambda (_id task)
               (push task tasks))
             my/task--registry)
    (sort tasks
          (lambda (a b)
            (> (my/task-id a)
               (my/task-id b))))))

(defun my/task-read (prompt)
  "Read a task from the registry using PROMPT."
  (let* ((tasks (my/task-all))
         (choices
          (mapcar
           (lambda (task)
             (cons
              (format "#%d %s [%s]"
                      (my/task-id task)
                      (my/task-name task)
                      (my/task-status task))
              task))
           tasks)))

    (unless choices
      (user-error "No tasks available"))

    (cdr
     (assoc
      (completing-read prompt choices nil t)
      choices))))

(defun my/task-open (task)
  "Display TASK's log buffer."
  (interactive
   (list (my/task-read "Open task: ")))
  (pop-to-buffer (my/task-buffer task)))

;;; What a task is doing: ports, memory, cpu, http
;; one ps and one ss call per refresh, shared by every view. tasks lead
;; their own process group, so a task's pid is the group id of everything
;; it started (npm -> sh -> node all count towards the same task)

(defvar my/task--usage (make-hash-table :test #'eql)
  "Process group -> (rss-kb . cpu-percent), summed over the group.")

(defvar my/task-listening nil
  "Ports listening on this machine, as (port process-group name).")

(defvar my/task--stats-at nil
  "When the stats were last collected.")

(defun my/task-collect-stats (&optional max-age)
  "Refresh memory, cpu and listening ports, unless done in the last MAX-AGE seconds."
  (unless (and max-age my/task--stats-at
               (< (float-time (time-subtract nil my/task--stats-at)) max-age))
    (setq my/task--stats-at (current-time))
    (let ((pid-group (make-hash-table :test #'eql)))
      (clrhash my/task--usage)
      (with-temp-buffer
        (when (zerop (call-process "ps" nil t nil "-e" "-o" "pid=,pgid=,rss=,pcpu="))
          (goto-char (point-min))
          (while (re-search-forward "^ *\\([0-9]+\\) +\\([0-9]+\\) +\\([0-9]+\\) +\\([0-9.]+\\)" nil t)
            (let ((group (string-to-number (match-string 2)))
                  (rss (string-to-number (match-string 3)))
                  (cpu (string-to-number (match-string 4))))
              (puthash (string-to-number (match-string 1)) group pid-group)
              (let ((sum (gethash group my/task--usage '(0 . 0.0))))
                (puthash group (cons (+ (car sum) rss) (+ (cdr sum) cpu)) my/task--usage))))))
      (setq my/task-listening nil)
      (with-temp-buffer
        (when (zerop (call-process "ss" nil t nil "-ltnpH"))
          (goto-char (point-min))
          (while (not (eobp))
            (let ((line (buffer-substring (line-beginning-position) (line-end-position))))
              (when (string-match "\\S-+ +[0-9]+ +[0-9]+ +\\S-*:\\([0-9]+\\) " line)
                (let* ((port (string-to-number (match-string 1 line)))
                       (pid (and (string-match "pid=\\([0-9]+\\)" line)
                                 (string-to-number (match-string 1 line))))
                       (name (and (string-match "((\"\\([^\"]+\\)\"" line) (match-string 1 line))))
                  (unless (assq port my/task-listening)
                    (push (list port (and pid (gethash pid pid-group)) name) my/task-listening)))))
            (forward-line 1))))
      (setq my/task-listening (sort my/task-listening (lambda (a b) (< (car a) (car b))))))))

(defun my/task-group (task)
  "Process group of TASK while it runs."
  (when-let ((proc (my/task-process task)))
    (and (process-live-p proc) (process-id proc))))

(defun my/task-ports (task)
  "Ports TASK (or anything it started) is listening on."
  (when-let ((group (my/task-group task)))
    (mapcar #'car (seq-filter (lambda (p) (eql (nth 1 p) group)) my/task-listening))))

(defun my/task-usage (task)
  "(rss-kb . cpu-percent) of TASK and everything it started, or nil."
  (when-let ((group (my/task-group task)))
    (gethash group my/task--usage)))

(defun my/task-format-size (kb)
  (cond ((< kb 1024) (format "%d KB" kb))
        ((< kb (* 1024 1024)) (format "%d MB" (/ kb 1024)))
        (t (format "%.1f GB" (/ kb 1048576.0)))))

(defun my/task-service-url (task)
  "TASK's url: the one it printed, else its first port on localhost."
  (or (my/task-url task)
      (when-let ((port (car (my/task-ports task))))
        (format "http://localhost:%d" port))))

;; http checks: one request when a server comes up (and on demand), not
;; on a timer. every check is a line in the server's own log, and whether
;; it's still listening is already known from ss

(defvar my/task--health (make-hash-table :test #'eql)
  "Task id -> (code ms) or (down).")

(defvar my/task--checking (make-hash-table :test #'eql))

(defun my/task-check (task &optional again)
  "Ask TASK's url for a response, in the background.
Only once per task, unless AGAIN."
  (let* ((id (my/task-id task))
         (url (my/task-service-url task))
         (last (gethash id my/task--health)))
    (when (and url (my/task-live-p task) (not (gethash id my/task--checking))
               (or again (null last)
                   ;; printed its url before it was listening: try once it is
                   (and (eq (car last) 'down) (my/task-ports task))))
      (puthash id t my/task--checking)
      (let ((buf (generate-new-buffer " *task-check*")))
        (make-process
         :name "task-check" :buffer buf :noquery t
         :command (list "curl" "-s" "-o" "/dev/null" "-m" "3" "-w" "%{http_code} %{time_total}" url)
         :sentinel (lambda (proc _)
                     (unless (process-live-p proc)
                       (let ((out (with-current-buffer buf (buffer-string))))
                         (kill-buffer buf)
                         (remhash id my/task--checking)
                         (puthash id
                                  (if (and (string-match "\\`\\([0-9]+\\) \\([0-9.]+\\)" out)
                                           (> (string-to-number (match-string 1 out)) 0))
                                      (list (string-to-number (match-string 1 out))
                                            (round (* 1000 (string-to-number (match-string 2 out)))))
                                    (list 'down))
                                  my/task--health)
                         (my/task--changed task)))))))))

(defun my/task-health (task)
  "TASK's last http check: (code ms), (down), (gone) once it stopped
listening, or nil if never checked."
  (let ((health (gethash (my/task-id task) my/task--health)))
    (if (and health (not (eq (car health) 'down)) (null (my/task-ports task)))
        '(gone)
      health)))

;;; Log buffers

(defvar-local my/task--id nil
  "ID of the task whose log is in this buffer.")

(define-derived-mode my/task-log-mode special-mode "Task Log"
  "Read-only log of a task's stdout and stderr."
  (setq-local truncate-lines nil)
  (setq-local buffer-read-only t)
  ;; a log is never undone; keeping its history only costs
  (buffer-disable-undo)
  ;; plain left-to-right text: long lines display faster
  (setq-local bidi-paragraph-direction 'left-to-right
              bidi-inhibit-bpa t)
  ;; file:line references in compiler output become clickable
  (compilation-minor-mode 1))

(defvar my/task-log-link-chars 300000
  "Only this much of a log before what's shown is searched for file:line
links.  Opening a big log at its end otherwise reads every line of it
first (2 seconds for 200,000 lines); what's older is left as text.")

(defvar compilation--parsed)

(defun my/task--parse-only-the-tail (limit)
  "Before compile reads a task log up to LIMIT: skip all but the last
`my/task-log-link-chars' of what it hasn't read yet."
  (when (derived-mode-p 'my/task-log-mode)
    ;; compile makes this a marker on its first read: make it ourselves
    (unless (markerp compilation--parsed)
      (setq compilation--parsed (copy-marker (point-min))))
    (when (> (- limit compilation--parsed) my/task-log-link-chars)
      (save-excursion
        (goto-char (- limit my/task-log-link-chars))
        (move-marker compilation--parsed (line-beginning-position))))))

(advice-add 'compilation--ensure-parse :before #'my/task--parse-only-the-tail)

(defvar my/task-log-link-line-max 2000
  "Lines longer than this in a task log aren't searched for file:line links.
A program printing a whole result set on one line (125,000 chars) made
compile's 70-odd regexps take seconds on every redisplay.")

(defun my/task--parse-short-lines (parse start end &rest rules)
  "Around `compilation-parse-errors' in a task log: parse only the runs
of lines no longer than `my/task-log-link-line-max'."
  (if (not (derived-mode-p 'my/task-log-mode))
      (apply parse start end rules)
    (save-excursion
      (goto-char start)
      (let ((from (line-beginning-position)))
        (while (< (point) end)
          (let ((bol (point)) (eol (line-end-position)))
            (when (> (- eol bol) my/task-log-link-line-max)
              (when (< from bol) (apply parse from bol rules))
              (setq from (min end (1+ eol))))
            (goto-char (min end (1+ eol)))))
        (when (< from end) (apply parse from end rules))))))

(advice-add 'compilation-parse-errors :around #'my/task--parse-short-lines)

(provide 'my-task)

;;; my-task.el ends here
