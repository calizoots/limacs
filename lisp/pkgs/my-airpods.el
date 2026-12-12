;;; pkgs/my-airpods.el  -*- lexical-binding: t; -*-

;; AirPods: noise control, battery and ear detection, from Emacs

;; When AirPods connect to this PC (pair them once in KDE's Bluetooth
;; settings), Emacs talks to them the way an iPhone does, through a small
;; helper (my-airpods.py, next to this file: plain Python, nothing to
;; install).  BlueZ says over D-Bus when they connect, so nothing polls.
;;
;; The music page shows the mode and each battery while they're
;; connected, with a headphones button on its title bar.
;;
;; Modes: off · noise cancellation · transparency · adaptive
;;
;; Keys
;; ---------------------------------------------------------------------
;;   SPC m h   the AirPods menu: noise control, microphone, sound
;;   SPC m H   the AirPods page (also the headphones on the activity bar,
;;             and clicking the AirPods in the mode line)
;;   SPC m i   choose the microphone (the AirPods' one switches them to
;;             headset, call quality; any other back to music quality)
;;   N         on the music page: next mode (like squeezing the stem)

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'json)
(require 'dbus nil t)

(declare-function my/music-page-refresh "my-music")
(declare-function evil-define-key "evil-core")

(defvar my/airpods-helper
  (expand-file-name "my-airpods.py" (file-name-directory (or load-file-name buffer-file-name)))
  "The helper that speaks to the AirPods.")

(defvar my/airpods-name-regexp "AirPods"
  "A connected Bluetooth device whose name matches this is taken for AirPods.")

(defvar my/airpods-cycle '(anc transparency adaptive)
  "The modes N steps through (off isn't one, like the stem).")

(defconst my/airpods-modes
  '((off          ?o "off"          "no noise control")
    (anc          ?n "noise cancellation" "block what's around you")
    (transparency ?t "transparency" "hear what's around you")
    (adaptive     ?a "adaptive"     "a mix that follows the noise"))
  "The noise control modes: (ID KEY LABEL WHAT).")

(defvar my/airpods--process nil "The helper, while the AirPods are connected.")
(defvar my/airpods--state nil
  "What the AirPods last said: plist with :name :address :mode :battery :ear,
and :mic (their mic is the one in use).")

(defvar my/airpods-case-file (locate-user-emacs-file "var/airpods-case.eld")
  "Where the case's last seen battery is kept between Emacs sessions.")

(defvar my/airpods--worn nil "Whether a bud was in an ear when last heard of.")
(defvar my/ee-isolation-levels)         ; my-easyeffects

(defvar my/airpods--case-seen
  (ignore-errors (with-temp-buffer (insert-file-contents my/airpods-case-file)
                                   (read (current-buffer))))
  "The case's battery when last seen: (LEVEL STATUS TIME).")

(defun my/airpods--save-case ()
  (ignore-errors
    (make-directory (file-name-directory my/airpods-case-file) t)
    (with-temp-file my/airpods-case-file (prin1 my/airpods--case-seen (current-buffer)))))

(defvar my/airpods-debug nil
  "Non-nil: every raw packet the AirPods send goes to `my/airpods-debug-log'.")

(defvar my/airpods-debug-log (locate-user-emacs-file "var/airpods-debug.log")
  "Where `my/airpods-debug' writes what the AirPods send.")

(defvar my/airpods--known nil
  "The paired AirPods as (ADDRESS . NAME), connected or not (for the tray).")

(declare-function evil-set-initial-state "evil-core")

;;; the helper
;; ---------------------------------------------------------------------

(defun my/airpods--changed ()
  (when (fboundp 'my/music-page-refresh) (my/music-page-refresh))
  (when (fboundp 'my/airpods-page--render) (my/airpods-page--render))
  (force-mode-line-update t))

(defun my/airpods--event (event)
  "Take in one EVENT (an alist from the helper's JSON)."
  (let-alist event
    (cond (.error (message "AirPods: %s" .error))
          (.connected (message "AirPods: connected to %s" (plist-get my/airpods--state :name)))
          (.mode
           (let ((mode (intern .mode)))
             (unless (eq mode (plist-get my/airpods--state :mode))
               (setq my/airpods--state (plist-put my/airpods--state :mode mode))
               (message "AirPods: %s" (nth 2 (assq mode my/airpods-modes))))))
          (.battery
           (setq my/airpods--state
                 (plist-put my/airpods--state :battery
                            (mapcar (lambda (part) (cons (car part) (cdr part))) .battery)))
           ;; the case only reports while it's open nearby: keep its last level
           (pcase (alist-get 'case .battery)
             ((and `(,level ,status) (guard (not (equal status "disconnected"))))
              (setq my/airpods--case-seen (list level status (float-time)))
              (my/airpods--save-case)))
           (my/airpods--battery-warnings))
          (.ear (setq my/airpods--state (plist-put my/airpods--state :ear .ear)
                      my/airpods--worn (and (member "in" .ear) t)))
          (.micmode (setq my/airpods--state (plist-put my/airpods--state :micmode (intern .micmode))))))
  (my/airpods--changed))

;;; battery: told when a bud runs low
;; ---------------------------------------------------------------------

(defvar my/airpods-low-battery '(20 10)
  "Levels (percent) at which a bud that's in use warns, once each.")

(defvar my/airpods--warned nil
  "(PART . LEVEL) already warned about; a bud charged back up forgets it.")

(declare-function notifications-notify "notifications")

(defun my/airpods--warn (text)
  (message "AirPods: %s" text)
  (when (and (featurep 'dbus) (require 'notifications nil t))
    (ignore-errors (notifications-notify :title "AirPods" :body text
                                         :app-icon "audio-headphones" :urgency 'normal))))

(defun my/airpods--battery-warnings ()
  "Warn once per level when a bud (not charging, not in the case) runs low."
  (let ((ear (plist-get my/airpods--state :ear)))
    (dolist (part '(left right))
      (pcase (alist-get part (plist-get my/airpods--state :battery))
        (`(,level ,status)
         (let ((warned (alist-get part my/airpods--warned)))
           (cond
            ;; charged back up (or charging): forget, warn again next time
            ((or (equal status "charging") (and warned (> level (+ warned 5))))
             (setf (alist-get part my/airpods--warned nil t) nil))
            ((equal status "discharging")
             (when-let ((threshold (seq-find (lambda (n) (and (<= level n)
                                                              (or (null warned) (< n warned))))
                                             (sort (copy-sequence my/airpods-low-battery) #'<))))
               (unless (equal ear '("case" "case"))
                 (setf (alist-get part my/airpods--warned) threshold)
                 (my/airpods--warn (format "%s bud at %d%%" (capitalize (symbol-name part)) level))))))))))))

(defun my/airpods--filter (proc string)
  "Read the helper's lines (one JSON object each)."
  (let ((pending (concat (or (process-get proc 'pending) "") string)))
    (while (string-match "\n" pending)
      (let ((line (substring pending 0 (match-beginning 0))))
        (setq pending (substring pending (match-end 0)))
        (when-let ((event (ignore-errors
                            (json-parse-string line :object-type 'alist :array-type 'list
                                               :null-object nil :false-object nil))))
          (my/airpods--event event))))
    (process-put proc 'pending pending)))

(defun my/airpods--start (address name)
  "Talk to the AirPods NAME at ADDRESS."
  (my/airpods--stop)
  (setq my/airpods--state (list :name name :address address
                                :mic (string-prefix-p "bluez_input." (or (my/audio-current-mic) "")))
        my/airpods--known (cons address name))
  (setq my/airpods--process
        (make-process :name "airpods" :noquery t :connection-type 'pipe
                      :command (if my/airpods-debug
                                   ;; every raw packet appended to the log too
                                   (list "sh" "-c"
                                         (format "exec python3 -I %s --debug %s 2>>%s"
                                                 (shell-quote-argument my/airpods-helper)
                                                 (shell-quote-argument address)
                                                 (shell-quote-argument my/airpods-debug-log)))
                                 (list "python3" "-I" my/airpods-helper address))
                      :filter #'my/airpods--filter
                      :sentinel (lambda (proc _)
                                  (unless (process-live-p proc)
                                    ;; gone on its own (not stopped): the link dropped
                                    (when (eq proc my/airpods--process)
                                      (setq my/airpods--process nil
                                            my/airpods--state nil)
                                      (my/airpods--changed)
                                      (my/airpods--dropped))))))
  (my/airpods--changed))

(defun my/airpods--stop ()
  (when (process-live-p my/airpods--process)
    (delete-process my/airpods--process))
  (setq my/airpods--process nil
        my/airpods--state nil))

(defun my/airpods-connected-p ()
  (and (process-live-p my/airpods--process) my/airpods--state))

;;; finding them
;; ---------------------------------------------------------------------

(defun my/airpods--find (&optional which)
  "The connected AirPods (WHICH \"Paired\": any paired) as (ADDRESS . NAME), or nil."
  (with-temp-buffer
    ;; bluetoothctl waits forever when bluetoothd doesn't answer: 3 seconds,
    ;; or Emacs freezes (a blank window)
    (when (ignore-errors (zerop (call-process "timeout" nil (list t nil) nil
                                              "3" "bluetoothctl" "devices" (or which "Connected"))))
      (goto-char (point-min))
      (catch 'found
        (while (re-search-forward "^Device \\([0-9A-F:]\\{17\\}\\) \\(.*\\)$" nil t)
          (when (string-match-p my/airpods-name-regexp (match-string 2))
            (throw 'found (cons (match-string 1) (match-string 2)))))))))

;; dropped while you wear them: get them back.  Not when they went to the
;; case or you let them go (d, or the Mac took them while they were out)
(defvar my/airpods-reconnect t
  "Non-nil: AirPods that drop while in your ears are connected again.")

(defvar my/airpods--letting-go nil "Non-nil after you disconnected them on purpose.")
(defvar my/airpods--tries nil "Reconnect tries since the drop: (COUNT . FIRST-TIME).")

(defun my/airpods--dropped ()
  "The AirPods went away: reconnect if they were being worn."
  (when (and my/airpods-reconnect my/airpods--worn (not my/airpods--letting-go)
             my/airpods--known)
    (let ((tries (or my/airpods--tries (cons 0 (float-time)))))
      ;; three tries within a minute, then leave it (they're probably elsewhere)
      (when (and (< (car tries) 3) (< (- (float-time) (cdr tries)) 60))
        (setq my/airpods--tries (cons (1+ (car tries)) (cdr tries)))
        (run-at-time (* 3 (car my/airpods--tries)) nil
                     (lambda ()
                       (unless (my/airpods-connected-p)
                         (let ((inhibit-message t)) (my/airpods-connect)))))))))

(defun my/airpods-debug ()
  "Log every raw packet the AirPods send (on / off), to work out what a new
model says.  Restarts the connection to them."
  (interactive)
  (setq my/airpods-debug (not my/airpods-debug))
  (when my/airpods-debug
    (make-directory (file-name-directory my/airpods-debug-log) t)
    (write-region (format "--- %s\n" (current-time-string)) nil my/airpods-debug-log t 'silent))
  (let ((known (and (my/airpods-connected-p) my/airpods--known)))
    (when known
      (my/airpods--stop)
      (my/airpods--start (car known) (cdr known))))
  (message "AirPods: raw packets %s" (if my/airpods-debug
                                         (format "logged to %s" (abbreviate-file-name my/airpods-debug-log))
                                       "not logged")))

(defun my/airpods-check ()
  "Start talking to the AirPods if they're connected (and stop if not)."
  (interactive)
  (let ((found (my/airpods--find)))
    (setq my/airpods--known (or found my/airpods--known (my/airpods--find "Paired")))
    (cond ((and found (not (my/airpods-connected-p)))
           (setq my/airpods--tries nil
                 my/airpods--letting-go nil)
           (my/airpods--start (car found) (cdr found)))
          ((and (not found) my/airpods--process)
           (my/airpods--stop) (my/airpods--changed) (my/airpods--dropped)))
    (when (called-interactively-p 'any)
      (message (if found (format "AirPods: %s" (cdr found)) "No AirPods connected")))))

(defun my/airpods--bluez-changed (interface changed &rest _)
  "BlueZ: a device's properties changed; AirPods connecting or going."
  (when (and (equal interface "org.bluez.Device1") (assoc "Connected" changed))
    ;; the audio side settles first: look a moment later
    (run-at-time 2 nil #'my/airpods-check)))

(when (and (not noninteractive)          ; not in batch runs (the tests)
           ;; half a second at most: a slow bus mustn't hold up startup
           (featurep 'dbus) (ignore-errors (dbus-ping :system "org.bluez" 500)))
  (ignore-errors
    (dbus-register-signal :system "org.bluez" nil
                          "org.freedesktop.DBus.Properties" "PropertiesChanged"
                          #'my/airpods--bluez-changed))
  (run-with-idle-timer 3 nil #'my/airpods-check))

;;; commands
;; ---------------------------------------------------------------------

(defun my/airpods--require ()
  (or (my/airpods-connected-p)
      (progn (my/airpods-check) (my/airpods-connected-p))
      (user-error "No AirPods connected (pair them in KDE's Bluetooth settings)")))

(defun my/airpods-set-mode (mode)
  "Switch the AirPods' noise control to MODE (off anc transparency adaptive)."
  (my/airpods--require)
  (process-send-string my/airpods--process (format "mode %s\n" mode))
  ;; shown now; the AirPods confirm (or correct it) a moment later
  (setq my/airpods--state (plist-put my/airpods--state :mode mode))
  (message "AirPods: %s" (nth 2 (assq mode my/airpods-modes)))
  (my/airpods--changed))

(declare-function my/with-vertico "my-vertico")
(declare-function nerd-icons-mdicon "nerd-icons")

(defconst my/airpods-mode-icons
  '((off . "nf-md-earbuds_outline") (anc . "nf-md-earbuds")
    (transparency . "nf-md-ear_hearing") (adaptive . "nf-md-tune_variant"))
  "An icon for each noise control mode (Material icons).")

(defun my/airpods--icon (name &optional face)
  (or (ignore-errors (nerd-icons-mdicon name :face face)) ""))

(defvar my/airpods-menu-functions nil
  "Functions adding entries to the AirPods menu: each returns a list of
\(LABEL . COMMAND), LABEL already dressed (icons, annotations).")

(defun my/airpods--mode-entries ()
  (let ((now (plist-get my/airpods--state :mode)))
    (mapcar (pcase-lambda (`(,mode ,_key ,label ,what))
              (cons (concat (my/airpods--icon (alist-get mode my/airpods-mode-icons)
                                              (if (eq mode now) 'success 'shadow))
                            "  " (capitalize label)
                            (propertize (concat "   " what (if (eq mode now) " · now" ""))
                                        'face 'completions-annotations))
                    (lambda () (my/airpods-set-mode mode))))
            my/airpods-modes)))

(defun my/airpods-menu ()
  "The AirPods menu: noise control, and what else is hooked in (mic, sound)."
  (interactive)
  (my/airpods--require)
  (let* ((entries (append (my/airpods--mode-entries)
                          (apply #'append (mapcar #'funcall my/airpods-menu-functions))))
         (pick (lambda ()
                 (interactive)
                 (let* ((choice (completing-read
                                 (format "%s: " (or (my/airpods-summary) "AirPods"))
                                 (lambda (string pred action)
                                   (if (eq action 'metadata)
                                       '(metadata (display-sort-function . identity))
                                     (complete-with-action action entries string pred)))
                                 nil t)))
                   (funcall (cdr (assoc choice entries)))))))
    (if (fboundp 'my/with-vertico) (my/with-vertico pick) (funcall pick))))

(defalias 'my/airpods-noise #'my/airpods-menu)

(defun my/airpods-next-mode ()
  "The next noise control mode, like squeezing the stem."
  (interactive)
  (my/airpods--require)
  (let* ((now (plist-get my/airpods--state :mode))
         (next (or (cadr (memq now my/airpods-cycle)) (car my/airpods-cycle))))
    (my/airpods-set-mode next)))

;;; the microphone: yours, or the AirPods' when you walk away
;; ---------------------------------------------------------------------
;; AirPods have two profiles: music (AAC, sound only) and headset (their
;; mic works, the sound drops to call quality).  Picking their mic
;; switches to headset; picking any other one switches back to music.

(defvar my/audio--mic-before nil "The default mic before the AirPods' took over.")

(defun my/audio--pactl (&rest args)
  "Run pactl with ARGS; its output, or nil when it fails."
  (with-temp-buffer
    ;; stderr apart: pactl warns there (a ’ in a device name) mid-JSON;
    ;; at most 3 seconds, so a stuck sound server can't freeze Emacs
    (when (ignore-errors (zerop (apply #'call-process "timeout" nil (list t nil) nil
                                       "3" "pactl" args)))
      (buffer-string))))

(defun my/audio--airpods-mic-name ()
  "The name the AirPods' mic will have (it exists only in headset mode)."
  (when-let ((address (plist-get my/airpods--state :address)))
    (concat "bluez_input." address)))

(defun my/audio-mics ()
  "Microphones to choose from: a list of (NAME . LABEL), monitors left out.
The AirPods' mic is there while they're connected, even in music mode,
where it doesn't exist yet (picking it switches them to headset)."
  (let* ((json (my/audio--pactl "-f" "json" "list" "sources"))
         (mics (my/audio--mics-from json))
         (airpods (my/audio--airpods-mic-name)))
    (if (and airpods (my/airpods-connected-p) (not (assoc airpods mics)))
        (append mics (list (cons airpods (format "%s (call quality while it's on)"
                                                 (or (plist-get my/airpods--state :name) "AirPods")))))
      mics)))

(defun my/audio--mics-from (json)
  "The (NAME . LABEL) microphones in pactl's JSON list of sources."
  (delq nil
          (mapcar (lambda (source)
                    (let* ((name (alist-get 'name source))
                           (props (alist-get 'properties source))
                           (desc (alist-get 'description source)))
                      (unless (or (equal (alist-get 'device.class props) "monitor")
                                  (string-suffix-p ".monitor" name))
                        (cons name
                              (cond ((string-prefix-p "bluez_input." name)
                                     (format "%s (call quality while it's on)"
                                             (or (plist-get my/airpods--state :name) "AirPods")))
                                    ((equal name "easyeffects_source") "Easy Effects")
                                    ((and (stringp desc) (not (equal desc "(null)"))) desc)
                                    (t name))))))
                  (and json (ignore-errors
                              (json-parse-string json :object-type 'alist :array-type 'list
                                                 :null-object nil :false-object nil))))))

(defun my/audio--json (&rest args)
  "pactl -f json ARGS, parsed (a list of alists), or nil."
  (when-let ((json (apply #'my/audio--pactl "-f" "json" args)))
    (ignore-errors (json-parse-string json :object-type 'alist :array-type 'list
                                      :null-object nil :false-object nil))))

(defun my/audio--move-recordings (name)
  "Move what apps are recording now onto mic NAME.
Changing the default only reaches new recordings: an app already
recording (a call, Chrome) stays pinned to its mic otherwise.  Left alone:
EasyEffects' own streams, and anything recording a speaker (a monitor)."
  (let ((names (mapcar (lambda (s) (cons (alist-get 'index s) (alist-get 'name s)))
                       (my/audio--json "list" "sources"))))
    (dolist (out (my/audio--json "list" "source-outputs"))
      (let* ((props (alist-get 'properties out))
             (from (cdr (assq (alist-get 'source out) names))))
        (unless (or (equal from name)
                    (and from (string-suffix-p ".monitor" from))
                    (equal (alist-get 'application.id props) "com.github.wwmm.easyeffects")
                    (string-prefix-p "ee_" (or (alist-get 'node.name props) "")))
          (my/audio--pactl "move-source-output" (number-to-string (alist-get 'index out)) name))))))

(defun my/audio-mic ()
  "The default microphone's name."
  (when-let ((out (my/audio--pactl "get-default-source")))
    (string-trim out)))

(defun my/audio--airpods-card ()
  (when-let ((address (plist-get my/airpods--state :address)))
    (concat "bluez_card." (replace-regexp-in-string ":" "_" address))))

(declare-function my/ee-input "my-easyeffects")
(declare-function my/ee-feed "my-easyeffects")
(declare-function my/ee--links "my-easyeffects")

(defun my/audio-through-ee-p ()
  "Whether your mic goes through EasyEffects: it's running with its input
chain wired up.  Then the mic you pick is what EasyEffects listens to,
and apps record Easy Effects Source, voice isolation and all."
  (and (fboundp 'my/ee-feed) (my/ee--links) t))

(defun my/audio-current-mic ()
  "The mic really in use: what EasyEffects listens to when apps record it,
else the default itself."
  (let ((default (my/audio-mic)))
    (if (and (equal default "easyeffects_source") (my/audio-through-ee-p))
        (my/ee-input)
      default)))

(defvar my/audio--feeding nil "The timer re-patching EasyEffects, while it tries.")

(defun my/audio--feed-ee (name)
  "Patch mic NAME into EasyEffects.  Its ports can take a moment to appear
(AirPods switching to headset): tried on a timer for a few seconds, so
Emacs never waits."
  (when my/audio--feeding (cancel-timer my/audio--feeding))
  (let ((end (+ (float-time) 5)))
    (setq my/audio--feeding
          (run-at-time 0 0.3
                       (lambda ()
                         (cond ((my/ee-feed name)
                                (cancel-timer my/audio--feeding)
                                (setq my/audio--feeding nil)
                                (message "Microphone: %s, through EasyEffects"
                                         (or (cdr (assoc name (my/audio-mics))) name)))
                               ((> (float-time) end)
                                (cancel-timer my/audio--feeding)
                                (setq my/audio--feeding nil)
                                (message "Microphone: couldn't patch %s into EasyEffects" name))))))))

(defvar my/audio--waiting nil "The timer waiting for a mic to appear.")

(defun my/audio--when-source (name fn)
  "Call FN once source NAME exists: now, or (the AirPods' mic, just
switched on) when it appears, trying for a few seconds without blocking."
  (declare (indent 1))
  (when my/audio--waiting (cancel-timer my/audio--waiting) (setq my/audio--waiting nil))
  (let ((there (lambda () (or (not (string-prefix-p "bluez_input." name))
                              (assoc name (my/audio--mics-from
                                           (my/audio--pactl "-f" "json" "list" "sources")))))))
    (if (funcall there)
        (funcall fn)
      (let ((end (+ (float-time) 5)))
        (setq my/audio--waiting
              (run-at-time 0.3 0.3
                           (lambda ()
                             (cond ((funcall there)
                                    (cancel-timer my/audio--waiting)
                                    (setq my/audio--waiting nil)
                                    (funcall fn))
                                   ((> (float-time) end)
                                    (cancel-timer my/audio--waiting)
                                    (setq my/audio--waiting nil)
                                    (message "Microphone: the AirPods' mic didn't appear"))))))))))

(defun my/audio--music-again (card)
  "Put the AirPods (CARD) back in music mode after their mic.
Off for a moment first: straight from headset back to AAC, they can keep
the music link open yet play nothing."
  (my/audio--pactl "set-card-profile" card "off")
  (run-at-time 1 nil #'my/audio--pactl "set-card-profile" card "a2dp-sink"))

(defun my/audio-use-mic (name)
  "Make NAME the microphone (the AirPods' switches them to headset).
With EasyEffects running, NAME feeds it (patched live) and apps keep
recording Easy Effects Source: voice isolation for every mic."
  (let* ((card (my/audio--airpods-card))
         (airpods (string-prefix-p "bluez_input." name))
         (was-airpods (string-prefix-p "bluez_input." (or (my/audio-current-mic) "")))
         (ee (my/audio-through-ee-p)))
    (when card
      (cond (airpods
             (unless was-airpods
               (setq my/audio--mic-before (my/audio-current-mic)))
             (my/audio--pactl "set-card-profile" card "headset-head-unit"))
            ;; music quality again, only when coming from their mic (so
            ;; picking the K66 never blips what you're hearing)
            (was-airpods (my/audio--music-again card))))
    (let ((apps-record (if ee "easyeffects_source" name)))
      (when ee (my/audio--feed-ee name))
      ;; new recordings, and the ones going now (a call doesn't follow
      ;; the default by itself); the AirPods' mic appears a moment after
      ;; they switch to headset, so without EasyEffects that waits for it
      (my/audio--when-source apps-record
        (lambda ()
          (unless (equal (my/audio-mic) apps-record)
            (my/audio--pactl "set-default-source" apps-record))
          (my/audio--move-recordings apps-record))))
    ;; the tray shows it without asking pactl on every redisplay
    (setq my/airpods--state (plist-put my/airpods--state :mic airpods))
    (unless ee
      (message "Microphone: %s" (or (cdr (assoc name (my/audio-mics))) name)))
    (my/airpods--changed)))

(defvar my/audio-offer-airpods-mic t
  "Non-nil: the AirPods' mic is one of the mics to pick.
Their mic needs the headset profile (call quality both ways while it's
on).  Kernels before 7.3 broke its audio link (SCO) on this PC's
MediaTek Bluetooth (\"corrupted SCO packet\": silence); turn this off if
that comes back.")

(defun my/audio-mic-choices ()
  "Mics to pick from: the real ones (EasyEffects' own output isn't one;
the AirPods' only when `my/audio-offer-airpods-mic')."
  (seq-remove (lambda (m) (or (equal (car m) "easyeffects_source")
                              (and (not my/audio-offer-airpods-mic)
                                   (string-prefix-p "bluez_input." (car m)))))
              (my/audio-mics)))

(defun my/audio-pick-mic ()
  "Choose the microphone."
  (interactive)
  (let* ((mics (my/audio-mic-choices))
         (now (my/audio-current-mic))
         (entries (mapcar (lambda (mic)
                            (cons (concat (my/airpods--icon "nf-md-microphone"
                                                            (if (equal (car mic) now) 'success 'shadow))
                                          "  " (cdr mic)
                                          (if (equal (car mic) now)
                                              (propertize "   now" 'face 'completions-annotations)
                                            ""))
                                  (car mic)))
                          mics))
         (pick (lambda ()
                 (interactive)
                 (let ((choice (completing-read "Microphone: " entries nil t)))
                   (my/audio-use-mic (cdr (assoc choice entries)))))))
    (unless mics (user-error "No microphones found (is PipeWire running?)"))
    (if (fboundp 'my/with-vertico) (my/with-vertico pick) (funcall pick))))

(defun my/audio-mic-back ()
  "Back to the mic you had before the AirPods'."
  (interactive)
  (my/audio-use-mic (or my/audio--mic-before
                        (car (seq-find (lambda (m) (not (string-prefix-p "bluez_input." (car m))))
                                       (my/audio-mics)))
                        (user-error "No other microphone"))))

(defun my/airpods--mic-entries ()
  "The AirPods menu's microphone lines."
  (let* ((now (or (my/audio-current-mic) ""))
         (on (string-prefix-p "bluez_input." now))
         (airpods (seq-find (lambda (m) (string-prefix-p "bluez_input." (car m))) (my/audio-mic-choices))))
    (delq nil
          (list (if on
                    (cons (concat (my/airpods--icon "nf-md-microphone" 'success)
                                  "  Microphone: back to "
                                  (or (cdr (assoc my/audio--mic-before (my/audio-mics))) "your mic")
                                  (propertize "   music quality again" 'face 'completions-annotations))
                          #'my/audio-mic-back)
                  (and airpods
                       (cons (concat (my/airpods--icon "nf-md-microphone_outline" 'shadow)
                                     "  Microphone: the AirPods'"
                                     (propertize "   for when you walk away (call quality)"
                                                 'face 'completions-annotations))
                             (lambda () (my/audio-use-mic (car airpods))))))
                (cons (concat (my/airpods--icon "nf-md-microphone" 'shadow) "  Microphone: choose…")
                      #'my/audio-pick-mic)))))

(add-hook 'my/airpods-menu-functions #'my/airpods--mic-entries)

;;; what the music page shows
;; ---------------------------------------------------------------------

(defun my/airpods-summary ()
  "A line about the connected AirPods: mode and batteries, or nil."
  (when (my/airpods-connected-p)
    (let* ((mode (plist-get my/airpods--state :mode))
           (battery (plist-get my/airpods--state :battery))
           (level (lambda (part label)
                    (when-let ((b (alist-get part battery)))
                      (concat label " " (number-to-string (car b)) "%"
                              (if (equal (cadr b) "charging") "⚡" ""))))))
      (string-join
       (delq nil (list (plist-get my/airpods--state :name)
                       (and mode (nth 2 (assq mode my/airpods-modes)))
                       (funcall level 'left "L")
                       (funcall level 'right "R")
                       (funcall level 'case "case")))
       " · "))))

;;; the tray icon (mode line) and the AirPods page
;; ---------------------------------------------------------------------

(defvar my/ml-tray-functions)
(declare-function my/music--title-bar "my-music")

(defvar my/airpods-tray t
  "Show AirPods in the mode line's tray: t always (dim when not
connected), `connected' only while they are, nil never.")

(defun my/airpods--lowest ()
  "The lower of the two buds' levels, or nil."
  (let ((levels (delq nil (mapcar (lambda (part) (car (alist-get part (plist-get my/airpods--state :battery))))
                                  '(left right)))))
    (and levels (apply #'min levels))))

(defun my/airpods--low-p (level)
  "Whether LEVEL counts as low (none does when warnings are off)."
  (and my/airpods-low-battery (<= level (apply #'max my/airpods-low-battery))))

(defun my/airpods--mic-on-p ()
  (plist-get my/airpods--state :mic))

(defun my/airpods-tray-icon ()
  "The AirPods' icon for the tray: mode and battery, or dim when away."
  (cond
   ((my/airpods-connected-p)
    (let* ((mode (plist-get my/airpods--state :mode))
           (low (my/airpods--lowest))
           (warn (and low (my/airpods--low-p low))))
      (propertize
       (concat ;; earbuds: filled with noise cancellation on, outlined otherwise;
               ;; transparency and adaptive add their own small icon
               (my/airpods--icon (if (eq mode 'anc) "nf-md-earbuds" "nf-md-earbuds_outline") 'my/ml-dim)
               (if (memq mode '(transparency adaptive))
                   (concat " " (my/airpods--icon (alist-get mode my/airpods-mode-icons) 'my/ml-dim))
                 "")
               (if (my/airpods--mic-on-p) (concat " " (my/airpods--icon "nf-md-microphone" 'warning)) "")
               ;; %% twice: the mode line reads % itself
               (if low (propertize (format " %d%%%%" low) 'face (if warn 'warning 'my/ml-dim)) ""))
       'mouse-face 'my/ml-hover
       'help-echo (concat (my/airpods-summary) "\nClick: AirPods page (SPC m h menu) · right-click: modes")
       'local-map (my/ml--map #'my/airpods-page #'my/airpods--tray-items))))
   ((and (eq my/airpods-tray t) my/airpods--known)
    (propertize (my/airpods--icon "nf-md-earbuds_off_outline" 'shadow)
                'mouse-face 'my/ml-hover
                'help-echo (format "%s: not connected · click for the AirPods page" (cdr my/airpods--known))
                'local-map (my/ml--map #'my/airpods-page #'my/airpods--tray-items)))))

(declare-function my/ml--map "modeline")

(defun my/airpods--tray-items ()
  (if (my/airpods-connected-p)
      (append (mapcar (pcase-lambda (`(,mode ,_ ,label ,_))
                        (list (capitalize label) (lambda () (interactive) (my/airpods-set-mode mode))
                              :button (cons :radio (eq mode (plist-get my/airpods--state :mode)))))
                      my/airpods-modes)
              (list "--" (list "Microphone…" #'my/audio-pick-mic)
                    (list "AirPods page" #'my/airpods-page)))
    (list (list "Connect" #'my/airpods-connect) (list "AirPods page" #'my/airpods-page))))

(with-eval-after-load 'modeline
  (add-to-list 'my/ml-tray-functions #'my/airpods-tray-icon))

(defun my/airpods-connect ()
  "Connect the paired AirPods (take them from the Mac)."
  (interactive)
  (let ((known (or my/airpods--known (setq my/airpods--known (my/airpods--find "Paired"))
                   (user-error "No AirPods paired (KDE: Bluetooth › Pair Device…)"))))
    (message "Connecting %s…" (cdr known))
    (make-process :name "airpods-connect" :noquery t :connection-type 'pipe
                  :command (list "bluetoothctl" "connect" (car known))
                  :sentinel (lambda (proc _)
                              (unless (process-live-p proc)
                                (if (zerop (process-exit-status proc))
                                    (run-at-time 2 nil #'my/airpods-check)
                                  (message "Couldn't connect %s (in the case, lid shut? on the Mac?)"
                                           (cdr known))))))))

(defun my/airpods-disconnect ()
  "Let the AirPods go (so the Mac or phone can have them)."
  (interactive)
  (when-let ((known my/airpods--known))
    (setq my/airpods--letting-go t)     ; not a drop: don't reconnect
    (my/airpods--stop)
    (call-process "timeout" nil 0 nil "5" "bluetoothctl" "disconnect" (car known))
    (my/airpods--changed)))

;; the page

(defvar my/airpods-page-buffer "*AirPods*")

(defvar my/airpods-page-width 76
  "Columns the AirPods page opens with.")

(defvar my/airpods-page-sections '(my/airpods-page--status my/airpods-page--battery
                                   my/airpods-page--modes my/airpods-page--mic
                                   my/airpods-page--isolation my/airpods-page--mic-side)
  "What the AirPods page shows, top to bottom: functions inserting a
section each.  Add yours, drop or reorder them.")

(defun my/airpods-page--heading (title)
  (insert "\n  " (propertize title 'face 'bold) "\n"))

(defun my/airpods-page--row (text action &optional now)
  "A clickable row TEXT running ACTION; NOW marks the current choice."
  (insert (propertize (concat (if now (propertize "  ● " 'face 'success) "  ○ ") text "\n")
                      'my/airpods-action action
                      'mouse-face 'highlight
                      'help-echo "RET or click")))

(defun my/airpods-page--status ()
  (insert "\n  " (my/airpods--icon (if (my/airpods-connected-p) "nf-md-earbuds" "nf-md-earbuds_off_outline"))
          "  " (propertize (or (plist-get my/airpods--state :name) (cdr my/airpods--known) "AirPods")
                           'face '(:weight bold :height 1.2)))
  (if (not (my/airpods-connected-p))
      (insert (propertize "   not connected\n" 'face 'shadow)
              (propertize "  c connects them (take them out of the case first)\n" 'face 'shadow))
    (let ((ear (plist-get my/airpods--state :ear)))
      (insert (propertize (concat "   connected"
                                  (if ear (format " · %s" (mapconcat (lambda (e) (pcase e ("in" "in ear") ("out" "out") ("case" "in case") (_ e)))
                                                                     ear " / "))
                                    ""))
                          'face 'shadow)
              "\n"))))

(defun my/airpods--ago (time)
  (let ((s (- (float-time) time)))
    (cond ((< s 120) "just now")
          ((< s 3600) (format "%d min ago" (/ s 60)))
          ((< s 86400) (format "%dh ago" (/ s 3600)))
          (t (format "%d days ago" (/ s 86400))))))

(defun my/airpods-page--battery-row (label level status &optional low dim note)
  (insert (format "    %-6s " label)
          (propertize (make-string (round level 10) ?━)
                      'face (cond (dim 'shadow) (low 'warning) (t 'success)))
          (propertize (make-string (- 10 (round level 10)) ?─) 'face 'shadow)
          (propertize (format " %3d%%%s" level (if (equal status "charging") " ⚡ charging" ""))
                      'face (cond (dim 'shadow) (low 'warning) (t 'default)))
          (if note (propertize (concat "   " note) 'face 'shadow) "")
          "\n"))

(defun my/airpods-page--battery ()
  (when-let ((battery (and (my/airpods-connected-p) (plist-get my/airpods--state :battery))))
    (my/airpods-page--heading "Battery")
    (dolist (part '(left right))
      (pcase (alist-get part battery)
        ((and `(,level ,status) (guard (not (equal status "disconnected"))))
         (my/airpods-page--battery-row (capitalize (symbol-name part)) level status
                                       (my/airpods--low-p level)))))
    ;; the case: live while it's open nearby, else when it was last seen
    (pcase (alist-get 'case battery)
      ((and `(,level ,status) (guard (not (equal status "disconnected"))))
       (my/airpods-page--battery-row "Case" level status))
      (_ (pcase my/airpods--case-seen
           (`(,level ,status ,time)
            (my/airpods-page--battery-row "Case" level status nil t
                                          (concat "last seen " (my/airpods--ago time))))
           (_ (insert (propertize "    Case   not seen yet: open it near the PC\n" 'face 'shadow))))))))

(defun my/airpods-page--modes ()
  (when (my/airpods-connected-p)
    (my/airpods-page--heading "Noise control")
    (let ((now (plist-get my/airpods--state :mode)))
      (pcase-dolist (`(,mode ,key ,label ,what) my/airpods-modes)
        (my/airpods-page--row (concat (format "%c  " key) (capitalize label)
                                      (propertize (concat "   " what) 'face 'shadow))
                              (lambda () (my/airpods-set-mode mode))
                              (eq mode now))))))

(defun my/airpods-page--mic ()
  (when (my/airpods-connected-p)
    (let ((ee (my/audio-through-ee-p))
          (now (my/audio-current-mic)))
      (my/airpods-page--heading (if ee "Microphone  (into EasyEffects)" "Microphone"))
      (dolist (mic (my/audio-mic-choices))
        (my/airpods-page--row (cdr mic)
                              (lambda () (my/audio-use-mic (car mic)))
                              (equal (car mic) now))))))

(declare-function my/ee-isolation "my-easyeffects")
(defvar my/ee-isolation-levels)

(defun my/airpods-page--isolation ()
  "Which voice isolation EasyEffects has on: shown only, your plugins are
set in EasyEffects."
  (when (my/audio-through-ee-p)
    (let ((now (assq (my/ee-isolation) my/ee-isolation-levels)))
      (insert "\n  " (propertize "Voice isolation  " 'face 'bold)
              (propertize (concat (nth 1 now) (if (eq (car now) 'off) "" " on")
                                  "   (your EasyEffects plugins)")
                          'face 'shadow)
              "\n"))))

(defconst my/airpods-mic-sides
  '((auto  "automatic" "whichever bud is in your ear")
    (right "right"     "always the right bud")
    (left  "left"      "always the left bud")))

(defun my/airpods-page--mic-side ()
  (when (my/airpods-connected-p)
    (my/airpods-page--heading "AirPods mic")
    (let ((now (or (plist-get my/airpods--state :micmode) 'auto)))
      (pcase-dolist (`(,side ,label ,what) my/airpods-mic-sides)
        (my/airpods-page--row (concat (capitalize label) (propertize (concat "   " what) 'face 'shadow))
                              (lambda () (my/airpods-set-mic-side side))
                              (eq side now))))))

(defun my/airpods-set-mic-side (side)
  "Which bud's mic the AirPods use: auto, right or left."
  (my/airpods--require)
  (process-send-string my/airpods--process (format "micmode %s\n" side))
  (setq my/airpods--state (plist-put my/airpods--state :micmode side))
  (message "AirPods mic: %s" (nth 1 (assq side my/airpods-mic-sides)))
  (my/airpods--changed))

(defun my/airpods-page--render ()
  (when-let ((buffer (get-buffer my/airpods-page-buffer)))
    (with-current-buffer buffer
      (let ((inhibit-read-only t) (line (line-number-at-pos)))
        (erase-buffer)
        (dolist (section my/airpods-page-sections)
          (ignore-errors (funcall section)))
        (goto-char (point-min))
        (forward-line (1- line))))))

(defun my/airpods-page-do ()
  "Run the row at point."
  (interactive)
  (if-let ((action (get-text-property (point) 'my/airpods-action)))
      (progn (funcall action) (my/airpods-page--render))
    (user-error "Nothing to do on this line")))

(defun my/airpods-page-click (event)
  (interactive "e")
  (mouse-set-point event)
  (my/airpods-page-do))

(defvar my/airpods-page-keys
  "RET pick  o n t a mode  N next  m mic  c connect  d disconnect  g refresh  q close"
  "The page's keys, for its title bar.")

(defun my/airpods-page--title ()
  ;; beside the code it's a panel (activity-bar.el titles it); this is for a
  ;; window of its own
  (if (fboundp 'my/music--title-bar)
      (my/music--title-bar "AirPods" my/airpods-page-keys
                           '(("nf-cod-refresh" "↻" "Refresh  (g)" my/airpods-page-refresh)
                             ("nf-cod-close" "✕" "Close  (q)" quit-window)))
    " AirPods"))

(define-derived-mode my/airpods-page-mode special-mode "AirPods"
  "AirPods: battery, noise control, microphone."
  (setq-local truncate-lines t)
  (setq header-line-format '(:eval (my/airpods-page--title)))
  (setq-local revert-buffer-function (lambda (&rest _) (my/airpods-page--render)))
  (hl-line-mode 1))

(defvar my/no-line-numbers-modes)
(with-eval-after-load 'line-numbers
  (add-to-list 'my/no-line-numbers-modes 'my/airpods-page-mode))

(defun my/airpods-page-refresh ()
  (interactive)
  (my/airpods-check)
  (my/airpods-page--render))

(defun my/airpods-page ()
  "The AirPods page, beside what you're doing."
  (interactive)
  (let ((buffer (get-buffer-create my/airpods-page-buffer)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'my/airpods-page-mode) (my/airpods-page-mode)))
    (my/airpods-page--render)
    (select-window (display-buffer-in-side-window
                    buffer `((side . right) (slot . 1) (window-width . ,my/airpods-page-width)
                             (window-parameters . ((no-delete-other-windows . t))))))))

(defun my/airpods-page-shown-p ()
  (when-let ((buffer (get-buffer my/airpods-page-buffer)))
    (get-buffer-window buffer)))

(defun my/airpods-page-toggle ()
  "Show the AirPods page, or close it (the activity bar's AirPods, SPC m H)."
  (interactive)
  (if-let ((window (my/airpods-page-shown-p)))
      (delete-window window)
    (my/airpods-page)))

(defun my/airpods-page--mode-key (mode)
  (lambda () (interactive) (my/airpods-set-mode mode) (my/airpods-page--render)))

(let ((map my/airpods-page-mode-map))
  (define-key map (kbd "RET") #'my/airpods-page-do)
  (define-key map [mouse-1] #'my/airpods-page-click)
  (define-key map "o" (my/airpods-page--mode-key 'off))
  (define-key map "n" (my/airpods-page--mode-key 'anc))
  (define-key map "t" (my/airpods-page--mode-key 'transparency))
  (define-key map "a" (my/airpods-page--mode-key 'adaptive))
  (define-key map "N" #'my/airpods-next-mode)
  (define-key map "m" #'my/audio-pick-mic)
  (define-key map "c" #'my/airpods-connect)
  (define-key map "d" #'my/airpods-disconnect)
  (define-key map "g" #'my/airpods-page-refresh)
  (define-key map "q" #'quit-window))

(with-eval-after-load 'evil
  (evil-set-initial-state 'my/airpods-page-mode 'normal)
  (evil-define-key 'normal my/airpods-page-mode-map
    (kbd "RET") #'my/airpods-page-do
    "o" (my/airpods-page--mode-key 'off)
    "n" (my/airpods-page--mode-key 'anc)
    "t" (my/airpods-page--mode-key 'transparency)
    "a" (my/airpods-page--mode-key 'adaptive)
    "N" #'my/airpods-next-mode
    "m" #'my/audio-pick-mic
    "c" #'my/airpods-connect
    "d" #'my/airpods-disconnect
    "g" #'my/airpods-page-refresh
    "q" #'quit-window))

(defvar my/music-mode-map)

(with-eval-after-load 'evil
  (evil-define-key 'normal 'global (kbd "<leader>mh") #'my/airpods-menu)
  (evil-define-key 'normal 'global (kbd "<leader>mi") #'my/audio-pick-mic)
  (evil-define-key 'normal 'global (kbd "<leader>mH") #'my/airpods-page-toggle)
  (with-eval-after-load 'my-music
    (evil-define-key 'normal my/music-mode-map "N" #'my/airpods-next-mode)))

(with-eval-after-load 'which-key
  (which-key-add-key-based-replacements "SPC m h" "AirPods")
  (which-key-add-key-based-replacements "SPC m i" "microphone")
  (which-key-add-key-based-replacements "SPC m H" "AirPods page"))

(provide 'my-airpods)

;;; my-airpods.el ends here
