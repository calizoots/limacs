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
  "What the AirPods last said: plist with :name :address :mode :battery :ear.")

;;; the helper
;; ---------------------------------------------------------------------

(defun my/airpods--changed ()
  (when (fboundp 'my/music-page-refresh) (my/music-page-refresh))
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
           (my/airpods--battery-warnings))
          (.ear (setq my/airpods--state (plist-put my/airpods--state :ear .ear)))))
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
  (setq my/airpods--state (list :name name :address address))
  (setq my/airpods--process
        (make-process :name "airpods" :noquery t :connection-type 'pipe
                      :command (list "python3" "-I" my/airpods-helper address)
                      :filter #'my/airpods--filter
                      :sentinel (lambda (proc _)
                                  (unless (process-live-p proc)
                                    (when (eq proc my/airpods--process)
                                      (setq my/airpods--process nil
                                            my/airpods--state nil)
                                      (my/airpods--changed))))))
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

(defun my/airpods--find ()
  "The connected AirPods as (ADDRESS . NAME), or nil."
  (with-temp-buffer
    (when (ignore-errors (zerop (call-process "bluetoothctl" nil t nil "devices" "Connected")))
      (goto-char (point-min))
      (catch 'found
        (while (re-search-forward "^Device \\([0-9A-F:]\\{17\\}\\) \\(.*\\)$" nil t)
          (when (string-match-p my/airpods-name-regexp (match-string 2))
            (throw 'found (cons (match-string 1) (match-string 2)))))))))

(defun my/airpods-check ()
  "Start talking to the AirPods if they're connected (and stop if not)."
  (interactive)
  (let ((found (my/airpods--find)))
    (cond ((and found (not (my/airpods-connected-p))) (my/airpods--start (car found) (cdr found)))
          ((and (not found) my/airpods--process) (my/airpods--stop) (my/airpods--changed)))
    (when (called-interactively-p 'any)
      (message (if found (format "AirPods: %s" (cdr found)) "No AirPods connected")))))

(defun my/airpods--bluez-changed (interface changed &rest _)
  "BlueZ: a device's properties changed; AirPods connecting or going."
  (when (and (equal interface "org.bluez.Device1") (assoc "Connected" changed))
    ;; the audio side settles first: look a moment later
    (run-at-time 2 nil #'my/airpods-check)))

(when (and (not noninteractive)          ; not in batch runs (the tests)
           (featurep 'dbus) (ignore-errors (dbus-ping :system "org.bluez")))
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
  '((off . "nf-md-headphones") (anc . "nf-md-headphones_settings")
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
    ;; stderr apart: pactl warns there (a ’ in a device name) mid-JSON
    (when (ignore-errors (zerop (apply #'call-process "pactl" nil (list t nil) nil args)))
      (buffer-string))))

(defun my/audio-mics ()
  "Microphones to choose from: a list of (NAME . LABEL), monitors left out."
  (let ((json (my/audio--pactl "-f" "json" "list" "sources")))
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
                                    ((equal name "easyeffects_source") "Easy Effects (your mic, cleaned up)")
                                    ((and (stringp desc) (not (equal desc "(null)"))) desc)
                                    (t name))))))
                  (and json (ignore-errors
                              (json-parse-string json :object-type 'alist :array-type 'list
                                                 :null-object nil :false-object nil)))))))

(defun my/audio-mic ()
  "The default microphone's name."
  (when-let ((out (my/audio--pactl "get-default-source")))
    (string-trim out)))

(defun my/audio--airpods-card ()
  (when-let ((address (plist-get my/airpods--state :address)))
    (concat "bluez_card." (replace-regexp-in-string ":" "_" address))))

(defun my/audio-use-mic (name)
  "Make NAME the microphone (the AirPods' switches them to headset)."
  (let ((card (my/audio--airpods-card))
        (airpods (string-prefix-p "bluez_input." name)))
    (when card
      (if airpods
          (progn
            (unless (string-prefix-p "bluez_input." (or (my/audio-mic) ""))
              (setq my/audio--mic-before (my/audio-mic)))
            (my/audio--pactl "set-card-profile" card "headset-head-unit"))
        ;; music quality again
        (my/audio--pactl "set-card-profile" card "a2dp-sink")))
    (my/audio--pactl "set-default-source" name)
    (message "Microphone: %s" (or (cdr (assoc name (my/audio-mics))) name))
    (my/airpods--changed)))

(defun my/audio-pick-mic ()
  "Choose the microphone."
  (interactive)
  (let* ((mics (my/audio-mics))
         (now (my/audio-mic))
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
  (let* ((now (or (my/audio-mic) ""))
         (on (string-prefix-p "bluez_input." now))
         (airpods (seq-find (lambda (m) (string-prefix-p "bluez_input." (car m))) (my/audio-mics))))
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

(defvar my/music-mode-map)

(with-eval-after-load 'evil
  (evil-define-key 'normal 'global (kbd "<leader>mh") #'my/airpods-menu)
  (evil-define-key 'normal 'global (kbd "<leader>mi") #'my/audio-pick-mic)
  (with-eval-after-load 'my-music
    (evil-define-key 'normal my/music-mode-map "N" #'my/airpods-next-mode)))

(with-eval-after-load 'which-key
  (which-key-add-key-based-replacements "SPC m h" "AirPods")
  (which-key-add-key-based-replacements "SPC m i" "microphone"))

(provide 'my-airpods)

;;; my-airpods.el ends here
