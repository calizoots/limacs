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
;;   SPC m h   noise control: pick a mode with one key (h: headphones)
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
                            (mapcar (lambda (part) (cons (car part) (cdr part))) .battery))))
          (.ear (setq my/airpods--state (plist-put my/airpods--state :ear .ear)))))
  (my/airpods--changed))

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

(defun my/airpods-noise ()
  "Pick the AirPods' noise control mode, with one key."
  (interactive)
  (my/airpods--require)
  (let ((answer (read-multiple-choice
                 (format "AirPods (now %s)"
                         (or (nth 2 (assq (plist-get my/airpods--state :mode) my/airpods-modes)) "?"))
                 (mapcar #'cdr my/airpods-modes))))
    (my/airpods-set-mode (car (seq-find (lambda (m) (eq (nth 1 m) (car answer))) my/airpods-modes)))))

(defun my/airpods-next-mode ()
  "The next noise control mode, like squeezing the stem."
  (interactive)
  (my/airpods--require)
  (let* ((now (plist-get my/airpods--state :mode))
         (next (or (cadr (memq now my/airpods-cycle)) (car my/airpods-cycle))))
    (my/airpods-set-mode next)))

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
  (evil-define-key 'normal 'global (kbd "<leader>mh") #'my/airpods-noise)
  (with-eval-after-load 'my-music
    (evil-define-key 'normal my/music-mode-map "N" #'my/airpods-next-mode)))

(with-eval-after-load 'which-key
  (which-key-add-key-based-replacements "SPC m h" "AirPods noise control"))

(provide 'my-airpods)

;;; my-airpods.el ends here
