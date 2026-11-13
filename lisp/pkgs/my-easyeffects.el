;;; pkgs/my-easyeffects.el  -*- lexical-binding: t; -*-

;; EasyEffects from Emacs: the mic it listens to

;; Your mic goes through EasyEffects' input chain (RNNoise and
;; DeepFilterNet isolate your voice) and apps record "Easy Effects
;; Source".  Your plugins are yours: this only reads which are on (to
;; show it), and sets one thing:
;;
;;   its microphone    the one EasyEffects listens to: a wired mic you
;;                     pick (the K66) always feeds it and apps record
;;                     Easy Effects Source; the AirPods' mic goes to apps
;;                     as it is unless Settings › AirPods says otherwise
;;                     (the buds clean it up themselves)
;;
;; EasyEffects can't be told that while it runs (no D-Bus, and its
;; command line only loads presets), so the mic is written to its
;; settings (~/.config/easyeffects/db/easyeffectsrc, that one line) and
;; EasyEffects is restarted, hidden: sound drops out for about a second.

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(defvar my/ee-db (expand-file-name "~/.config/easyeffects/db/")
  "EasyEffects' settings folder.")

(defconst my/ee-isolation-levels
  '((off    "off"    "no voice isolation plugin on")
    (light  "RNNoise" "on")
    (strong "DeepFilterNet" "on")
    (both   "RNNoise and DeepFilterNet" "on"))
  "What `my/ee-isolation' found, in words: (ID LABEL WHAT).")

;;; reading and writing its settings (KDE-style ini files)
;; ---------------------------------------------------------------------

(defun my/ee--file (name) (expand-file-name name my/ee-db))

(defun my/ee--get (file section key)
  "KEY's value in SECTION of settings FILE (a string), or nil."
  (let ((path (my/ee--file file)))
    (when (file-readable-p path)
      (with-temp-buffer
        (insert "\n")                   ; so a section on line 1 is found too
        (insert-file-contents path)
        (goto-char (point-min))
        (when (search-forward (concat "\n" section "\n") nil t)
          (let ((end (save-excursion (if (re-search-forward "^\\[" nil t) (match-beginning 0) (point-max)))))
            (when (re-search-forward (concat "^" (regexp-quote key) "=\\(.*\\)$") end t)
              (match-string 1))))))))

(defun my/ee--set (file section key value)
  "Set KEY to VALUE (a string) in SECTION of settings FILE."
  (let ((path (my/ee--file file)))
    (with-temp-buffer
      (when (file-readable-p path) (insert-file-contents path))
      (goto-char (point-min))
      (insert "\n")                     ; so a section on line 1 is found too
      (goto-char (point-min))
      (if (search-forward (concat "\n" section "\n") nil t)
          (let ((end (save-excursion (if (re-search-forward "^\\[" nil t) (match-beginning 0) (point-max)))))
            (if (re-search-forward (concat "^" (regexp-quote key) "=.*$") end t)
                (replace-match (concat key "=" value) t t)
              (goto-char end)
              (skip-chars-backward "\n")
              (insert "\n" key "=" value)))
        (goto-char (point-max))
        (skip-chars-backward "\n")
        (insert (if (bobp) "" "\n\n") section "\n" key "=" value))
      ;; the newline put first (a new section may have gone before it)
      (goto-char (point-min))
      (when (eq (char-after) ?\n) (delete-char 1))
      (goto-char (point-max))
      (skip-chars-backward "\n")
      (delete-region (point) (point-max))
      (insert "\n")
      (make-directory (file-name-directory path) t)
      (write-region (point-min) (point-max) path nil 'silent))))

;;; what it's set to
;; ---------------------------------------------------------------------

(defun my/ee-running-p ()
  (zerop (call-process "pgrep" nil nil nil "-x" "easyeffects")))

(defun my/ee-input ()
  "The mic EasyEffects listens to (its name)."
  (my/ee--get "easyeffectsrc" "[StreamInputs]" "inputDevice"))

(defun my/ee--on-p (plugin file section)
  "Whether PLUGIN (\"rnnoise#0\") is in your input chain and not bypassed."
  (and (member plugin (split-string (or (my/ee--get "easyeffectsrc" "[StreamInputs]" "plugins") "")
                                    "," t))
       (not (equal (my/ee--get file section "bypass") "true"))))

(defun my/ee-isolation ()
  "Which voice isolation plugins are on (read only: set them in EasyEffects)."
  (let ((rn (my/ee--on-p "rnnoise#0" "rnnoiserc" "[sie][RNNoise#0]"))
        (df (my/ee--on-p "deepfilternet#0" "deepfilternetrc" "[sie][DeepFilterNet#0]")))
    (cond ((and rn df) 'both) (df 'strong) (rn 'light) (t 'off))))

;;; changing it: written, then EasyEffects restarted
;; ---------------------------------------------------------------------

(defun my/ee--quit-and-wait (then)
  "Quit EasyEffects (it saves its settings), then call THEN once it's gone.
Waits on a timer, not in a loop: it can take seconds to quit, and Emacs
must keep drawing meanwhile (a loop here froze it on a blank window)."
  (if (not (my/ee-running-p))
      (funcall then)
    (call-process "timeout" nil 0 nil "5" "easyeffects" "--quit")
    (let ((end (+ (float-time) 12))
          (timer nil))
      (setq timer (run-at-time 0.2 0.2
                               (lambda ()
                                 (when (or (not (my/ee-running-p)) (> (float-time) end))
                                   (cancel-timer timer)
                                   (funcall then))))))))

(defun my/ee--start ()
  "Start EasyEffects hidden, on its own (not a child of Emacs)."
  (call-process "setsid" nil 0 nil "-f" "easyeffects" "--hide-window"))

(defun my/ee-apply (changes &optional done)
  "Write CHANGES, a list of (FILE SECTION KEY VALUE), and (re)start EasyEffects
\(your mic always goes through it); then call DONE.  Returns at once."
  ;; after it quits: it writes its settings on the way out
  (my/ee--quit-and-wait
   (lambda ()
     (pcase-dolist (`(,file ,section ,key ,value) changes)
       (my/ee--set file section key value))
     (my/ee--start)
     (when done (funcall done)))))

(defun my/ee-set-input (name)
  "Have EasyEffects listen to the mic NAME (started if it isn't running)."
  (if (equal name (my/ee-input))
      (unless (my/ee-running-p) (my/ee--start))
    (message "EasyEffects: switching to that mic…")
    (my/ee-apply `(("easyeffectsrc" "[StreamInputs]" "inputDevice" ,name)
                   ("easyeffectsrc" "[StreamInputs]" "useDefaultInputDevice" "false"))
                 (lambda () (message "EasyEffects: listening to the new mic")))))

(provide 'my-easyeffects)

;;; my-easyeffects.el ends here
