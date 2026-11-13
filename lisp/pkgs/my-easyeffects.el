;;; pkgs/my-easyeffects.el  -*- lexical-binding: t; -*-

;; EasyEffects from Emacs: voice isolation and the mic it listens to

;; Your mic goes through EasyEffects' input chain (RNNoise and
;; DeepFilterNet isolate your voice) and apps record "Easy Effects
;; Source".  This sets, from Emacs:
;;
;;   voice isolation   off · light (RNNoise) · strong (DeepFilterNet) · both
;;   its microphone    the one EasyEffects listens to: a wired mic you
;;                     pick (the K66) always feeds it and apps record
;;                     Easy Effects Source; the AirPods' mic goes to apps
;;                     as it is unless Settings › AirPods says otherwise
;;                     (the buds clean it up themselves)
;;
;; EasyEffects can't be told these while it runs (no D-Bus, and its
;; command line only loads presets), so a change is written to its
;; settings (~/.config/easyeffects/db/) and EasyEffects is restarted,
;; hidden: sound drops out for about a second.

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(defvar my/ee-db (expand-file-name "~/.config/easyeffects/db/")
  "EasyEffects' settings folder.")

(defconst my/ee-isolation-levels
  '((off    "off"    "your mic as it is")
    (light  "light"  "RNNoise: hiss and hum gone, light on your voice")
    (strong "strong" "DeepFilterNet: keyboards, fans, the room gone")
    (both   "both"   "RNNoise then DeepFilterNet: the most taken out"))
  "Voice isolation levels: (ID LABEL WHAT).")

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

(defun my/ee--on-p (file section)
  "Whether the plugin in FILE/SECTION is on (it's on unless bypassed)."
  (not (equal (my/ee--get file section "bypass") "true")))

(defun my/ee-isolation ()
  "The voice isolation level now."
  (let ((rn (my/ee--on-p "rnnoiserc" "[sie][RNNoise#0]"))
        (df (my/ee--on-p "deepfilternetrc" "[sie][DeepFilterNet#0]")))
    (cond ((and rn df) 'both) (df 'strong) (rn 'light) (t 'off))))

;;; changing it: written, then EasyEffects restarted
;; ---------------------------------------------------------------------

(defun my/ee--quit-and-wait ()
  "Quit EasyEffects (it saves its settings) and wait until it's gone."
  (when (my/ee-running-p)
    (call-process "easyeffects" nil 0 nil "--quit")
    (let ((end (+ (float-time) 6)))
      (while (and (my/ee-running-p) (< (float-time) end))
        (sleep-for 0.1)))))

(defun my/ee--start ()
  "Start EasyEffects hidden, on its own (not a child of Emacs)."
  (call-process "setsid" nil 0 nil "-f" "easyeffects" "--hide-window"))

(defun my/ee-apply (changes)
  "Write CHANGES, a list of (FILE SECTION KEY VALUE), and (re)start EasyEffects
(your mic always goes through it)."
  ;; after it quits: it writes its settings on the way out
  (my/ee--quit-and-wait)
  (pcase-dolist (`(,file ,section ,key ,value) changes)
    (my/ee--set file section key value))
  (my/ee--start))

(defun my/ee-set-isolation (level)
  "Set voice isolation to LEVEL (off light strong both)."
  (let ((rn (memq level '(light both)))
        (df (memq level '(strong both))))
    (my/ee-apply `(("rnnoiserc" "[sie][RNNoise#0]" "bypass" ,(if rn "false" "true"))
                   ("deepfilternetrc" "[sie][DeepFilterNet#0]" "bypass" ,(if df "false" "true"))))
    (message "Voice isolation: %s" (nth 1 (assq level my/ee-isolation-levels)))))

(defun my/ee-set-input (name)
  "Have EasyEffects listen to the mic NAME (started if it isn't running)."
  (if (equal name (my/ee-input))
      (unless (my/ee-running-p) (my/ee--start))
    (my/ee-apply `(("easyeffectsrc" "[StreamInputs]" "inputDevice" ,name)
                   ("easyeffectsrc" "[StreamInputs]" "useDefaultInputDevice" "false")))))

(declare-function my/with-vertico "my-vertico")

(defun my/ee-pick-isolation ()
  "Choose how much of what isn't your voice EasyEffects takes out."
  (interactive)
  (let* ((now (my/ee-isolation))
         (entries (mapcar (pcase-lambda (`(,id ,label ,what))
                            (cons (concat (capitalize label)
                                          (propertize (concat "   " what (if (eq id now) " · now" ""))
                                                      'face 'completions-annotations))
                                  id))
                          my/ee-isolation-levels))
         (pick (lambda ()
                 (interactive)
                 (my/ee-set-isolation (cdr (assoc (completing-read "Voice isolation: " entries nil t)
                                                  entries))))))
    (if (fboundp 'my/with-vertico) (my/with-vertico pick) (funcall pick))))

(provide 'my-easyeffects)

;;; my-easyeffects.el ends here
