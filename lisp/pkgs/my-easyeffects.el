;;; pkgs/my-easyeffects.el  -*- lexical-binding: t; -*-

;; EasyEffects from Emacs: the mic it listens to

;; Your mic goes through EasyEffects' input chain (RNNoise and
;; DeepFilterNet isolate your voice) and apps record "Easy Effects
;; Source".  Your plugins and settings are yours: this only reads which
;; plugins are on (to show it), and does one thing:
;;
;;   its microphone    whichever mic you pick (the K66, the AirPods')
;;                     feeds EasyEffects, re-patched live in PipeWire:
;;                     no restart, apps keep recording Easy Effects
;;                     Source, voice isolation and all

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

;;; reading its settings (KDE-style ini files)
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

;;; what it's set to (read only: nothing here writes its settings)
;; ---------------------------------------------------------------------

(defun my/ee-input ()
  "The mic EasyEffects listens to (its name): as patched now, else as set."
  (or (my/ee-fed-by)
      (my/ee--get "easyeffectsrc" "[StreamInputs]" "inputDevice")))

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

;;; changing its mic: re-patched live, nothing restarted
;; ---------------------------------------------------------------------
;; EasyEffects' input chain starts at a node named ee_sie_<first plugin>;
;; the mic's capture ports are linked into its input_FL / input_FR.  A
;; switch links the new mic's ports there (a mono one, like the AirPods',
;; to both) and then unlinks the old: no gap, no restart, Easy Effects
;; Source stays where it is (so apps recording it keep their sound), and
;; nothing is written to its settings.  If EasyEffects restarts, it
;; listens to the mic its settings name again.

(defun my/ee--pw-link (&rest args)
  "pw-link ARGS (3 seconds at most): its output, or nil."
  (with-temp-buffer
    (when (ignore-errors (zerop (apply #'call-process "timeout" nil (list t nil) nil
                                       "3" "pw-link" args)))
      (buffer-string))))

(defun my/ee--links ()
  "EasyEffects' input links: a list of (LINK-ID SRC-ID SRC-PORT DST-ID DST-PORT),
from the mic into its first plugin."
  (let ((out (my/ee--pw-link "-l" "-I")) (links '()) src-id src-port)
    (dolist (line (split-string (or out "") "\n" t))
      (cond
       ;; a port of its own:  " 101 node:port"
       ((string-match "\\` *\\([0-9]+\\) \\(\\S-.*\\)\\'" line)
        (setq src-id (string-to-number (match-string 1 line))
              src-port (match-string 2 line)))
       ;; one of its links:   " 180   |->  235 node:port"
       ((string-match "\\` *\\([0-9]+\\) +|-> +\\([0-9]+\\) \\(\\S-.*\\)\\'" line)
        (let ((dst (match-string 3 line)))
          (when (and (string-match-p "\\`ee_sie_[^:]*:input_\\(FL\\|FR\\)\\'" dst)
                     (not (string-prefix-p "ee_" src-port)))
            (push (list (string-to-number (match-string 1 line)) src-id src-port
                        (string-to-number (match-string 2 line)) dst)
                  links))))))
    (nreverse links)))

(defun my/ee-fed-by ()
  "The mic EasyEffects is listening to now (its node name), or nil."
  (when-let ((link (car (my/ee--links))))
    (replace-regexp-in-string ":[^:]*\\'" "" (nth 2 link))))

(defun my/ee--capture-ports (name)
  "Mic NAME's capture ports: alist of (CHANNEL . ID), CHANNEL FL FR or MONO."
  (let ((ports '()))
    (dolist (line (split-string (or (my/ee--pw-link "-o" "-I") "") "\n" t))
      (when (and (string-match "\\` *\\([0-9]+\\) \\(.*\\):capture_\\([A-Z0-9]+\\)\\'" line)
                 (equal (match-string 2 line) name))
        (push (cons (match-string 3 line) (string-to-number (match-string 1 line))) ports)))
    ports))

(defun my/ee-feed (name)
  "Have EasyEffects listen to mic NAME, re-patched live.  Non-nil when done."
  (let ((links (my/ee--links))
        (ports (my/ee--capture-ports name)))
    (when (and links ports)
      ;; the new first, then the old: never a moment without a mic
      (pcase-dolist (`(,_link ,_src-id ,src-port ,dst-id ,dst) links)
        (let* ((channel (if (string-suffix-p "_FL" dst) "FL" "FR"))
               (port (or (cdr (assoc channel ports)) (cdr (assoc "MONO" ports))
                         (cdar ports))))
          (unless (string-prefix-p (concat name ":") src-port)
            (my/ee--pw-link (number-to-string port) (number-to-string dst-id)))))
      (pcase-dolist (`(,link ,_src-id ,src-port ,_dst-id ,_dst) links)
        (unless (string-prefix-p (concat name ":") src-port)
          (my/ee--pw-link "-d" (number-to-string link))))
      t)))

(provide 'my-easyeffects)

;;; my-easyeffects.el ends here
