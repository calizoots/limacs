;;; editor/buffers.el

(require 'cl-lib)
(require 'subr-x)

(defun kill-buffer-and-window ()
  "Kill the current buffer, then close its window."
  (interactive)
  (kill-buffer (current-buffer))
  (delete-window))

(global-set-key (kbd "C-c C-k") #'kill-buffer-and-window)

(defun my/find-buffer ()
  "Select a buffer to open in current window."
  (interactive)
  (let* ((all-buffers (mapcar #'buffer-name (buffer-list)))
         (choice (completing-read "find buffer: " all-buffers)))
    (when (and choice (not (string-empty-p choice)))
      (switch-to-buffer choice))))

(defun my/find-buffer-floating ()
  "Select a buffer using a beautifully custom-rendered floating childframe."
  (interactive)
  (let* ((all-buffers (mapcar #'buffer-name (buffer-list)))
         (choice (completing-read "Find Buffer: " all-buffers)))
    
    (when (and choice (not (string-empty-p choice)))
      (switch-to-buffer choice))))

;;; scratch buffers
;; ---------------------------------------------------------------------
;; SPC b s  the *scratch* buffer (made again if it was killed)
;; SPC b n  a new scratch buffer in the language you're in
;; (the Welcome page: e the Lisp *scratch*, E a fresh one)

(defvar my/scratch-modes
  '(("Rust" . rust-mode) ("TypeScript" . typescript-ts-mode) ("JavaScript" . js-ts-mode)
    ("Java" . java-mode) ("Python" . python-mode) ("JSON" . json-ts-mode)
    ("HTML" . web-mode) ("CSS" . css-ts-mode) ("Markdown" . markdown-mode)
    ("Emacs Lisp" . lisp-interaction-mode) ("Plain text" . text-mode))
  "Languages offered by `my/scratch-new-in'.")

(defun my/scratch ()
  "Go to the *scratch* buffer."
  (interactive)
  (my/scratch-elisp))

(defun my/scratch--note ()
  "Emacs's usual comment for the top of *scratch*."
  (substitute-command-keys
   (or (ignore-errors (eval (car (get 'initial-scratch-message 'standard-value)) t))
       ";; This buffer is for text that is not saved, and for Lisp evaluation.\n\n")))

(defun my/scratch-elisp (&optional fresh)
  "The Emacs Lisp *scratch* buffer, Emacs's usual comment at the top when
it's empty.  With FRESH (prefix argument), a new one beside it."
  (interactive "P")
  (let ((buffer (if fresh (generate-new-buffer "*scratch*") (get-buffer-create "*scratch*"))))
    (with-current-buffer buffer
      (unless (derived-mode-p 'lisp-interaction-mode) (lisp-interaction-mode))
      (when (zerop (buffer-size))
        (insert (my/scratch--note))
        (set-buffer-modified-p nil)))
    (switch-to-buffer buffer)
    (goto-char (point-max))
    buffer))

(defun my/scratch-elisp-new ()
  "A fresh Emacs Lisp scratch buffer, with the usual comment."
  (interactive)
  (my/scratch-elisp t))

(defun my/scratch--name (mode)
  (let* ((lang (downcase (string-remove-suffix "-mode" (string-remove-suffix "-ts-mode" (symbol-name mode)))))
         (base (format "*scratch: %s" lang)))
    (if (get-buffer (concat base "*"))
        (let ((n 2))
          (while (get-buffer (format "%s %d*" base n)) (setq n (1+ n)))
          (format "%s %d*" base n))
      (concat base "*"))))

(defun my/scratch-new-in (mode)
  "A new scratch buffer in MODE (highlighting, no language server: there's no file)."
  (interactive (list (cdr (assoc (completing-read "Scratch in: " my/scratch-modes nil t)
                                 my/scratch-modes))))
  (let ((buffer (generate-new-buffer (my/scratch--name mode))))
    (switch-to-buffer buffer)
    ;; language servers need a file; keep them from trying
    (cl-letf (((symbol-function 'lsp) #'ignore)
              ((symbol-function 'lsp-deferred) #'ignore))
      (funcall mode))
    (when (fboundp 'evil-insert-state) (evil-insert-state))
    buffer))

(defun my/scratch-new ()
  "A new scratch buffer in the same language as this one."
  (interactive)
  (my/scratch-new-in (if (and (derived-mode-p 'prog-mode 'text-mode)
                              (not (derived-mode-p 'lisp-interaction-mode)))
                         major-mode
                       'lisp-interaction-mode)))

(with-eval-after-load 'evil
  (evil-define-key 'normal 'global
    (kbd "<leader>bs") #'my/scratch
    (kbd "<leader>bn") #'my/scratch-new))

(with-eval-after-load 'which-key
  (which-key-add-key-based-replacements "SPC b s" "scratch")
  (which-key-add-key-based-replacements "SPC b n" "new scratch (this language)"))

;;; sessions: scratch buffers keep their text
;; ---------------------------------------------------------------------

(defun my/scratch--session-save ()
  (let (kept)
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when (and (string-prefix-p "*scratch" (buffer-name))
                   (not buffer-file-name)
                   (> (buffer-size) 0)
                   (not (equal (buffer-string) (my/scratch--note))))
          (push (list :name (buffer-name) :mode major-mode
                      :text (buffer-substring-no-properties (point-min) (point-max))
                      :point (point))
                kept))))
    (nreverse kept)))

(defun my/scratch--session-restore (kept)
  (dolist (entry kept)
    (let ((buffer (get-buffer-create (plist-get entry :name))))
      (with-current-buffer buffer
        ;; never over something written since
        (when (or (zerop (buffer-size)) (equal (buffer-string) (my/scratch--note)))
          (let ((mode (plist-get entry :mode)))
            (unless (eq major-mode mode)
              (cl-letf (((symbol-function 'lsp) #'ignore)
                        ((symbol-function 'lsp-deferred) #'ignore))
                (if (fboundp mode) (funcall mode) (lisp-interaction-mode)))))
          (erase-buffer)
          (insert (plist-get entry :text))
          (goto-char (min (point-max) (or (plist-get entry :point) (point-max))))
          (set-buffer-modified-p nil))))))

(with-eval-after-load 'my-session
  (my/session-define-part 'scratch
    :when 'before
    :save #'my/scratch--session-save
    :restore #'my/scratch--session-restore))

(provide 'buffers)

;;; buffers.el ends here
