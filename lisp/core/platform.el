;;; core/platform.el  -*- lexical-binding: t; -*-

;; mac (first because is main now)

(setq mac-option-modifier 'meta)
(setq mac-right-option-modifier 'none)

(defvar my/mac-tool-dirs '("/opt/homebrew/bin" "/opt/homebrew/sbin"
                           "/opt/local/bin" "/opt/local/sbin"
                           "~/.cargo/bin" "~/.local/bin")
  "Where a Mac keeps tools that an app opened from the Dock doesn't see.
Homebrew and MacPorts (rg, fd, gls, git), rustup's cargo and
rust-analyzer, and the Claude Code installer all put theirs in one of
these.")

(defun my/platform-add-tool-dirs (dirs)
  "Put the folders in DIRS that exist in front of `exec-path' and PATH."
  (dolist (dir (reverse dirs))
    (let ((dir (expand-file-name dir)))
      (when (file-directory-p dir)
        (setq exec-path (cons dir (delete dir exec-path)))
        (setenv "PATH" (string-join (cons dir (delete dir (split-string (or (getenv "PATH") "") path-separator t)))
                                    path-separator))))))

(when (eq system-type 'darwin)
  (my/platform-add-tool-dirs my/mac-tool-dirs)
  ;; the mac's own ls can't group folders first; brew's coreutils can
  (when (executable-find "gls")
    (setq insert-directory-program "gls")
    (setq dired-listing-switches "-alh --group-directories-first")))

(provide 'platform)

;;; platform.el ends here
