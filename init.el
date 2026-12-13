;;; init.el

;;; Author: lim3rence - s.c
;;; a real ass nigga was here

;; Bootstrap: the config's own folders (lisp/load-paths.el says which)

(load (expand-file-name "lisp/load-paths" user-emacs-directory) nil t)
(my/load-path-setup user-emacs-directory)

;; Discord status for code (M-x presence-mode); presence.el finds its own
;; folder from buffer-file-name, which a plain require leaves nil
(let ((buffer-file-name (locate-library "presence")))
  (require 'presence))
(require 'packages)

;; keybinds
(require 'my-keys)

;; core modules

(require 'etc)
(require 'languages)
(require 'settings)
(require 'platform)
(require 'buffers)
(require 'themes)
(require 'theme-collection)
(require 'tabs)
(require 'click-flash)
(require 'modeline)
(require 'activity-bar)
(require 'splash)
(require 'problems)
(require 'projects)

;; runtime
(require 'my-task)
(require 'my-task-ui)
(require 'my-run)
(require 'my-services)
(require 'my-drives)
(require 'my-session)
(require 'my-containers)
(require 'my-git)
(require 'my-update)
(require 'my-compare)

;; treesitter

(require 'my-treesit)
(require 'my-code)
(require 'my-editing)
(require 'my-new-project)
(require 'my-generated)
(require 'my-hover)

;; my packages

(require 'my-vertico)
(require 'my-evil)
(require 'my-ghostel)
(require 'my-company)
(require 'my-flycheck)
(require 'my-orderless)
(require 'my-which-key)
(require 'my-neotree)
(require 'my-tree)
(require 'my-smartparens)
(require 'my-all-the-icons)
(require 'my-consult)
(require 'my-marginalia)
(require 'my-ligatures)
(require 'my-diff-hl)
(require 'my-claude)
(require 'my-claude-follow)
(require 'my-yt-dlp)
(require 'my-music)
(require 'my-music-discord)
(require 'my-presence)
(require 'my-easyeffects)
(require 'my-airpods)
(require 'my-mail)
(require 'my-search)
(require 'my-java)

(require 'line-numbers)
;; last: it reads every module's defaults, then puts back what you changed
(require 'settings-list)

;;; init.el ends here
