;;; ui/theme-collection.el  -*- lexical-binding: t; -*-

;; More themes, and a picker that tries each one as you move to it

;; About fifty theme packages (300-odd themes): Catppuccin, Kanagawa,
;; Nord, Dracula, Gruvbox, Solarized, Monokai, Tokyo Night (doom), Ayu,
;; Kaolin, Darcula, Dark+ and the rest.  The picker (SPC l t, the
;; modeline, Settings, search) lists your own themes (`my/themes') first,
;; then every dark theme, then every light one.  Moving through the list
;; shows each theme; RET keeps it, C-g puts back what you had.
;;
;; A theme you like goes into your own list with M-x my/add-theme.

(require 'cl-lib)
(require 'seq)
(require 'package)

(declare-function consult--read "consult")
(defvar my/themes)

(defvar my/theme-packages
  '(catppuccin-theme kanagawa-themes nord-theme dracula-theme gruvbox-theme solarized-theme
    zenburn-theme hc-zenburn-theme monokai-theme monokai-pro-theme material-theme spacemacs-theme
    color-theme-sanityinc-tomorrow moe-theme kaolin-themes standard-themes doric-themes tao-theme
    nano-theme timu-spacegrey-theme timu-macos-theme timu-rouge-theme timu-caribbean-theme
    ample-theme gotham-theme cyberpunk-theme cyberpunk-2019-theme jetbrains-darcula-theme
    vscode-dark-plus-theme apropospriate-theme darktooth-theme alect-themes ayu-theme
    nordic-night-theme poet-theme nimbus-theme almost-mono-themes humanoid-themes
    flatland-theme challenger-deep-theme night-owl-theme oceanic-theme leuven-theme
    organic-green-theme srcery-theme subatomic-theme naysayer-theme wildcharm-theme)
  "Theme packages to have installed (on top of doom, ef and modus).")

(defun my/themes--ensure ()
  "Install any theme package that's missing (once, quietly)."
  (when-let ((missing (and (bound-and-true-p package--initialized)
                           (not noninteractive)
                           (seq-remove #'package-installed-p my/theme-packages))))
    (ignore-errors
      (package-refresh-contents)
      (dolist (p missing) (ignore-errors (package-install p))))))

(my/themes--ensure)

;; some packages ship a shared file next to their themes; it isn't one
(defvar my/themes--not-themes '(apropospriate ayu moe solarized spacemacs tao))

(defvar my/themes--light
  '(
    alect-light-alt alect-light almost-mono-cream almost-mono-white ample-light
    apropospriate-light ayu-light sanityinc-tomorrow-day doom-acario-light doom-ayu-light
    doom-bluloco-light doom-earl-grey doom-feather-light doom-flatwhite doom-gruvbox-light
    doom-homage-white doom-nord-light doom-oksolar-light doom-one-light doom-opera-light
    doom-plain doom-solarized-light doom-tomorrow-day doom-winter-is-coming-light doric-almond
    doric-beach doric-cherry doric-coral doric-earth doric-jade doric-light doric-lilac
    doric-marble doric-meadow doric-oak doric-siren doric-tiger doric-wind ef-arbutus
    ef-arcadia ef-cyprus ef-day ef-deuteranopia-light ef-duo-light ef-eagle ef-elea-light
    ef-frost ef-kassio ef-light ef-maris-light ef-melissa-light ef-orange ef-reverie ef-spring
    ef-summer ef-trio-light ef-tritanopia-light gruvbox-light-hard gruvbox-light-medium
    gruvbox-light-soft humanoid-light kanagawa-lotus kaolin-breeze kaolin-light
    kaolin-mono-light kaolin-valley-light leuven material-light moe-light nano-light
    nano organic-green poet-monochrome poet solarized-apple-light solarized-carbon-light
    solarized-dawnfox solarized-dayfox solarized-everforest-light solarized-flexoki-light
    solarized-gruvbox-light solarized-kanagawa-lotus solarized-light-high-contrast
    solarized-light solarized-selenized-light solarized-selenized-white spacemacs-light
    standard-light standard-light-tinted modus-operandi-deuteranopia modus-operandi
    modus-operandi-tinted modus-operandi-tritanopia tao-yang adwaita
    dichromacy light-blue tango tsdh-light whiteboard)
  "Themes with a light background (the rest are dark).")

(defun my/themes-all ()
  "Every theme there is: yours first, then dark ones, then light ones."
  (let* ((all (seq-remove (lambda (th) (memq th my/themes--not-themes)) (custom-available-themes)))
         (yours (seq-filter (lambda (th) (memq th all)) (bound-and-true-p my/themes)))
         (rest (sort (seq-difference all yours) (lambda (a b) (string< a b)))))
    (append yours
            (seq-remove (lambda (th) (memq th my/themes--light)) rest)
            (seq-filter (lambda (th) (memq th my/themes--light)) rest))))

(defun my/themes--group (theme)
  (cond ((memq theme (bound-and-true-p my/themes)) "Yours")
        ((memq theme my/themes--light) "Light")
        (t "Dark")))

(defun my/themes--main-frame ()
  "The frame the picker's popup (a child frame) belongs to."
  (let ((frame (selected-frame)))
    (while (frame-parent frame) (setq frame (frame-parent frame)))
    frame))

(defun my/themes--show (theme)
  "Show THEME alone (no saving).  The panels, tabs and modeline work out
their colours from the selected frame, so it's the main one, not the popup."
  (with-selected-frame (my/themes--main-frame)
    (mapc #'disable-theme custom-enabled-themes)
    (when theme (load-theme theme t))))

(defun my/theme-read ()
  "Pick a theme, each shown as you move to it; C-g puts back the old one."
  (let* ((themes (my/themes-all))
         (before custom-enabled-themes)
         (names (mapcar #'symbol-name themes))
         (group (lambda (cand transform)
                  (if transform cand (my/themes--group (intern cand))))))
    (if (fboundp 'consult--read)
        (let ((picked nil) (done nil)
              (restore (lambda ()
                         (with-selected-frame (my/themes--main-frame)
                           (mapc #'disable-theme custom-enabled-themes)
                           (mapc (lambda (th) (load-theme th t)) (reverse before))))))
          (unwind-protect
              (setq picked
                    (consult--read names
                                   :prompt "Theme: "
                                   :require-match t
                                   :category 'theme
                                   :sort nil
                                   :default (and (car before) (symbol-name (car before)))
                                   :group group
                                   :state (lambda (action cand)
                                            (pcase action
                                              ;; a preview can still arrive after you've left
                                              ('preview (when (and cand (not done))
                                                          (ignore-errors (my/themes--show (intern cand)))))
                                              ('return (setq done t)
                                                       (unless cand (funcall restore)))))))
            (setq done t)
            ;; cancelled: back to what it was
            (unless picked (funcall restore)))
          (intern picked))
      (intern (completing-read "Theme: "
                               (lambda (string pred action)
                                 (if (eq action 'metadata)
                                     `(metadata (group-function . ,group) (display-sort-function . identity))
                                   (complete-with-action action names string pred)))
                               nil t)))))

;;; the same quiet look on every theme
;; ---------------------------------------------------------------------
;; Whatever the theme, after it loads:
;;
;;   - the fringes (the strips either side of the text) and the line
;;     number column are the background, not a stripe of their own
;;     (ayu-dark paints the fringes black on navy; modus and others give
;;     the numbers a band)
;;   - nothing in the tree, the pickers, popups or plain text is
;;     underlined: many themes underline italic (so the picker's group
;;     titles), buttons, search matches or neotree's entries.  Links and
;;     the squiggles under errors and spelling stay.

(defvar my/themes-no-underline
  '(italic button lazy-highlight isearch match highlight show-paren-match
    ido-first-match package-name tabulated-list-fake-header)
  "Faces never underlined, on top of `my/themes-no-underline-prefixes'.")

(defvar my/themes-no-underline-prefixes
  '("neo-" "vertico" "consult-" "completions-" "company-" "corfu-" "marginalia-"
    "orderless-" "which-key-" "ido-" "embark-" "my/settings-" "my/git-")
  "Faces whose names start with one of these are never underlined.")

(defun my/themes--plain-underline-p (face)
  "Non-nil if FACE itself (not what it inherits) has a straight underline."
  (let ((u (face-attribute face :underline nil nil)))
    (and u (not (eq u 'unspecified))
         (not (and (consp u) (eq (plist-get u :style) 'wave))))))

(defun my/themes-tidy (&rest _)
  "Take out the bits of the current theme that don't fit: coloured
fringes and underlines where they mean nothing."
  (let ((bg (face-attribute 'default :background nil t)))
    (when (and (stringp bg) (not (string-prefix-p "unspecified" bg)))
      (set-face-attribute 'fringe nil :background bg)
      ;; the numbers' colours stay; only the band behind them goes
      (dolist (face '(line-number line-number-current-line
                      line-number-major-tick line-number-minor-tick))
        (when (facep face) (set-face-attribute face nil :background bg)))))
  (dolist (face (face-list))
    (when (and (or (memq face my/themes-no-underline)
                   (let ((name (symbol-name face)))
                     (seq-some (lambda (prefix) (string-prefix-p prefix name))
                               my/themes-no-underline-prefixes)))
               (my/themes--plain-underline-p face))
      (set-face-attribute face nil :underline nil))))

;; after the theme and the panels' own hooks (nothing there reads these)
(dolist (fn '(load-theme enable-theme))
  (advice-add fn :after #'my/themes-tidy))
(my/themes-tidy)

(provide 'theme-collection)

;;; theme-collection.el ends here
