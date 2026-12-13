;;; ui/panel-layout.el  -*- lexical-binding: t; -*-

;; Where panels go: the right column, the bottom strip, and dragging
;; between them

;; Everything right of the activity bar, under the tabs and above the
;; echo area, is laid out like this:
;;
;;   ┌tree┬───────────────────┬──────────┐
;;   │    │                   │ Claude   │
;;   │    │       code        ├──────────┤   the right column: one or
;;   │    │                   │ AirPods  │   two panels, one above the other
;;   ├────┴───────────────────┴──────────┤
;;   │   terminal   │   run   │ …        │   the bottom strip, full width
;;   └───────────────────────────────────┘
;;
;; The bottom strip is Emacs's own side windows.  The right column is
;; ordinary windows kept beside the code (side windows on the right would
;; run full height and cut the bottom strip short): anything opened "on
;; the right" (Claude, AirPods, Containers, the lyrics) comes here.  The
;; column never shows files, survives C-x 1, and never makes a third
;; column: a second panel goes above or below the first.
;;
;; Opening a panel from the bar swaps it into the column (AirPods takes
;; Claude's place and back); dragging one by its title bar can stack two.
;; The code is never replaced: a drop over the code is either its right
;; part (the column) or its lower edge (the bottom strip).

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(declare-function my/activity--sidebar-p "activity-bar")
(declare-function my/activity-render "activity-bar")
(declare-function my/panel-kind "activity-bar")
(declare-function my/panel--show "activity-bar")
(declare-function my/panel-decorate "activity-bar")
(declare-function my/panel--frame-p "activity-bar")
(declare-function my/panel-reset-size "activity-bar")
(declare-function my/panel--usual-width "activity-bar")
(declare-function my/panel--usual-height "activity-bar")
(declare-function my/panel--icon "activity-bar")
(declare-function my/panel--title "activity-bar")
(declare-function my/panel-to-tab "activity-bar")
(declare-function my/panel-to-frame "activity-bar")
(declare-function my/panel-close "activity-bar")
(declare-function my/menu "tabs")
(declare-function my/tab--face-color "tabs")
(declare-function my/tab--mix "tabs")
(declare-function my/tab--luma "tabs")
(defvar my/activity-buffer)

;;; what's what
;; ---------------------------------------------------------------------

(defun my/column-window-p (window)
  "Whether WINDOW is in the right column."
  (and (window-live-p window) (window-parameter window 'my/column)))

(defun my/column-windows (&optional frame)
  "The right column's windows in FRAME, top to bottom."
  (sort (seq-filter #'my/column-window-p (window-list frame 'nomini))
        (lambda (a b) (< (window-pixel-top a) (window-pixel-top b)))))

(defun my/code-window-p (window)
  "Whether WINDOW is code: not the bar, the tree, the column, a side panel."
  (and (window-live-p window)
       (not (window-minibuffer-p window))
       (not (window-parameter window 'window-side))
       (not (my/activity--sidebar-p window))
       (not (my/column-window-p window))))

(defun my/code-windows (&optional frame)
  (seq-filter #'my/code-window-p (window-list frame 'nomini)))

(defun my/panel--oldest (windows)
  "The window in WINDOWS used least recently."
  (car (sort (copy-sequence windows)
             (lambda (a b) (< (window-use-time a) (window-use-time b))))))

;;; the column
;; ---------------------------------------------------------------------

(defvar my/column-max 2
  "Most panels in the right column, one above the other.")

(defvar my/column-width 80
  "Columns the right column gets when its panel doesn't say.")

(defvar my/column--kind-params
  '(my-activity-terminal my-run-panel my-containers-panel my-problems-panel my-activity-git)
  "Window parameters that make a window one kind of panel.")

(add-to-list 'window-persistent-parameters '(my/column . writable))

(defun my/column--take (window buffer &optional alist)
  "Make WINDOW the column panel showing BUFFER (with ALIST's window parameters)."
  ;; nothing of the panel that was here before stays
  (dolist (param my/column--kind-params) (set-window-parameter window param nil))
  (set-window-dedicated-p window nil)
  (set-window-buffer window buffer)
  (set-window-dedicated-p window t)
  (set-window-prev-buffers window nil)
  (set-window-parameter window 'my/column t)
  (set-window-parameter window 'no-delete-other-windows t)
  (pcase-dolist (`(,param . ,value) (alist-get 'window-parameters alist))
    (set-window-parameter window param value))
  window)

(defun my/column--wanted-width (alist frame)
  "The column width ALIST asks for, in columns, or nil."
  (pcase (alist-get 'window-width alist)
    ((and (pred integerp) n) n)
    ((and (pred floatp) f) (round (* f (frame-width frame))))))

(defun my/column--fit (window alist)
  "Give the column the width ALIST asks of WINDOW (a number or a function)."
  (let ((wanted (alist-get 'window-width alist)))
    (if (functionp wanted)
        (ignore-errors (funcall wanted window))
      (when-let ((width (my/column--wanted-width alist (window-frame window))))
        (ignore-errors (window-resize window (- width (window-total-width window)) t 'preserved))))
    (window-preserve-size window t t)))

(defun my/column--create (buffer alist)
  "Open the right column, beside the code, showing BUFFER; return its window."
  (let* ((main (window-main-window))
         (room (- (window-total-width main) window-min-width 20))
         (width (min (or (my/column--wanted-width alist (window-frame main)) my/column-width)
                     (max window-min-width room)))
         ;; the code (and the tree) stay one block, the column another
         (window (let ((window-combination-limit t))
                   (split-window main (- width) 'right))))
    (my/column--take window buffer alist)
    (my/column--fit window alist)
    window))

;; room for the column: the window limit

(defvar my/panel-max-windows 3
  "Most windows side by side in a tab: the tree, the code windows and the
right column (one, however many panels it holds).  Opening the column
past this asks to close a code window; 0 never does.")

(defvar my/panel-room-off nil
  "Non-nil: no limit (while a session puts its windows back).")

(defun my/panel--counted-windows ()
  "What counts towards `my/panel-max-windows' now: the tree, the code
windows and one window of the column."
  (append (seq-filter #'my/activity--sidebar-p (window-list nil 'nomini))
          (my/code-windows)
          (seq-take (my/column-windows) 1)))

(defun my/panel--make-room ()
  "Before the column opens: keep within `my/panel-max-windows'.
Only a code window can go, never the last one or the tree, and only if
you say so."
  (when (and (> my/panel-max-windows 0) (not my/panel-room-off)
             this-command)               ; something you did, not a timer
    (when (>= (length (my/panel--counted-windows)) my/panel-max-windows)
      (let* ((code (my/code-windows))
             (other (my/panel--oldest (remq (selected-window) code))))
        (when (and (cdr code) other
                   (y-or-n-p (format "No room on the right: close the window showing %s? "
                                     (buffer-name (window-buffer other)))))
          (delete-window other))))))

(defun my/column-display (buffer alist)
  "Show BUFFER in the right column (what `display-buffer-in-side-window'
does on the right, here).  With a column open, BUFFER takes the place of
its panel used least recently; while a session or a timer opens things,
it goes underneath instead, while there's room."
  (or (seq-find (lambda (w) (eq (window-buffer w) buffer)) (my/column-windows))
      (let ((column (my/column-windows)))
        (cond
         ((and column (or my/panel-room-off (not this-command))
               (< (length column) my/column-max))
          (let ((window (let ((ignore-window-parameters t))
                          (split-window (car (last column)) nil 'below))))
            (my/column--take window buffer alist)))
         (column
          (let ((window (my/panel--oldest column)))
            (my/column--take window buffer alist)
            (my/column--fit window alist)
            window))
         (t
          (my/panel--make-room)
          (my/column--create buffer alist))))))

(defun my/column--instead-of-right-side (fn buffer alist)
  "Around `display-buffer-in-side-window': the right side is the column."
  (if (and (eq (alist-get 'side alist) 'right)
           (not (window-minibuffer-p (selected-window))))
      (condition-case nil
          (my/column-display buffer alist)
        ;; no room to split (a tiny frame): as Emacs would
        (error (funcall fn buffer alist)))
    (funcall fn buffer alist)))

(advice-add 'display-buffer-in-side-window :around #'my/column--instead-of-right-side)

;; nothing else lands in the column, and ediff never starts there

(defun my/column--leave ()
  "If the column (or a side panel) has focus, move to a code window."
  (when (or (my/column-window-p (selected-window))
            (window-parameter (selected-window) 'window-side))
    (when-let ((code (car (my/code-windows))))
      (select-window code))))

(add-hook 'ediff-before-setup-hook #'my/column--leave)

;; sessions saved before the column: their right-hand panels move in

(defun my/column-adopt ()
  "Move any side windows on the right (an older session's) into the column."
  (dolist (window (window-list nil 'nomini))
    (when (and (window-live-p window) (eq (window-parameter window 'window-side) 'right))
      (let ((buffer (window-buffer window))
            (width (window-total-width window))
            (params (seq-filter #'cdr (mapcar (lambda (p) (cons p (window-parameter window p)))
                                              my/column--kind-params))))
        (delete-window window)
        (let ((my/panel-room-off t))
          (my/column-display buffer `((window-width . ,width) (window-parameters . ,params))))))))

;;; dropping a dragged panel: where, by the layout
;; ---------------------------------------------------------------------

(defun my/layout--edges-union (windows)
  "The pixel edges (LEFT TOP RIGHT BOTTOM) around all of WINDOWS."
  (let ((edges (mapcar #'window-pixel-edges windows)))
    (list (apply #'min (mapcar #'car edges)) (apply #'min (mapcar #'cadr edges))
          (apply #'max (mapcar #'caddr edges)) (apply #'max (mapcar #'cadddr edges)))))

(defun my/layout--bottom-windows (except)
  (seq-filter (lambda (w) (and (not (eq w except)) (eq (window-parameter w 'window-side) 'bottom)))
              (window-list (window-frame except) 'nomini)))

(defun my/layout--workspace (frame)
  "Pixel edges of the tree, code and column together, with the bottom strip."
  (my/layout--edges-union
   (cons (window-main-window frame)
         (seq-filter (lambda (w) (eq (window-parameter w 'window-side) 'bottom))
                     (window-list frame 'nomini)))))

(defvar my/layout-bottom-band 0.2
  "The lower part of the tree, code and column (a share of their height)
that means \"the bottom strip\" when a panel is let go there.")

(defvar my/layout-right-band 0.35
  "The right part of the code (a share of its width) that means \"the
right column\".")

(defun my/panel--column-target (panel)
  "Where PANEL goes when sent to the column: (below . LAST) while there's
room, (replace . OLDEST) when it's full, `column' when there's none.
Nil when PANEL already is the column."
  (let ((column (remq panel (my/column-windows (window-frame panel)))))
    (cond ((null column) (unless (my/column-window-p panel) 'column))
          ((< (length column) my/column-max) (cons 'below (car (last column))))
          (t (cons 'replace (my/panel--oldest column))))))

(defun my/panel--drop-target (panel x y)
  "Where PANEL lands if let go at X, Y (pixels in its frame):
`bottom', `column', (above . W), (below . W), (replace . W), or nil."
  (let* ((frame (window-frame panel))
         (under (and x y (window-at-x-y x y frame))))
    (when (and under (not (window-minibuffer-p under)))
      (pcase-let ((`(,_ ,top ,_ ,bottom) (window-pixel-edges (window-main-window frame))))
        (cond
         ;; the bottom strip: its own windows, or the lower edge of the
         ;; tree, code and column above it
         ((or (eq (window-parameter under 'window-side) 'bottom)
              (> y (- bottom (* my/layout-bottom-band (- bottom top)))))
          (unless (and (eq (window-parameter panel 'window-side) 'bottom)
                       (null (my/layout--bottom-windows panel)))
            'bottom))
         ;; the column: a half of one of its panels, or its place when full
         ((my/column-window-p under)
          (let ((others (remq panel (my/column-windows frame))))
            (cond ((eq under panel) nil)
                  ((>= (length others) my/column-max) (cons 'replace under))
                  ((< (- y (window-pixel-top under)) (/ (window-pixel-height under) 2))
                   (cons 'above under))
                  (t (cons 'below under)))))
         ;; the code: only its right part means anything (the column)
         ((my/code-window-p under)
          (pcase-let ((`(,l ,_ ,r ,_) (my/layout--edges-union (my/code-windows frame))))
            (when (> x (- r (* my/layout-right-band (- r l))))
              (my/panel--column-target panel)))))))))

(defun my/panel--drop-rect (panel target)
  "Pixel edges (LEFT TOP RIGHT BOTTOM, in PANEL's frame) of the space PANEL
would take for TARGET, or nil."
  (let ((frame (window-frame panel))
        (kind (my/panel-kind panel)))
    (pcase target
      ('bottom
       (if-let ((there (my/layout--bottom-windows panel)))
           ;; beside what's there: the strip shares out
           (pcase-let ((`(,l ,top ,r ,b) (my/layout--edges-union there)))
             (list (/ (+ l r) 2) top r b))
         (pcase-let ((`(,l ,_ ,r ,b) (my/layout--workspace frame)))
           (list l (- b (* (my/panel--usual-height kind) (frame-char-height frame))) r b))))
      ('column
       (pcase-let ((`(,_ ,top ,r ,b) (window-pixel-edges (window-main-window frame))))
         (list (- r (* (or (my/panel--usual-width kind panel) my/column-width)
                       (frame-char-width frame)))
               top r b)))
      (`(above . ,w) (pcase-let ((`(,l ,top ,r ,b) (window-pixel-edges w)))
                       (list l top r (/ (+ top b) 2))))
      (`(below . ,w) (pcase-let ((`(,l ,top ,r ,b) (window-pixel-edges w)))
                       (list l (/ (+ top b) 2) r b)))
      (`(replace . ,w) (window-pixel-edges w)))))

(defun my/panel--drop-label (target)
  (pcase target
    ('bottom "Bottom") ('column "Right")
    (`(above . ,_) "Top half") (`(below . ,_) "Bottom half")
    (`(replace . ,w) (concat "Instead of " (or (my/panel--title (my/panel-kind w))
                                               (buffer-name (window-buffer w)))))))

(defun my/panel--drop-icon (target)
  (pcase target
    ('bottom (my/panel--icon "nf-cod-layout_panel" "▁"))
    ('column (my/panel--icon "nf-cod-layout_sidebar_right" "▐"))
    (`(above . ,_) (my/panel--icon "nf-cod-arrow_up" "↑"))
    (`(below . ,_) (my/panel--icon "nf-cod-arrow_down" "↓"))
    (`(replace . ,_) (my/panel--icon "nf-cod-arrow_swap" "⇄"))))

(defun my/panel--drop-hint (target)
  (if target (concat "Drop: " (downcase (my/panel--drop-label target)))
    "Drop: nowhere (let go to leave it)"))

;;; moving it there
;; ---------------------------------------------------------------------

(defun my/panel--mark (window kind)
  "Make WINDOW the KIND panel, wherever it is."
  (pcase kind
    ('terminal (set-window-parameter window 'my-activity-terminal t))
    ('run (set-window-parameter window 'my-run-panel t))
    ('containers (set-window-parameter window 'my-containers-panel t))
    ('problems (set-window-parameter window 'my-problems-panel t))))

(defun my/panel--free-slot (side except)
  "A slot on SIDE that no window but EXCEPT is in."
  (1+ (apply #'max -1 (delq nil (mapcar (lambda (w)
                                          (and (not (eq w except))
                                               (eq (window-parameter w 'window-side) side)
                                               (window-parameter w 'window-slot)))
                                        (window-list nil 'nomini))))))

(defun my/panel--draggable-p (window)
  (and (window-live-p window)
       ;; not in a frame of its own (the popped-out lyrics): nowhere to drop
       (not (my/panel--frame-p (window-frame window)))
       (memq (my/panel-kind window) '(terminal run containers problems claude airpods lyrics update stashes))))

(defun my/panel-drop (window target)
  "Move the panel in WINDOW to TARGET (see `my/panel--drop-target')."
  (when target
    (let* ((buffer (window-buffer window))
           (kind (my/panel-kind window))
           (new
            (pcase target
              ('bottom
               (let ((slot (my/panel--free-slot 'bottom window)))
                 (delete-window window)
                 (let ((new (display-buffer-in-side-window buffer `((side . bottom) (slot . ,slot)))))
                   (set-window-parameter new 'no-delete-other-windows t)
                   new)))
              ('column
               (delete-window window)
               (my/panel--make-room)
               (my/column--create buffer nil))
              (`(,(and where (or 'above 'below)) . ,w)
               (delete-window window)
               (when (window-live-p w)
                 (my/column--take (let ((ignore-window-parameters t)) (split-window w nil where))
                                  buffer)))
              (`(replace . ,w)
               (delete-window window)
               (when (window-live-p w) (my/column--take w buffer))))))
      (when (window-live-p new)
        (my/panel--mark new kind)
        (my/panel-reset-size new)
        (select-window new))
      (my/panel-decorate)
      (my/activity-render))))

;;; the preview: a see-through box over the space it would take
;; ---------------------------------------------------------------------

(defvar my/panel-drop-label t
  "Non-nil: the drop preview says where (an icon and a word, in its middle).")

(defvar my/panel--preview nil "The drop preview's frame (a child frame), once made.")
(defvar my/panel--preview-at nil "Where the preview was last put.")

(defun my/panel--accent ()
  (or (my/tab--face-color 'cursor :background nil)
      (my/tab--face-color 'link :foreground "#3574f0")))

(defun my/panel--preview-colours (frame)
  "Colour FRAME from the theme: the accent, a little toward the background
\(a lighter wash on light themes), its edge the accent itself."
  (let* ((bg (my/tab--face-color 'default :background "#1e1f22"))
         (fg (my/tab--face-color 'default :foreground "#dfe1e5"))
         (dark (< (my/tab--luma bg) 0.5))
         (accent (my/panel--accent)))
    (modify-frame-parameters frame `((background-color . ,(my/tab--mix accent bg (if dark 0.75 0.6)))
                                     (alpha-background . ,(if dark 30 22))))
    (set-face-background 'child-frame-border accent frame)
    (set-face-foreground 'default fg frame)))

(defun my/panel--preview-frame (parent)
  "The preview frame over PARENT, made the first time."
  (unless (and (frame-live-p my/panel--preview)
               (eq (frame-parent my/panel--preview) parent))
    (when (frame-live-p my/panel--preview) (delete-frame my/panel--preview))
    (let ((buffer (get-buffer-create " *panel drop*")))
      (with-current-buffer buffer
        (setq-local mode-line-format nil header-line-format nil
                    cursor-type nil cursor-in-non-selected-windows nil
                    truncate-lines t))
      (setq my/panel--preview
            ;; nothing of ours (the bar, tabs) belongs in it
            (let ((after-make-frame-functions nil))
              (make-frame `((parent-frame . ,parent) (minibuffer . nil) (visibility . nil)
                            (undecorated . t) (no-accept-focus . t) (no-focus-on-map . t)
                            (no-other-frame . t) (skip-taskbar . t) (unsplittable . t)
                            (desktop-dont-save . t) (my/panel-preview . t)
                            (internal-border-width . 0) (child-frame-border-width . 2)
                            (left-fringe . 0) (right-fringe . 0)
                            (vertical-scroll-bars . nil) (horizontal-scroll-bars . nil)
                            (menu-bar-lines . 0) (tool-bar-lines . 0) (tab-bar-lines . 0)
                            (cursor-type . nil)))))
      (let ((window (frame-root-window my/panel--preview)))
        (set-window-buffer window buffer)
        (set-window-dedicated-p window t))
      (setq my/panel--preview-at nil)))
  my/panel--preview)

(defun my/panel--insert-label (target height)
  "TARGET's icon and name, in the middle of a preview HEIGHT pixels tall."
  (let* ((icon (my/panel--drop-icon target))
         (family (plist-get (get-text-property 0 'face icon) :family))
         (label (concat (propertize (substring-no-properties icon)
                                    'face (list :family (or family 'unspecified) :height 1.6))
                        (propertize "  " 'face '(:height 1.6))
                        (propertize (my/panel--drop-label target)
                                    'face '(:weight semibold :height 1.25))))
         (line (round (* 1.6 (frame-char-height)))) ; the icon's height sets the line's
         (width (string-pixel-width label)))
    ;; an empty line as tall as the space above, then the label centred
    (insert (propertize " " 'display `(space :width (1) :height (,(max 0 (/ (- height line) 2)))))
            "\n"
            (propertize " " 'display `(space :align-to (- center (,(/ width 2)))))
            label)))

(defun my/panel--preview-show (panel target)
  "Show the space PANEL would take for TARGET (nothing for nil)."
  (let ((rect (and target (my/panel--drop-rect panel target))))
    (if (not rect)
        (my/panel--preview-hide)
      (let ((frame (my/panel--preview-frame (window-frame panel))))
        (unless (equal my/panel--preview-at (cons rect target))
          (unless my/panel--preview-at        ; each drag: the theme's colours now
            (my/panel--preview-colours frame))
          (setq my/panel--preview-at (cons rect target))
          (pcase-let ((`(,l ,top ,r ,b) rect))
            (modify-frame-parameters frame `((left . ,l) (top . ,top)))
            (set-frame-size frame (max 1 (- r l 4)) (max 1 (- b top 4)) t)
            (with-current-buffer (window-buffer (frame-root-window frame))
              (let ((inhibit-read-only t))
                (erase-buffer)
                (when my/panel-drop-label
                  (my/panel--insert-label target (- b top 4))))))
          (make-frame-visible frame))))))

(defun my/panel--preview-hide ()
  (setq my/panel--preview-at nil)
  (when (and (frame-live-p my/panel--preview) (frame-visible-p my/panel--preview))
    (make-frame-invisible my/panel--preview)))

;;; the drag itself
;; ---------------------------------------------------------------------

(defun my/panel--mouse-xy (frame)
  "The mouse in FRAME's pixels, seen through the preview; nil off FRAME."
  (pcase (mouse-pixel-position)
    (`(,(pred (eq frame)) ,(and x (pred integerp)) . ,(and y (pred integerp)))
     (cons x y))
    (`(,(and over (guard (eq over my/panel--preview))) ,(and x (pred integerp)) . ,(and y (pred integerp)))
     (let ((at (frame-position over)))
       (cons (+ (car at) x) (+ (cdr at) y))))))

(defun my/panel--drag-end-p (event)
  "Whether EVENT lets go of the first button."
  (and (mouse-event-p event)
       (eq (event-basic-type event) 'mouse-1)
       (not (memq 'down (event-modifiers event)))))

(defun my/panel--drag-goes-on-p (event)
  "Whether a drag carries on after EVENT: everything but letting go of the
button or pressing a key (which cancels it)."
  (cond ((my/panel--drag-end-p event) nil)
        ((or (mouse-movement-p event) (mouse-event-p event)) t)
        ((memq (event-basic-type event) '(switch-frame select-window focus-in focus-out help-echo)) t)
        (t nil)))

(defun my/panel-drag (event)
  "Drag a panel by its title bar to the bottom strip or the right column.
While dragging, a see-through box shows the space it would take; a key
cancels."
  (interactive "e")
  (let* ((window (posn-window (event-start event)))
         (frame (and (windowp window) (window-frame window)))
         (start (and frame (my/panel--mouse-xy frame)))
         (preview (display-graphic-p))
         (moved nil)
         (target nil)
         end)
    (if (not (my/panel--draggable-p window))
        (when (window-live-p window) (select-window window))
      (unwind-protect
          (track-mouse
            (setq track-mouse 'dragging)
            (while (progn (setq end (read-event))
                          (my/panel--drag-goes-on-p end))
              (when (mouse-movement-p end)
                (let ((xy (my/panel--mouse-xy frame)))
                  ;; a few pixels of wobble isn't a drag
                  (when (and xy start (> (+ (abs (- (car xy) (car start)))
                                            (abs (- (cdr xy) (cdr start))))
                                         8))
                    (setq moved t))
                  (when moved
                    (setq target (and xy (my/panel--drop-target window (car xy) (cdr xy))))
                    (if preview
                        (condition-case nil (my/panel--preview-show window target)
                          (error (setq preview nil)))
                      (let ((message-log-max nil))
                        (message "%s" (my/panel--drop-hint target)))))))))
        (my/panel--preview-hide)
        (unless preview (message nil)))
      (cond
       ((not (my/panel--drag-end-p end)) nil) ; a key: cancelled
       ;; a double click comes through here as its second press
       ((memq 'double (event-modifiers end)) (my/panel-reset-size window))
       ((not moved) (select-window window))
       (t (my/panel-drop window target))))))

;;; the title bar's right-click menu
;; ---------------------------------------------------------------------

(defun my/panel-title-menu (event)
  "Right-click on a title bar: move, resize or close the panel."
  (interactive "e")
  (let* ((window (posn-window (event-start event)))
         (kind (my/panel-kind window))
         (draggable (my/panel--draggable-p window))
         (move (lambda (target) (lambda () (interactive) (my/panel-drop window target))))
         (to-column (and draggable (my/panel--column-target window))))
    (popup-menu
     (my/menu (or (my/panel--title kind) "Panel")
              (list
               (list "Usual size" (lambda () (interactive) (my/panel-reset-size window)))
               (and draggable
                    (list "Usual place" (lambda () (interactive)
                                          (let ((buffer (window-buffer window)))
                                            (delete-window window)
                                            (my/panel--show kind buffer)))))
               "--"
               (and draggable (not (eq (window-parameter window 'window-side) 'bottom))
                    (list "Move to the bottom" (funcall move 'bottom)))
               (and to-column (list "Move to the right" (funcall move to-column)))
               "--"
               (and kind (list "Own tab" (lambda () (interactive) (my/panel-to-tab window))))
               (and kind (list "Own window" (lambda () (interactive) (my/panel-to-frame window))))
               (list "Close" (lambda () (interactive) (my/panel-close window)))))
     event)))

(provide 'panel-layout)

;;; panel-layout.el ends here
