;;; tests/test-panel-layout.el  -*- lexical-binding: t; -*-

;; the right column, the bottom strip, and dragging panels between them

(require 'activity-bar)
(require 'splash)

(defmacro my-test-with-tree-and-code (&rest body)
  "BODY in a tab with a tree-like sidebar window (TREE) and one code window."
  `(save-window-excursion
     (my-test-plain-windows)
     (let ((tree (split-window (selected-window) 20 'left)))
       (set-window-parameter tree 'my-activity-git t) ; counts as the sidebar
       (unwind-protect (progn ,@body)
         (when (window-live-p tree) (set-window-parameter tree 'my-activity-git nil))))))

(defmacro my-test-with-buffers (names &rest body)
  "BODY with each of NAMES bound to a fresh buffer of that name (killed after)."
  (declare (indent 1))
  `(let ,(mapcar (lambda (n) `(,(car n) (get-buffer-create ,(cadr n)))) names)
     (unwind-protect (progn ,@body)
       ,@(mapcar (lambda (n) `(kill-buffer ,(car n))) names))))

(defun my-test-right (buffer &optional slot)
  "Open BUFFER on the right, the way panels do."
  (display-buffer-in-side-window buffer `((side . right) (slot . ,(or slot 0)))))

(defun my-test-bottom (buffer &optional kind-param)
  (let ((window (display-buffer-in-side-window buffer '((side . bottom) (slot . 2)))))
    (when kind-param (set-window-parameter window kind-param t))
    window))

(defun my-test-at (window fx fy)
  "Frame pixel coordinates FX, FY (fractions) of the way across WINDOW."
  (pcase-let ((`(,l ,top ,r ,b) (window-pixel-edges window)))
    (list (min (1- r) (+ l (floor (* fx (- r l)))))
          (min (1- b) (+ top (floor (* fy (- b top))))))))

(defun my-test-target (panel window fx fy)
  (apply #'my/panel--drop-target panel (my-test-at window fx fy)))

;;; the right column
;; ---------------------------------------------------------------------

(ert-deftest layout/the-right-is-a-column-beside-the-code-not-a-side-window ()
  (my-test-with-buffers ((claude "*claude-code[proj]*"))
    (my-test-with-tree-and-code
     (let* ((code (selected-window))
            (window (my-test-right claude)))
       (should (my/column-window-p window))
       (should-not (window-parameter window 'window-side))
       (should (eq (window-in-direction 'right code) window))
       (should (eq (my/panel-kind window) 'claude))
       (should (window-dedicated-p window))
       ;; not code: files never go there, and C-x 1 keeps it
       (should-not (my/code-window-p window))
       (should (equal (my/code-windows) (list code)))
       (with-selected-window window
         (let ((shown (display-buffer (get-buffer-create " *test file*"))))
           (should-not (my/column-window-p shown))
           (kill-buffer " *test file*")))
       (delete-other-windows code)
       (should (window-live-p window))
       ;; the bottom strip runs under the column too
       (let ((term (my-test-bottom (get-buffer-create " *test terminal*"))))
         (should (>= (nth 2 (window-pixel-edges term)) (nth 2 (window-pixel-edges window))))
         (kill-buffer " *test terminal*"))))))

(ert-deftest layout/opening-a-panel-swaps-it-into-the-column ()
  ;; AirPods takes Claude's place in the same window, and back
  (my-test-with-buffers ((claude "*claude-code[proj]*") (airpods " *test airpods*"))
    (let ((this-command 'my/activity-click))
      (my-test-with-tree-and-code
       (let ((window (my-test-right claude)))
         (should (eq (my-test-right airpods 1) window))
         (should-not (get-buffer-window claude))
         (should (eq (my-test-right claude) window))
         (should-not (get-buffer-window airpods))
         (should (= (length (my/column-windows)) 1))
         (should (window-live-p tree)))))))

(ert-deftest layout/a-swapped-in-panel-is-no-longer-the-old-kind ()
  (my-test-with-buffers ((containers " *test containers*") (claude "*claude-code[proj]*"))
    (let ((this-command 'my/activity-click))
      (my-test-with-tree-and-code
       (let ((window (my-test-right containers)))
         (set-window-parameter window 'my-containers-panel t)
         (my-test-right claude)
         (should (eq (my/panel-kind window) 'claude))
         (should-not (window-parameter window 'my-containers-panel)))))))

(ert-deftest layout/timers-and-sessions-stack-instead-of-swapping ()
  (my-test-with-buffers ((a " *test a*") (b " *test b*") (c " *test c*"))
    (my-test-with-tree-and-code
     (let ((this-command nil))
       (my-test-right a)
       (my-test-right b)
       (should (equal (mapcar #'window-buffer (my/column-windows)) (list a b)))
       ;; full: then even a timer swaps
       (my-test-right c)
       (should (= (length (my/column-windows)) 2))
       (should (get-buffer-window c))))))

(ert-deftest layout/the-window-limit-asks-before-closing-code-and-never-the-tree ()
  (my-test-with-buffers ((panel " *test panel*"))
    (let ((this-command 'my/activity-click)
          (my/panel-max-windows 3))
      (my-test-with-tree-and-code
       (let ((other (split-window (selected-window) nil 'right)))
         ;; tree | code | code: "no" keeps both, the column opens anyway
         (my-test-right panel)
         (should (window-live-p other))
         (delete-window (get-buffer-window panel))
         ;; "yes" closes the other code window, not this one, not the tree
         (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
           (my-test-right panel))
         (should-not (window-live-p other))
         (should (window-live-p tree))
         (should (get-buffer-window panel))
         ;; tree | code | column is 3: the column counts once, stacked or not
         (should (= (length (my/panel--counted-windows)) 3)))))))

(ert-deftest layout/the-terminal-takes-claudes-place-until-claude-is-opened-again ()
  (my-test-with-buffers ((claude "*claude-code[proj]*") (term " *test terminal*"))
    (save-window-excursion
      (my-test-plain-windows)
      (cl-letf (((symbol-function 'my/activity--terminal-in-p) (lambda (b _) (eq b term))))
        (my-test-right claude)
        (my/activity-terminal)                    ; Claude goes
        (should (my/activity-terminal-p))
        (should-not (my/activity-claude-p))
        (my-test-right claude)                    ; forced back: both stay
        (should (my/activity-terminal-p))
        (should (my/activity-claude-p))
        (my/activity-terminal)                    ; terminal closed: normal again
        (my/activity-terminal)
        (should-not (my/activity-claude-p))
        (my/activity-terminal)
        (my-test-right claude)
        (let ((my/terminal-replaces-claude nil))  ; turned off
          (my/activity-terminal)
          (should (my/activity-claude-p)))))))

(ert-deftest layout/closing-the-last-code-window-beside-the-column-shows-welcome ()
  (my-test-with-buffers ((claude "*claude-code[proj]*"))
    (save-window-excursion
      (my-test-plain-windows)
      (let ((code (selected-window)))
        (my-test-right claude)
        (delete-window code)
        (should (window-live-p code))
        (should (equal (buffer-name (window-buffer code)) "*Welcome*"))))))

(ert-deftest layout/ediff-never-starts-in-the-column ()
  (my-test-with-buffers ((claude "*claude-code[proj]*"))
    (save-window-excursion
      (my-test-plain-windows)
      (let ((code (selected-window)))
        (select-window (my-test-right claude))
        (my/column--leave)
        (should (eq (selected-window) code))))))

(ert-deftest layout/an-older-sessions-right-side-windows-join-the-column ()
  (my-test-with-buffers ((containers " *test containers*"))
    (save-window-excursion
      (my-test-plain-windows)
      ;; as an old session would put it back: a real side window
      (let ((old (unwind-protect
                     (progn (advice-remove 'display-buffer-in-side-window
                                           #'my/column--instead-of-right-side)
                            (my-test-right containers))
                   (advice-add 'display-buffer-in-side-window :around
                               #'my/column--instead-of-right-side))))
        (set-window-parameter old 'my-containers-panel t)
        (should (eq (window-parameter old 'window-side) 'right))
        (my/column-adopt)
        (let ((window (get-buffer-window containers)))
          (should (my/column-window-p window))
          (should-not (window-parameter window 'window-side))
          (should (eq (my/panel-kind window) 'containers)))))))

;;; where a drop lands
;; ---------------------------------------------------------------------

(defmacro my-test-with-layout (&rest body)
  "BODY with tree | CODE | Claude (CLAUDE-WIN) and a terminal (TERM-WIN) below."
  `(my-test-with-buffers ((claude "*claude-code[proj]*") (term " *test terminal*")
                          (airpods " *test airpods*"))
     (let ((this-command 'my/panel-drag)
           (my/column-max 2))
       (my-test-with-tree-and-code
        (let* ((code (selected-window))
               (claude-win (my-test-right claude))
               (term-win (my-test-bottom term 'my-activity-terminal)))
          (ignore code claude-win term-win airpods)
          ,@body)))))

(ert-deftest layout/a-drop-lands-by-the-layout-not-the-window-under-it ()
  (my-test-with-layout
   ;; the right part of the code: into the column (under Claude)
   (should (equal (my-test-target term-win code 0.9 0.4) (cons 'below claude-win)))
   ;; the rest of the code: nothing, the code is never split or replaced
   (should-not (my-test-target term-win code 0.2 0.4))
   (should-not (my-test-target term-win code 0.5 0.4))
   ;; Claude's halves
   (should (equal (my-test-target term-win claude-win 0.5 0.1) (cons 'above claude-win)))
   (should (equal (my-test-target term-win claude-win 0.5 0.6) (cons 'below claude-win)))
   ;; the tree: nothing
   (should-not (my-test-target term-win tree 0.5 0.4))
   ;; the lower edge of the workspace is the bottom strip, for Claude
   (should (eq (my-test-target claude-win code 0.5 0.98) 'bottom))
   (should (eq (my-test-target claude-win term-win 0.5 0.5) 'bottom))
   ;; but the terminal is already the bottom strip
   (should-not (my-test-target term-win term-win 0.5 0.5))
   ;; Claude onto itself: nothing
   (should-not (my-test-target claude-win claude-win 0.5 0.5))))

(ert-deftest layout/a-full-column-means-taking-a-place ()
  (my-test-with-layout
   (let ((airpods-win (my/panel-drop-into-column-for-test airpods claude-win)))
     (should (= (length (my/column-windows)) 2))
     (should (equal (my-test-target term-win claude-win 0.5 0.1) (cons 'replace claude-win)))
     (should (equal (my-test-target term-win code 0.9 0.4) (cons 'replace (my/panel--oldest (list claude-win airpods-win)))))
     (should (string-match-p "Instead of CLAUDE CODE" (my/panel--drop-label (cons 'replace claude-win)))))))

(defun my/panel-drop-into-column-for-test (buffer below)
  "Put BUFFER in the column under BELOW (as a drag would); return its window."
  (my/column--take (let ((ignore-window-parameters t)) (split-window below nil 'below)) buffer))

(ert-deftest layout/dropping-moves-a-panel-and-it-stays-itself ()
  (my-test-with-layout
   ;; the terminal goes under Claude: the column holds both
   (my/panel-drop term-win (cons 'below claude-win))
   (let ((there (get-buffer-window term)))
     (should (my/column-window-p there))
     (should (eq (my/panel-kind there) 'terminal))
     (should (eq (my/activity-terminal-p) there))
     (should (equal (mapcar #'window-buffer (my/column-windows)) (list claude term)))
     ;; back to the bottom strip
     (my/panel-drop there 'bottom)
     (should (eq (window-parameter (get-buffer-window term) 'window-side) 'bottom))
     (should (eq (my/panel-kind (get-buffer-window term)) 'terminal))
     (should (= (length (my/column-windows)) 1)))
   ;; Claude to the bottom: the column goes; then back to a new column
   (my/panel-drop claude-win 'bottom)
   (should-not (my/column-windows))
   (should (eq (window-parameter (get-buffer-window claude) 'window-side) 'bottom))
   (my/panel-drop (get-buffer-window claude) 'column)
   (should (my/column-window-p (get-buffer-window claude)))
   (should (window-live-p code))
   (should (window-live-p tree))))

(ert-deftest layout/taking-a-place-in-a-full-column ()
  (my-test-with-layout
   (my/panel-drop-into-column-for-test airpods claude-win)
   (my/panel-drop term-win (cons 'replace claude-win))
   (should (eq (window-buffer claude-win) term))
   (should (eq (my/panel-kind claude-win) 'terminal))
   (should-not (get-buffer-window claude))
   (should (= (length (my/column-windows)) 2))))

(ert-deftest layout/usual-size-shares-the-column-half-and-half ()
  (my-test-with-layout
   (let ((airpods-win (my/panel-drop-into-column-for-test airpods claude-win)))
     (ignore-errors (window-resize airpods-win -3))
     (my/panel-reset-size airpods-win)
     (should (<= (abs (- (window-total-height airpods-win) (window-total-height claude-win))) 1)))))

;;; the preview
;; ---------------------------------------------------------------------

(ert-deftest layout/the-preview-covers-the-space-the-panel-would-take ()
  (my-test-with-layout
   (pcase-let ((`(,l ,top ,r ,b) (window-pixel-edges claude-win)))
     (should (equal (my/panel--drop-rect term-win (cons 'above claude-win)) (list l top r (/ (+ top b) 2))))
     (should (equal (my/panel--drop-rect term-win (cons 'below claude-win)) (list l (/ (+ top b) 2) r b)))
     (should (equal (my/panel--drop-rect term-win (cons 'replace claude-win)) (list l top r b))))
   ;; a new column: at the right edge of the main area
   (my/panel-drop claude-win 'bottom)
   (pcase-let ((`(,_ ,_ ,mr ,_) (window-pixel-edges (window-main-window)))
               (`(,cl ,_ ,cr ,_) (my/panel--drop-rect (get-buffer-window claude) 'column)))
     (should (= cr mr))
     (should (< cl cr)))
   ;; the bottom strip, with panels there (the terminal, Claude): beside
   ;; them, the right half of the strip
   (pcase-let ((`(,l ,top ,r ,b) (my/layout--edges-union (my/layout--bottom-windows code)))
               (rect (my/panel--drop-rect code 'bottom)))
     (should (equal rect (list (/ (+ l r) 2) top r b))))
   (should (equal (my/panel--drop-label 'column) "Right"))
   (should-not (my/panel--drop-rect term-win nil))))

(ert-deftest layout/the-preview-label-sits-in-the-middle ()
  (with-temp-buffer
    (my/panel--insert-label 'bottom 200)
    (should (string-match-p "Bottom" (buffer-string)))
    (goto-char (point-min))
    (should (integerp (car (plist-get (cdr (get-text-property (point) 'display)) :height))))
    (forward-line 1)
    (should (eq (car (plist-get (cdr (get-text-property (point) 'display)) :align-to)) '-))))

(ert-deftest layout/a-drag-ends-on-letting-go-and-a-key-cancels-it ()
  (should (my/panel--drag-goes-on-p '(mouse-movement (nil))))
  (should (my/panel--drag-goes-on-p '(switch-frame nil)))
  (should-not (my/panel--drag-goes-on-p '(drag-mouse-1 (nil) (nil))))
  (should-not (my/panel--drag-goes-on-p '(mouse-1 (nil))))
  (should (my/panel--drag-end-p '(drag-mouse-1 (nil) (nil))))
  (should-not (my/panel--drag-goes-on-p ?\e))        ; Escape: cancelled
  (should-not (my/panel--drag-end-p ?\e)))

;;; test-panel-layout.el ends here
