;;; runtime/my-drives.el  -*- lexical-binding: t; -*-

;; external drives: plug in, mount, unlock  (GNU/Linux and macOS)

;; Some things live on the USB drive: the music on its plain "pub"
;; partition, code projects on its VeraCrypt partition.  Anything that
;; needs a path on one of them asks for it with `my/drive-ensure':
;;
;;   mounted already            carry on
;;   plugged in, plain          mount it (udisksctl on Linux, diskutil on
;;                              macOS; no prompt)
;;   plugged in, VeraCrypt      open VeraCrypt's own password window and
;;                              wait for the volume to appear (the
;;                              password never goes through Emacs)
;;   not plugged in             "Plug in ..." and wait; it carries on by
;;                              itself once the drive shows up
;;
;; Any key while waiting skips the drive.
;;
;; Per-OS values: :mount and :device can be a plain string (same
;; everywhere) or an alist keyed by `system-type', e.g.
;;   ((gnu/linux . "/run/media/me/pub/") (darwin . "/Volumes/pub/"))
;;
;; On macOS :device is anything `diskutil info' accepts: best is the
;; volume UUID or the "Disk / Partition UUID" (stable across plugs).
;; Find them with:  diskutil info /Volumes/pub | grep UUID
;;            or:   diskutil list   then   diskutil info diskNsM

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(defvar my/drives
  '(( :name "pub" :title "the USB drive (pub)"
      :mount ((gnu/linux . "/run/media/lim3r/pub/")
              (darwin    . "/Volumes/pub/"))
      :device ((gnu/linux . "/dev/disk/by-label/pub")
               ;; TODO: put pub's Volume UUID here (see header)
               (darwin    . "1BFC5F63-8506-440D-8D7A-105299BB2440"))
      :how plain)
    ( :name "vault" :title "the encrypted USB partition"
      :mount ((gnu/linux . "/media/veracrypt1/")
              (darwin    . "/Volumes/veracrypt1/"))
      :device ((gnu/linux . "/dev/disk/by-partuuid/f2e14322-72ac-419d-b059-6c84ebda2b37")
               ;; same GPT partition UUID; diskutil shows it upper-case
               (darwin    . "F2E14322-72AC-419D-B059-6C84EBDA2B37"))
      :how veracrypt))
  "Drives that come and go.
:mount is where its files appear, :device identifies the partition
\(a /dev/disk/by-* link on Linux, a UUID for diskutil on macOS), :how
is `plain' or `veracrypt'.  :mount and :device may be per-OS alists.")

(defvar my/drive-wait-seconds 300
  "Give up waiting for a drive after this long.")

(defconst my/drive--mac-p (eq system-type 'darwin))

;;; looking things up
;; ---------------------------------------------------------------------

(defun my/drive-get (drive key)
  "DRIVE's KEY, picking this OS's value when it is a per-OS alist."
  (let ((v (plist-get drive key)))
    (if (consp v) (alist-get system-type v) v)))

(defun my/drive-for-path (path)
  "The drive PATH lives on, or nil.
Symlinks are followed (~/bine -> /media/veracrypt1/bine), which works
while the drive is away too."
  (when path
    (let ((path (file-name-as-directory (file-truename (expand-file-name path)))))
      (seq-find (lambda (drive)
                  (when-let ((mount (my/drive-get drive :mount)))
                    ;; resolved too: on a mac /var and /tmp are links into /private
                    (or (string-prefix-p mount path)
                        (string-prefix-p (file-name-as-directory (file-truename mount)) path))))
                my/drives))))

(defun my/drive--mount-table ()
  "Current mounts as text: one line per mount, mount point after the device."
  (with-temp-buffer
    (if my/drive--mac-p
        ;; "/dev/disk4s1 on /Volumes/pub (msdos, local, ...)"
        (ignore-errors (call-process "/sbin/mount" nil t nil))
      ;; "/dev/sdb1 /run/media/me/pub vfat ..."
      (ignore-errors (insert-file-contents "/proc/self/mounts")))
    (buffer-string)))

(defun my/drive-mounted-p (drive)
  "Non-nil when DRIVE's files are there (it is a mount point right now)."
  (when-let ((mount (my/drive-get drive :mount)))
    (let ((mount (regexp-quote (directory-file-name mount))))
      (string-match-p (if my/drive--mac-p
                          (concat "^[^\n]* on " mount " (")
                        (concat "^[^ \n]+ " mount " "))
                      (my/drive--mount-table)))))

(defun my/drive--diskutil-info (device)
  "`diskutil info DEVICE' output, or nil when no such disk is attached."
  (with-temp-buffer
    (when (eq 0 (ignore-errors
                  (call-process "/usr/sbin/diskutil" nil t nil "info" device)))
      (buffer-string))))

(defun my/drive-plugged-p (drive)
  (when-let ((device (my/drive-get drive :device)))
    (if my/drive--mac-p
        (and (my/drive--diskutil-info device) t)
      (file-exists-p device))))

(defun my/drive--device-node (drive)
  "The /dev node for DRIVE right now (macOS resolves the UUID)."
  (let ((device (my/drive-get drive :device)))
    (if (not my/drive--mac-p)
        device
      (when-let ((info (my/drive--diskutil-info device)))
        (and (string-match "Device Node: +\\(/dev/[^ \n]+\\)" info)
             (match-string 1 info))))))

(defun my/drive-path-available-p (path)
  "Non-nil if PATH isn't on a drive, or its drive is mounted."
  (let ((drive (my/drive-for-path path)))
    (or (not drive) (my/drive-mounted-p drive))))

;;; bringing a drive up
;; ---------------------------------------------------------------------

(defun my/drive--wait (message done-p)
  "Show MESSAGE until DONE-P is true.  Nil if a key was pressed or time ran out."
  (let ((end (+ (float-time) my/drive-wait-seconds))
        (result nil))
    (while (and (not result) (< (float-time) end))
      (cond ((funcall done-p) (setq result t))
            (t (message "%s  (any key skips)" message)
               (unless (sit-for 0.5)
                 ;; a key: eat it and skip
                 (read-event)
                 (setq end 0)))))
    (message nil)
    result))

(defun my/drive--mount-plain (drive)
  "Mount a plain (unencrypted) DRIVE.  Non-nil when it ends up mounted."
  (let ((device (my/drive-get drive :device)))
    (if my/drive--mac-p
        ;; mounts at /Volumes/<volume name>; no password for removable disks
        (call-process "/usr/sbin/diskutil" nil nil nil "mount" device)
      (call-process "udisksctl" nil nil nil "mount" "--no-user-interaction"
                    "-b" device)
      (unless (my/drive-mounted-p drive)
        ;; may need a polkit password: let it ask this time
        (call-process "udisksctl" nil nil nil "mount" "-b" device)))
    (my/drive-mounted-p drive)))

(defun my/drive--veracrypt-program ()
  "The VeraCrypt executable, or nil."
  (or (executable-find "veracrypt")
      (and my/drive--mac-p
           (let ((app "/Applications/VeraCrypt.app/Contents/MacOS/VeraCrypt"))
             (and (file-executable-p app) app)))))

(defun my/drive--unlock-veracrypt (drive why)
  "Ask VeraCrypt to unlock DRIVE (it shows its own password window)."
  (let ((program (or (my/drive--veracrypt-program)
                     (user-error "VeraCrypt isn't installed")))
        (node (or (my/drive--device-node drive)
                  (user-error "Can't find the device for %s"
                              (plist-get drive :title)))))
    (let* ((gave-up nil)
           (proc (make-process
                  :name "veracrypt-mount" :noquery t
                  :buffer (generate-new-buffer " *veracrypt*")
                  :command (list program node
                                 (directory-file-name (my/drive-get drive :mount)))
                  :sentinel (lambda (proc _event)
                              (when (memq (process-status proc) '(exit signal))
                                (unless (zerop (process-exit-status proc))
                                  (setq gave-up t))
                                (kill-buffer (process-buffer proc)))))))
      (prog1 (my/drive--wait (format "Unlock %s in VeraCrypt%s…" (plist-get drive :title) why)
                             (lambda () (or (my/drive-mounted-p drive) gave-up)))
        (when (process-live-p proc) (ignore-errors (delete-process proc)))))))

(defun my/drive-ensure (drive &optional purpose)
  "Make DRIVE's files available, asking for it if needed.
PURPOSE says what it's for (\"Music\", a project name...).  Returns
non-nil when the drive is mounted, nil if you skipped it."
  (let ((why (if purpose (format " (for %s)" purpose) "")))
    (cond
     ((my/drive-mounted-p drive) t)
     ((and (not (my/drive-plugged-p drive))
           (not (my/drive--wait (format "Plug in %s%s…" (plist-get drive :title) why)
                                (lambda () (my/drive-plugged-p drive)))))
      nil)
     ;; plugged in now: the OS may have automounted it already
     ((my/drive-mounted-p drive) t)
     ((eq (plist-get drive :how) 'veracrypt)
      (and (my/drive--unlock-veracrypt drive why)
           (my/drive-mounted-p drive)))
     (t
      (message "Mounting %s…" (plist-get drive :title))
      (or (my/drive--mount-plain drive)
          ;; may race with the desktop's / Finder's automounter: wait a little
          (my/drive--wait (format "Mounting %s…" (plist-get drive :title))
                          (lambda () (my/drive-mounted-p drive))))))))

(defun my/drive-ensure-path (path &optional purpose)
  "Make PATH available if it lives on a drive.  Nil if its drive was skipped."
  (let ((drive (my/drive-for-path path)))
    (or (not drive) (my/drive-ensure drive purpose))))

(defun my/drive-ensure-paths (paths)
  "Bring up the drives PATHS need, once each.
PATHS is a list of (PATH . PURPOSE).  Returns the drives that were
skipped."
  (let (needed skipped)
    (pcase-dolist (`(,path . ,purpose) paths)
      (when-let ((drive (my/drive-for-path path)))
        (unless (my/drive-mounted-p drive)
          (let ((entry (assq drive needed)))
            (if entry
                (unless (member purpose (cdr entry))
                  (setcdr entry (append (cdr entry) (list purpose))))
              (push (list drive purpose) needed))))))
    (pcase-dolist (`(,drive . ,purposes) (nreverse needed))
      (unless (my/drive-ensure drive (string-join (delq nil purposes) ", "))
        (push drive skipped)))
    skipped))

;;; choosing drives (Settings)
;; ---------------------------------------------------------------------

(defvar my/drive--partitions-cache nil "(TIME . PARTITIONS), briefly.")

(defun my/drive--lsblk-line (line)
  "lsblk's KEY=\"VALUE\" LINE as a plist with keyword keys."
  (let (plist (start 0))
    (while (string-match "\\([A-Z-]+\\)=\"\\([^\"]*\\)\"" line start)
      (setq plist (plist-put plist (intern (concat ":" (downcase (match-string 1 line))))
                             (match-string 2 line))
            start (match-end 0)))
    plist))

(defun my/drive-partitions ()
  "Partitions on this machine, as plists: :path :size :label :fstype
:partuuid :disk (the drive's model) :usb :mountpoint :stable (a
/dev/disk/by-* path that survives replugging)."
  (if (and my/drive--partitions-cache (< (- (float-time) (car my/drive--partitions-cache)) 3))
      (cdr my/drive--partitions-cache)
    (let* ((rows (with-temp-buffer
                   (when (and (executable-find "lsblk")
                              (zerop (call-process "lsblk" nil t nil "-P" "-e" "7"
                                                   "-o" "PATH,SIZE,LABEL,FSTYPE,PARTUUID,TYPE,TRAN,MODEL,MOUNTPOINT,PKNAME")))
                     (mapcar #'my/drive--lsblk-line (split-string (buffer-string) "\n" t)))))
           (disks (seq-filter (lambda (r) (equal (plist-get r :type) "disk")) rows))
           (parts
            (mapcar
             (lambda (r)
               (let ((disk (seq-find (lambda (d) (equal (file-name-nondirectory (plist-get d :path))
                                                        (plist-get r :pkname)))
                                     disks)))
                 (list :path (plist-get r :path)
                       :size (plist-get r :size)
                       :label (plist-get r :label)
                       :fstype (plist-get r :fstype)
                       :partuuid (plist-get r :partuuid)
                       :disk (and disk (string-trim (plist-get disk :model)))
                       :usb (and disk (equal (plist-get disk :tran) "usb"))
                       :mountpoint (plist-get r :mountpoint)
                       :stable (cond ((not (string-empty-p (plist-get r :partuuid)))
                                      (concat "/dev/disk/by-partuuid/" (plist-get r :partuuid)))
                                     ((not (string-empty-p (plist-get r :label)))
                                      (concat "/dev/disk/by-label/" (plist-get r :label)))
                                     (t (plist-get r :path))))))
             (seq-filter (lambda (r) (equal (plist-get r :type) "part")) rows))))
      ;; USB drives first: that's what comes and goes
      (setq parts (append (seq-filter (lambda (p) (plist-get p :usb)) parts)
                          (seq-remove (lambda (p) (plist-get p :usb)) parts)))
      (setq my/drive--partitions-cache (cons (float-time) parts))
      parts)))

(defun my/drive-partition-label (part)
  "PART in words: sda2 · 931G · CT2000X9SSD9 (USB) · no filesystem (VeraCrypt?)."
  (let ((fs (plist-get part :fstype)))
    (string-join
     (delq nil
           (list (file-name-nondirectory (plist-get part :path))
                 (plist-get part :size)
                 (unless (string-empty-p (plist-get part :label)) (format "“%s”" (plist-get part :label)))
                 (when (plist-get part :disk)
                   (concat (plist-get part :disk) (if (plist-get part :usb) " (USB)" "")))
                 (cond ((string-empty-p fs) "no filesystem (VeraCrypt?)")
                       ((equal fs "crypto_LUKS") "LUKS")
                       (t fs))
                 (unless (string-empty-p (plist-get part :mountpoint))
                   (concat "at " (plist-get part :mountpoint)))))
     " · ")))

(defun my/drive-device-choices (current &optional veracrypt)
  "(LABEL . STABLE-PATH) for every partition, with CURRENT kept even when
it isn't plugged in.  VERACRYPT puts partitions with no filesystem first."
  (let* ((parts (my/drive-partitions))
         (parts (if veracrypt
                    (append (seq-filter (lambda (p) (string-empty-p (plist-get p :fstype))) parts)
                            (seq-remove (lambda (p) (string-empty-p (plist-get p :fstype))) parts))
                  parts))
         ;; the one in use keeps the path it's saved as (by-label, by-uuid…)
         (real (and current (file-exists-p current) (file-truename current)))
         (choices (mapcar (lambda (p) (cons (my/drive-partition-label p)
                                            (if (equal real (plist-get p :path)) current (plist-get p :stable))))
                          parts)))
    (if (or (null current) (rassoc current choices))
        choices
      (cons (cons (format "%s (not plugged in)" (file-name-nondirectory current)) current) choices))))

(defun my/drive-named (name)
  (seq-find (lambda (d) (equal (plist-get d :name) name)) my/drives))

(defun my/drive-set (name key value)
  "Set KEY of drive NAME to VALUE."
  (setq my/drives
        (mapcar (lambda (d) (if (equal (plist-get d :name) name)
                                (plist-put (copy-sequence d) key value)
                              d))
                my/drives)))

(defun my/drive-status (drive)
  "DRIVE's state in words."
  (cond ((my/drive-mounted-p drive) (format "open at %s" (abbreviate-file-name (my/drive-get drive :mount))))
        ((my/drive-plugged-p drive) (if (eq (plist-get drive :how) 'veracrypt)
                                        "plugged in, locked" "plugged in, not mounted"))
        (t "not plugged in")))

(provide 'my-drives)

;;; my-drives.el ends here
