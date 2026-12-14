;;; tests/test-music.el  -*- lexical-binding: t; -*-

;; the music player's output choice (mpv and the state file are stubbed)

(require 'my-music)

(defconst my-test-mpv-devices "List of detected audio devices:
  'auto' (Autoselect device)
  'pipewire' (Default (pipewire))
  'pipewire/alsa_output.hdmi' (HDMI Audio)
  'pipewire/bt_headphones' (Headphones)
  'pulse/alsa_output.hdmi' (HDMI Audio)
  'pulse/bt_headphones' (Headphones)
  'alsa' (Default (alsa))
")

(defmacro my-test-with-mpv (devices &rest body)
  (declare (indent 1))
  `(cl-letf (((symbol-function 'call-process)
              (lambda (&rest _) (insert ,devices) 0))
             ((symbol-function 'my/music--save-state) #'ignore)
             ((symbol-function 'my/music-page-refresh) #'ignore))
     (let ((my/music--outputs-cache nil)
           (my/music-output nil))
       ,@body)))

(ert-deftest music/outputs-listed-once-with-names ()
  (my-test-with-mpv my-test-mpv-devices
    (should (equal (my/music--outputs t)
                   '(("System default") ("HDMI Audio" . "pipewire/alsa_output.hdmi")
                     ("Headphones" . "pipewire/bt_headphones"))))))

(ert-deftest music/chosen-output-goes-to-mpv ()
  (my-test-with-mpv my-test-mpv-devices
    (my/music-set-output "pipewire/bt_headphones")
    (should (equal (my/music--output-arg) '("--audio-device=pipewire/bt_headphones")))
    (should (equal (my/music--output-label) "Headphones"))))

(ert-deftest music/a-missing-output-falls-back-to-the-default ()
  (my-test-with-mpv my-test-mpv-devices
    (setq my/music-output "pipewire/gone_speaker")
    ;; not passed to mpv, so it plays through the default instead of nothing
    (should-not (my/music--output-arg))))

(ert-deftest music/default-means-no-device-argument ()
  (my-test-with-mpv my-test-mpv-devices
    (my/music-set-output nil)
    (should-not (my/music--output-arg))
    (should (equal (my/music--output-label) "System default"))))

;;; title bars: the panels' look, the keys kept
;; ---------------------------------------------------------------------

(require 'activity-bar)

;; emms may not be loaded: keep these lets dynamic
(defvar emms-player-playing-p)
(defvar emms-player-paused-p)

(defun my-test-title-text (bar)
  (apply #'concat (seq-filter #'stringp bar)))

(defun my-test-title-helps (bar)
  "Every button's tooltip in title BAR."
  (let ((text (my-test-title-text bar)) helps)
    (dotimes (i (length text))
      (let ((h (get-text-property i 'help-echo text)))
        (when (and h (not (member h helps))) (push h helps))))
    (nreverse helps)))

(ert-deftest music/the-title-bars-look-like-the-panels-and-keep-the-keys ()
  (clrhash my/music--title-cache)
  (let ((emms-player-playing-p nil) (emms-player-paused-p nil))
    (let ((bar (my/music-page--title)))
      (should (string-match-p "\\`MUSIC" (string-trim (my-test-title-text bar))))
      (should (eq (get-text-property 0 'face (nth 1 bar)) 'my/panel-title))
      (should (string-match-p "RET play  p pause" (my-test-title-text bar)))
      (should (equal (my-test-title-helps bar)
                     '("Previous  ([)" "Play  (p)" "Next  (])" "Lyrics  (L)"
                       "Library  (l)" "Every key  (?)")))))
  ;; playing: the button pauses
  (let ((emms-player-playing-p t) (emms-player-paused-p nil))
    (should (member "Pause  (p)" (my-test-title-helps (my/music-page--title)))))
  ;; the library keeps its count and its keys
  (with-temp-buffer
    (let ((tabulated-list-entries '(a b c))
          (my/music-lib--playlist nil) (my/music-lib--artist nil) (my/music-lib--filter nil)
          (my/music-lib--marks (make-hash-table)))
      (let ((text (my-test-title-text (my/music-lib--header))))
        (should (string-match-p "LIBRARY" text))
        (should (string-match-p "3 tracks.*RET play  a queue" text))))))

(ert-deftest music/what-a-playlist-is-missing-stacks-with-the-other-filters ()
  ;; / frank, then N chill: Frank's songs that Chill doesn't have yet
  (require 'emms)
  (let* ((track (lambda (file artist title)
                  (let ((tr (emms-track 'file file)))
                    (emms-track-set tr 'info-artist artist)
                    (emms-track-set tr 'info-title title)
                    tr)))
         (library (list (funcall track "/m/a.mp3" "Frank" "Ivy")
                        (funcall track "/m/b.mp3" "Frank" "Nikes")
                        (funcall track "/m/c.mp3" "Frank" "Pink")
                        (funcall track "/m/d.mp3" "Sade" "Ivy league")))
         (chill (expand-file-name "chill.m3u" (my/music--playlists-dir))))
    (unwind-protect
        (cl-letf (((symbol-function 'my/music--library-tracks) (lambda () library)))
          (with-temp-file chill (insert "/m/a.mp3\n/m/d.mp3\n"))
          (with-temp-buffer
            (my/music-library-mode)
            (let ((titles (lambda () (mapcar #'my/music--title (my/music-lib--tracks)))))
              (my/music-lib-filter "frank")
              (should (equal (funcall titles) '("Ivy" "Nikes" "Pink")))
              (my/music-lib-not-in chill)
              (should (equal (funcall titles) '("Nikes" "Pink")))
              (should (string-match-p "/frank · not in chill" (my-test-title-text (my/music-lib--header))))
              ;; adding to it: the prompt offers that playlist first, and they go
              (cl-letf (((symbol-function 'completing-read)
                         (lambda (_p coll &rest args) (should (equal (car coll) "chill")) (nth 4 args))))
                (my/music-lib-mark-all)
                (my/music-lib-add-to-playlist))
              (should-not (funcall titles))
              ;; the word filter alone again
              (my/music-lib-not-in nil)
              (should (equal (funcall titles) '("Ivy" "Nikes" "Pink")))
              (my/music-lib-not-in chill)
              (my/music-lib-clear)
              (should (= (length (funcall titles)) 4)))))
      (when (file-exists-p chill) (delete-file chill)))))

(ert-deftest music/searches-add-up-and-nothing-shows-or-goes-in-twice ()
  ;; /suckerball, + frank, N chill: both artists, minus what Chill has
  (require 'emms)
  (let* ((track (lambda (file artist title)
                  (let ((tr (emms-track 'file file)))
                    (emms-track-set tr 'info-artist artist)
                    (emms-track-set tr 'info-title title)
                    tr)))
         (both (funcall track "/m/x.mp3" "Suckerball" "Frank's song"))
         (library (list (funcall track "/m/a.mp3" "Suckerball" "One")
                        (funcall track "/m/b.mp3" "Frank" "Two")
                        (funcall track "/m/c.mp3" "Sade" "Three")
                        both
                        ;; the same file listed twice in the library
                        (funcall track "/m/a.mp3" "Suckerball" "One")))
         (chill (expand-file-name "chill.m3u" (my/music--playlists-dir))))
    (unwind-protect
        (cl-letf (((symbol-function 'my/music--library-tracks) (lambda () library)))
          (with-temp-file chill (insert "/m/b.mp3\n"))
          (with-temp-buffer
            (my/music-library-mode)
            (let ((titles (lambda () (mapcar #'my/music--title (my/music-lib--tracks)))))
              (my/music-lib-filter "suckerball")
              (should (equal (funcall titles) '("One" "Frank's song")))
              ;; + adds; "Frank's song" matches both searches and shows once
              (my/music-lib-filter-add "frank")
              (should (equal (funcall titles) '("One" "Two" "Frank's song")))
              (should (string-search "/suckerball + /frank"
                                     (my-test-title-text (my/music-lib--header))))
              (my/music-lib-not-in chill)
              (should (equal (funcall titles) '("One" "Frank's song")))
              ;; / starts again from one search
              (my/music-lib-filter "sade")
              (should (equal (funcall titles) '("Three")))
              (my/music-lib-clear)
              (should-not (my/music-lib--searches))))
          ;; adding: what's there already, or twice in what's added, goes in once
          (my/music--add-to-playlist chill (list (car library) (cadr library) (car library)))
          (should (equal (mapcar #'emms-track-name (my/music--playlist-tracks chill))
                         '("/m/b.mp3" "/m/a.mp3"))))
      (when (file-exists-p chill) (delete-file chill)))))

(ert-deftest music/searching-suggests-loosely-and-escape-puts-the-list-back ()
  (require 'emms)
  (let* ((track (lambda (file artist title album)
                  (let ((tr (emms-track 'file file)))
                    (emms-track-set tr 'info-artist artist)
                    (emms-track-set tr 'info-title title)
                    (emms-track-set tr 'info-album album)
                    tr)))
         (library (list (funcall track "/m/a.mp3" "Frank Ocean" "Ivy" "Blonde")
                        (funcall track "/m/b.mp3" "Frank Ocean" "Nikes" "Blonde")
                        (funcall track "/m/c.mp3" "Sade" "Cherish the Day" "Love Deluxe"))))
    (cl-letf (((symbol-function 'my/music--library-tracks) (lambda () library)))
      (with-temp-buffer
        (my/music-library-mode)
        ;; artists (with how many songs), then albums, then songs
        (let ((items (my/music-lib--suggestions)))
          (should (equal (car items) '("Frank Ocean" "Artists" "2 songs")))
          (should (equal (assoc "Blonde" items) '("Blonde" "Albums" "Frank Ocean")))
          (should (equal (assoc "Ivy" items) '("Ivy" "Songs" "Frank Ocean")))
          (should (= (length items) 7)))
        ;; spelled loosely, it still finds Frank; Escape leaves / as it was
        (my/music-lib-filter "sade")
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (_prompt table &rest _)
                     (should (member "Frank Ocean" (completion-all-completions "frnk" table nil 4)))
                     (should (equal (funcall (alist-get 'group-function
                                                        (cdr (funcall table "" nil 'metadata)))
                                             "Blonde" nil)
                                    "Albums"))
                     ;; as if the preview had narrowed the list
                     (setq my/music-lib--filter "frank")
                     (signal 'quit nil))))
          (should (eq (condition-case nil
                          (progn (call-interactively #'my/music-lib-filter-add) 'picked)
                        (quit 'escaped))
                      'escaped)))
        (should (equal (my/music-lib--searches) '("sade")))
        (should (equal (mapcar #'my/music--title (my/music-lib--tracks)) '("Cherish the Day")))
        ;; picked: + keeps / and adds it
        (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "Frank Ocean")))
          (call-interactively #'my/music-lib-filter-add))
        (should (equal (my/music-lib--searches) '("sade" "Frank Ocean")))))))

;;; sessions: what was playing comes back
;; ---------------------------------------------------------------------
;; real mpv with no sound (--ao=null) on a generated tone in the sandbox

(defun my-test-music-wait (seconds &optional until)
  (let ((end (+ (float-time) seconds)))
    (while (and (< (float-time) end) (not (and until (funcall until))))
      (accept-process-output nil 0.05))))

(defmacro my-test-with-tones (var &rest body)
  "BODY with VAR a list of three 2-minute tones, mpv silent."
  (declare (indent 1))
  `(let* ((dir (file-name-as-directory (expand-file-name "tones" my-test-sandbox)))
          (,var (mapcar (lambda (n) (expand-file-name (concat n ".mp3") dir)) '("one" "two" "three")))
          (my/music-directory dir))
     (make-directory dir t)
     (dolist (file ,var)
       (unless (file-exists-p file)
         (call-process "ffmpeg" nil nil nil "-loglevel" "error" "-y" "-f" "lavfi"
                       "-i" "sine=frequency=440:duration=120" "-metadata"
                       (concat "title=" (file-name-base file)) file)))
     (require 'emms)
     (cl-letf (((symbol-function 'my/music--output-arg) (lambda () '("--ao=null")))
               ((symbol-function 'my/music-ensure-mounted) #'ignore))
       (unwind-protect (progn ,@body)
         (emms-stop)
         (my-test-music-wait 0.3)))))

(ert-deftest music/a-paused-session-comes-back-paused-where-it-was ()
  (skip-unless (and (executable-find "mpv") (executable-find "ffmpeg")))
  (my-test-with-tones tones
    (my/music--session-restore (list :queue tones :current (nth 1 tones) :title "two"
                                     :playing nil :position 40 :volume 50))
    (my-test-music-wait 5 (lambda () emms-player-paused-p))
    (should emms-player-playing-p)        ; loaded in mpv, so it says paused
    (should emms-player-paused-p)
    (should (equal (emms-track-name (emms-playlist-current-selected-track)) (nth 1 tones)))
    (should (string-match-p "two" (my/music-now-playing)))
    (my-test-music-wait 1.5)
    (should (< (abs (- emms-playing-time 40)) 1))   ; the clock stands still
    ;; saving again keeps it paused there
    (let ((saved (my/music--session-save)))
      (should-not (plist-get saved :playing))
      (should (< (abs (- (plist-get saved :position) 40)) 1)))
    ;; and play carries on from there
    (my/music-toggle)
    (my-test-music-wait 3 (lambda () (not emms-player-paused-p)))
    (should-not emms-player-paused-p)
    (should (>= emms-playing-time 40))))

(ert-deftest music/a-playing-session-plays-on-from-where-it-was ()
  (skip-unless (and (executable-find "mpv") (executable-find "ffmpeg")))
  (my-test-with-tones tones
    (let ((my/session-resume-music t))
      (my/music--session-restore (list :queue tones :current (nth 2 tones)
                                       :playing t :position 30 :volume 50))
      (my-test-music-wait 5 (lambda () (and emms-player-playing-p (> emms-playing-time 0))))
      (should emms-player-playing-p)
      (should-not emms-player-paused-p)
      (should (>= emms-playing-time 30))
      (should (equal (emms-track-name (emms-playlist-current-selected-track)) (nth 2 tones))))))

(ert-deftest music/lyrics-keep-time-after-a-song-starts-elsewhere ()
  ;; in another tab, the next song starts; back at the lyrics, they follow it
  (skip-unless (and (executable-find "mpv") (executable-find "ffmpeg")))
  (my-test-with-tones tones
    (let ((lit (lambda ()
                 (with-current-buffer my/music-lyrics-buffer
                   (let ((ov my/music-lyrics--overlay))
                     (and ov (overlay-buffer ov) (< (overlay-start ov) (overlay-end ov))
                          (buffer-substring-no-properties (overlay-start ov) (1- (overlay-end ov)))))))))
      (dolist (file tones)
        (puthash file (list :source "test"
                            :synced (list (cons 0 (concat (file-name-base file) " start"))
                                          (cons 2 (concat (file-name-base file) " later"))))
                 my/music--lyrics))
      (with-current-emms-playlist
        (emms-playlist-clear)
        (dolist (file tones) (emms-playlist-insert-track (emms-track 'file file)))
        (emms-playlist-select-first))
      (unwind-protect
          (progn
            (tab-bar-mode 1)
            (my-test-plain-windows)
            (switch-to-buffer (my/music-page--buffer))
            (my/music-lyrics--dock)
            (emms-start)
            (should (my-test-task-wait 5 (lambda () (equal (funcall lit) "one later"))))
            ;; away: the panel's tab isn't shown, its timer stops
            (tab-bar-new-tab)
            (switch-to-buffer "*scratch*")
            (my-test-task-wait 1 (lambda () (null my/music-lyrics--timer)))
            (my/music--play-at (car (nth 1 (my/music--queue-items))))
            ;; back: the new song's lines light up in time
            (tab-bar-select-tab 1)
            (should my/music-lyrics--timer)
            (should (my-test-task-wait 5 (lambda () (equal (funcall lit) "two later")))))
        (my/music-lyrics--hide)
        (my-test-plain-windows)
        (clrhash my/music--lyrics)))))

(ert-deftest music/the-line-youre-on-has-no-colour-band ()
  (with-temp-buffer
    (my/music-match-mode)
    (should hl-line-mode)
    ;; hl-line points at Music's own face, which is the background
    (should (assq 'hl-line face-remapping-alist))
    (should (equal (face-background 'my/music-current nil t) (face-background 'default nil t))))
  ;; turned on: the theme's colour
  (let ((my/music-line-highlight t))
    (my/music-apply-theme)
    (should (eq (face-attribute 'my/music-current :background) 'unspecified)))
  (my/music-apply-theme))

(ert-deftest music/tag-python-is-isolated-on-linux-not-on-a-mac ()
  (let ((system-type 'gnu/linux))
    (should (equal (car (my/music--python-args)) "-I")))
  (let ((system-type 'darwin))
    (should-not (member "-I" (my/music--python-args)))
    (should (equal (car (my/music--python-args)) "-c"))))

(ert-deftest music/lyrics-that-fit-stay-put-and-long-ones-follow ()
  (let ((fill (lambda (n)
                (with-current-buffer (get-buffer-create my/music-lyrics-buffer)
                  (let ((inhibit-read-only t))
                    (erase-buffer)
                    (setq my/music-lyrics--line nil my/music-lyrics--snap nil)
                    (dotimes (i n)
                      (insert (propertize (format "line %d\n" i) 'my/lyric i 'my/lyric-time i)))
                    (goto-char (point-min)))))))
    (save-window-excursion
      (unwind-protect
          (progn
            (delete-other-windows)
            (switch-to-buffer "*scratch*")
            (let ((w (split-window-right)))
              (set-window-buffer w (get-buffer-create my/music-lyrics-buffer))
              ;; nearly a window's worth: the light goes down to the last
              ;; line, the page doesn't move (it used to recentre)
              (let ((n (- (window-body-height w) 2)))
                (funcall fill n)
                (set-window-start w (point-min))
                (dotimes (s n)
                  (my/music-lyrics--highlight s)
                  (should (= (window-start w) 1)))
                (with-current-buffer my/music-lyrics-buffer
                  (should (= (overlay-start my/music-lyrics--overlay)
                             (text-property-any (point-min) (point-max) 'my/lyric (1- n))))))
              ;; more than fits: it follows the line down
              (funcall fill (* 4 (window-body-height w)))
              (set-window-start w (point-min))
              (my/music-lyrics--highlight (* 3 (window-body-height w)))
              (should (> (window-start w) 1))))
        (kill-buffer my/music-lyrics-buffer)))))

(ert-deftest music/discord-shows-title-and-artist-with-placeholders ()
  (require 'emms)
  (cl-letf (((symbol-function 'my/music--presence-cover-url)
             (lambda (_) "https://i.ibb.co/a/zz.jpg")))
    (let ((track (emms-track 'file "/m/a.mp3"))
          (emms-player-paused-p nil)
          (emms-playing-time 30)
          (get (lambda (key alist) (alist-get key alist nil nil #'equal))))
      (emms-track-set track 'info-title "rehab")
      (emms-track-set track 'info-artist "suckrball")
      (emms-track-set track 'info-playing-time 200)
      (let* ((activity (my/music--presence-activity track))
             (times (funcall get "timestamps" activity))
             (assets (funcall get "assets" activity)))
        ;; "Listening to rehab" (under the code status): the title on
        ;; top, the artist, nothing under
        (should (eql (funcall get "type" activity) 2))
        (should (eql (funcall get "status_display_type" activity) 2))
        (should (equal (funcall get "details" activity) "rehab"))
        (should (equal (funcall get "state" activity) "suckrball"))
        (should-not (assoc "large_text" assets))
        (should (equal (funcall get "large_image" assets) "https://i.ibb.co/a/zz.jpg"))
        ;; started 30 seconds ago, ends at 200: the time bar
        (should (<= (abs (- (funcall get "start" times) (- (truncate (float-time)) 30))) 1))
        (should (eql (- (funcall get "end" times) (funcall get "start" times)) 200)))
      ;; no tags: placeholders; paused: says so, no clock
      (let* ((bare (emms-track 'file "/m/b.mp3"))
             (emms-player-paused-p t)
             (activity (my/music--presence-activity bare)))
        (should (equal (funcall get "details" activity) my/music-presence-unknown-title))
        (should (equal (funcall get "state" activity)
                       (concat "Paused · " my/music-presence-unknown-artist)))
        (should-not (assoc "timestamps" activity))))))

(ert-deftest music/discord-covers-read-each-hosts-reply ()
  (should (equal (my/music--presence-parse
                  'imgur "{\"data\":{\"link\":\"https://i.imgur.com/x.jpg\",\"deletehash\":\"d1\"},\"success\":true}")
                 '(:url "https://i.imgur.com/x.jpg" :delete "d1")))
  (should-not (my/music--presence-parse 'imgur "{\"data\":{\"error\":\"nope\"},\"success\":false}"))
  (should-not (my/music--presence-parse 'imgur "<html>"))
  (should (equal (my/music--presence-parse
                  'imgbb "{\"data\":{\"id\":\"a\",\"url\":\"https://i.ibb.co/a/c.jpg\",\"delete_url\":\"https://ibb.co/a/d\"},\"success\":true}")
                 '(:url "https://i.ibb.co/a/c.jpg" :delete "https://ibb.co/a/d")))
  (should-not (my/music--presence-parse 'imgbb "{\"status_code\":400,\"error\":{\"message\":\"Invalid API v1 key.\"}}"))
  ;; no key: the host is skipped, never asked without one
  (cl-letf (((symbol-function 'my/music--secret) (lambda (&rest _) nil)))
    (should-not (my/music--presence-upload-command 'imgbb "/c.jpg"))
    (should-not (my/music--presence-upload-command 'imgur "/c.jpg")))
  ;; with one, it goes in on stdin, not the command line
  (cl-letf (((symbol-function 'my/music--secret) (lambda (&rest _) "SECRETID")))
    (dolist (host '(imgbb imgur))
      (let ((command (my/music--presence-upload-command host "/c.jpg")))
        (should-not (seq-some (lambda (arg) (string-search "SECRETID" arg)) (car command)))
        (should (string-search "SECRETID" (cdr command)))))))

(ert-deftest music/covers-are-uploaded-as-plain-jpegs ()
  (skip-unless (executable-find "ffmpeg"))
  (my-test-with-dir dir
    (let ((odd (expand-file-name "odd.jpg" dir))
          (head (lambda (file)
                  (with-temp-buffer
                    (set-buffer-multibyte nil)
                    (insert-file-contents-literally file nil 0 12)
                    (buffer-string)))))
      ;; like some covers were: 4:4:4, no JFIF header
      (call-process "ffmpeg" nil nil nil "-v" "quiet" "-y" "-f" "lavfi" "-i" "color=red:s=64x64"
                    "-frames:v" "1" "-vf" "format=yuvj444p,setsar=0" odd)
      (should-not (string-search "JFIF" (funcall head odd)))
      (let ((plain (my/music--presence-plain-jpeg odd)))
        (should-not (equal plain odd))
        (should (string-search "JFIF" (funcall head plain)))
        (with-temp-buffer
          (call-process "ffprobe" nil t nil "-v" "error" "-show_entries" "stream=pix_fmt"
                        "-of" "csv=p=0" plain)
          (should (equal (string-trim (buffer-string)) "yuvj420p")))
        ;; made once
        (should (equal (my/music--presence-plain-jpeg odd) plain))))))

(ert-deftest music/a-cover-goes-to-the-backup-when-the-first-host-fails-and-is-remembered ()
  (require 'emms)
  (let* ((drive (make-temp-file "pretend-pub-drive-" t))
         ;; never the real drive or state
         (my/music-directory (file-name-as-directory drive))
         (my/music-state-directory (file-name-as-directory (make-temp-file "pc-state-" t)))
         (my/music--presence-urls nil)
         (my/music--presence-uploading (make-hash-table :test #'equal))
         (my/music-presence-host 'imgbb)
         (cover (expand-file-name "cover-test.jpg" my/music-state-directory))
         (uploaded nil)
         (my/music-cover-uploaded-hook (list (lambda () (setq uploaded t))))
         (url "https://i.imgur.com/zz.jpg")
         (sent nil))
    (with-temp-file cover (insert "jpeg"))
    ;; put on catbox before (Discord won't fetch from there): uploaded again
    (with-temp-file (expand-file-name ".limacs-covers.eld" drive)
      (prin1 '(("suckrball — pain" :url "https://files.catbox.moe/old.jpg" :host catbox))
             (current-buffer)))
    (cl-letf (((symbol-function 'my/music--cover) (lambda (_) cover))
              ((symbol-function 'my/music--presence-upload-command)
               (lambda (host _file)
                 (push host sent)
                 (pcase host
                   ('imgbb (cons '("sh" "-c" "echo '{\"success\":false}'") nil))
                   ('imgur (cons '("sh" "-c" "echo '{\"data\":{\"link\":\"https://i.imgur.com/zz.jpg\"}}'")
                                 nil))))))
      (let ((track (emms-track 'file (expand-file-name "suckrball/rehab.mp3" drive)))
            (other (emms-track 'file (expand-file-name "suckrball/other.mp3" drive))))
        (dolist (tr (list track other))
          (emms-track-set tr 'info-artist "suckrball")
          (emms-track-set tr 'info-album "pain"))
        ;; nothing yet (the catbox one doesn't count): no picture while it uploads
        (should-not (my/music--presence-cover-url track))
        (let ((deadline (+ (float-time) 5)))
          (while (and (not (eq (plist-get (gethash "suckrball — pain" (my/music--presence-urls)) :host)
                               'imgur))
                      (< (float-time) deadline))
            (accept-process-output nil 0.05)))
        (should (equal (reverse sent) '(imgbb imgur)))
        (should (equal (my/music--presence-cover-url track) url))
        ;; the old catbox address is kept with it
        (should (equal (plist-get (plist-get (gethash "suckrball — pain" (my/music--presence-urls)) :was)
                                  :url)
                       "https://files.catbox.moe/old.jpg"))
        ;; the status is told, to show it
        (should uploaded)
        ;; the album's other songs use it too
        (setq sent nil)
        (should (equal (my/music--presence-cover-url other) url))
        (should-not sent)
        ;; the list is on the drive and here
        (should (file-exists-p (expand-file-name ".limacs-covers.eld" drive)))
        (should (file-exists-p (expand-file-name "presence-covers.eld" my/music-state-directory)))
        ;; another computer with the same drive: nothing of its own, no upload
        (let ((my/music-state-directory (file-name-as-directory (make-temp-file "mac-state-" t)))
              (my/music--presence-urls nil))
          (should (equal (my/music--presence-cover-url track) url))
          (should-not sent))))
    (delete-directory drive t)
    (delete-directory my/music-state-directory t)
    ;; a YouTube song uses its thumbnail as it is
    (should (string-prefix-p "https://i.ytimg.com/vi/dQw4w9WgXcQ/"
                             (my/music--presence-cover-url
                              (emms-track 'url "https://www.youtube.com/watch?v=dQw4w9WgXcQ"))))))

(ert-deftest music/playlists-live-on-the-drive-and-work-wherever-it-mounts ()
  (require 'emms)
  (let* ((drive (make-temp-file "pretend-pub-drive-" t))
         ;; never the real drive or state
         (my/music-directory (file-name-as-directory drive))
         (my/music-state-directory (file-name-as-directory (make-temp-file "pc-state-" t)))
         (song (expand-file-name "karma.mp3" drive))
         (deep (expand-file-name "sade/ivy.mp3" drive))
         (link "https://www.youtube.com/watch?v=dQw4w9WgXcQ")
         (local (expand-file-name "playlists/104lim.m3u" my/music-state-directory)))
    (unwind-protect
        (progn
          ;; one saved the old way: on this computer, full paths
          (make-directory (file-name-directory local) t)
          (with-temp-file local (insert song "\n" deep "\n/elsewhere/x.mp3\n" link "\n"))
          ;; the drive is in: it moves there, written relative to itself
          (let ((dir (cl-letf (((symbol-function 'message) #'ignore))
                       (my/music--playlists-dir))))
            (should (equal dir (expand-file-name "Playlists/" drive)))
            (should-not (file-exists-p local))
            (should (equal (mapcar #'file-name-nondirectory (my/music--playlists)) '("104lim.m3u")))
            (should (equal (with-temp-buffer
                             (insert-file-contents (expand-file-name "104lim.m3u" dir))
                             (buffer-string))
                           (concat "../karma.mp3\n../sade/ivy.mp3\n/elsewhere/x.mp3\n" link "\n"))))
          ;; another computer mounts the drive somewhere else: same songs
          (let* ((moved (make-temp-file "mounted-elsewhere-" t))
                 (my/music-directory (file-name-as-directory moved)))
            (copy-directory (expand-file-name "Playlists" drive)
                            (expand-file-name "Playlists" moved))
            (should (equal (mapcar #'emms-track-name
                                   (my/music--playlist-tracks
                                    (expand-file-name "Playlists/104lim.m3u" moved)))
                           (list (expand-file-name "karma.mp3" moved)
                                 (expand-file-name "sade/ivy.mp3" moved)
                                 "/elsewhere/x.mp3" link)))
            (delete-directory moved t))
          ;; no drive: this computer's own folder
          (let ((my/music-directory (file-name-as-directory (expand-file-name "gone" drive))))
            (should (equal (my/music--playlists-dir)
                           (expand-file-name "playlists/" my/music-state-directory)))))
      (delete-directory drive t)
      (delete-directory my/music-state-directory t))))

;;; test-music.el ends here
