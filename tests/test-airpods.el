;;; tests/test-airpods.el  -*- lexical-binding: t; -*-

;; AirPods: the helper's packets, and Emacs's side with a pretend helper

(require 'my-airpods)

(defun my-test-airpods-py (code)
  "Run CODE with the helper loaded as module `aap'; its printed output."
  (with-temp-buffer
    (call-process "python3" nil t nil "-I" "-c"
                  (concat "import sys; sys.dont_write_bytecode = True\n"   ; no __pycache__ in lisp/
                          "import importlib.util as u\n"
                          "s = u.spec_from_file_location('aap', " (format "%S" my/airpods-helper) ")\n"
                          "aap = u.module_from_spec(s); s.loader.exec_module(aap)\n"
                          code))
    (string-trim (buffer-string))))

(ert-deftest airpods/the-helper-reads-what-the-airpods-say ()
  (skip-unless (executable-find "python3"))
  ;; examples from LibrePods' notes
  (should (equal (my-test-airpods-py
                  "print(aap.parse(bytes.fromhex('04000400040003040164020102016301010801110201')))")
                 "{'battery': {'left': [100, 'discharging'], 'right': [99, 'charging'], 'case': [17, 'discharging']}}"))
  (should (equal (my-test-airpods-py "print(aap.parse(bytes.fromhex('0400040009000d03000000')))")
                 "{'mode': 'transparency'}"))
  (should (equal (my-test-airpods-py "print(aap.parse(bytes.fromhex('0400040006000001')))")
                 "{'ear': ['in', 'out']}"))
  (should (equal (my-test-airpods-py "print(aap.parse(b'junk'))") "None"))
  ;; and what it sends to switch modes
  (should (equal (my-test-airpods-py "print(aap.mode_packet('anc').hex())") "0400040009000d02000000"))
  (should (equal (my-test-airpods-py "print(aap.mode_packet('adaptive').hex())") "0400040009000d04000000")))

(ert-deftest airpods/emacs-follows-what-they-say-and-sends-the-mode ()
  ;; a pretend helper: says it's connected, reports a mode and batteries,
  ;; and answers a mode command the way the AirPods do (echoing it)
  (my-test-with-dir dir
    (let* ((sent (expand-file-name "sent" dir))
           (fake (my-test-write dir "fake.py" (format "
import sys, json
def say(o): print(json.dumps(o), flush=True)
say({'connected': True})
say({'mode': 'anc'})
say({'battery': {'left': [80, 'discharging'], 'right': [78, 'discharging'], 'case': [40, 'charging']}})
for line in sys.stdin:
    with open(%S, 'a') as f:
        f.write(line)
    say({'mode': line.split()[1]})
" sent)))
           (my/airpods-helper fake)
           (inhibit-message t))
      (cl-letf (((symbol-function 'my/music-page-refresh) #'ignore))
        (unwind-protect
            (progn
              (my/airpods--start "AA:BB:CC:DD:EE:FF" "AirPods 5")
              (should (my-test-task-wait 5 (lambda () (plist-get my/airpods--state :battery))))
              (should (eq (plist-get my/airpods--state :mode) 'anc))
              (should (equal (my/airpods-summary)
                             "AirPods 5 · noise cancellation · L 80% · R 78% · case 40%⚡"))
              ;; N: anc -> transparency, sent to the AirPods
              (my/airpods-next-mode)
              ;; its contents, not just the file: under load it can be read
              ;; between being made and being written
              (should (my-test-task-wait 5 (lambda ()
                                             (and (file-exists-p sent)
                                                  (equal (with-temp-buffer (insert-file-contents sent)
                                                                           (buffer-string))
                                                         "mode transparency\n")))))
              (should (eq (plist-get my/airpods--state :mode) 'transparency)))
          (my/airpods--stop))
        (should-not (my/airpods-connected-p))))))

(ert-deftest airpods/the-menu-picks-a-mode ()
  (let ((my/airpods--state (list :name "AirPods" :mode 'anc))
        (my/airpods-menu-functions nil)
        (set nil))
    (cl-letf (((symbol-function 'my/airpods--require) #'ignore)
              ((symbol-function 'my/with-vertico) (lambda (f) (funcall f)))
              ((symbol-function 'my/airpods-set-mode) (lambda (m) (setq set m)))
              ((symbol-function 'completing-read)
               (lambda (_prompt table &rest _)
                 (let ((all (all-completions "" table)))
                   (should (= (length all) 4))
                   ;; the current one says so
                   (should (seq-find (lambda (c) (string-match-p "Noise cancellation.*now" c)) all))
                   (seq-find (lambda (c) (string-match-p "Transparency" c)) all)))))
      (my/airpods-menu)
      (should (eq set 'transparency)))))

(ert-deftest airpods/a-low-bud-warns-once-per-level ()
  (let ((my/airpods--warned nil) (warnings '())
        (my/airpods--state (list :ear '("in" "in"))))
    (cl-letf (((symbol-function 'my/airpods--warn) (lambda (text) (push text warnings))))
      (dolist (left '(22 19 18 17 9 8))
        (setq my/airpods--state (plist-put my/airpods--state :battery
                                           `((left ,left "discharging") (right 55 "discharging"))))
        (my/airpods--battery-warnings))
      (should (equal (reverse warnings) '("Left bud at 19%" "Left bud at 9%")))
      ;; charged: it can warn again
      (setq my/airpods--state (plist-put my/airpods--state :battery '((left 40 "charging"))))
      (my/airpods--battery-warnings)
      (should-not (alist-get 'left my/airpods--warned)))))

(ert-deftest airpods/their-mic-is-offered-in-music-mode-and-waited-for ()
  ;; in music mode their mic doesn't exist yet: it's offered anyway, and
  ;; picking it (no EasyEffects) waits for it before apps go to it
  (let* ((my/airpods--state (list :name "Blut's AirPods" :address "1C:77:54:67:15:46"))
         (my/audio-offer-airpods-mic t)
         (my/audio--mic-before nil)
         (default "alsa_input.usb-K66")
         (headset nil)
         (k66 "{\"index\":58,\"name\":\"alsa_input.usb-K66\",\"description\":\"K66 Analog Stereo\",\"properties\":{}}")
         (airpods "{\"index\":3265,\"name\":\"bluez_input.1C:77:54:67:15:46\",\"description\":\"(null)\",\"properties\":{}}")
         (inhibit-message t))
    (cl-letf (((symbol-function 'my/airpods-connected-p) (lambda () t))
              ((symbol-function 'my/audio-through-ee-p) #'ignore)
              ((symbol-function 'my/music-page-refresh) #'ignore)
              ((symbol-function 'my/audio--pactl)
               (lambda (&rest args)
                 (pcase args
                   ('("-f" "json" "list" "sources")
                    (format "[%s]" (if headset (concat k66 "," airpods) k66)))
                   ('("-f" "json" "list" "source-outputs") "[]")
                   ('("get-default-source") (concat default "\n"))
                   (`("set-default-source" ,name) (setq default name) "")
                   (`("set-card-profile" ,_ "headset-head-unit")
                    ;; the mic shows up a moment later
                    (run-at-time 0.5 nil (lambda () (setq headset t))) "")
                   (_ "")))))
      (should (equal (mapcar #'car (my/audio-mic-choices))
                     '("alsa_input.usb-K66" "bluez_input.1C:77:54:67:15:46")))
      (my/audio-use-mic "bluez_input.1C:77:54:67:15:46")
      (should (equal default "alsa_input.usb-K66"))      ; not there yet
      (should (my-test-task-wait 4 (lambda () (equal default "bluez_input.1C:77:54:67:15:46"))))
      ;; once it's there, it isn't listed twice
      (should (= (length (my/audio-mic-choices)) 2)))))

(ert-deftest airpods/their-mic-switches-to-headset-and-back ()
  (let* ((my/airpods--state (list :name "Blut's AirPods" :address "1C:77:54:67:15:46"))
         (my/audio--mic-before nil)
         (default "easyeffects_source")
         (calls '())
         (sources "[{\"index\":58,\"name\":\"alsa_input.usb-K66\",\"description\":\"K66 Analog Stereo\",\"properties\":{\"device.class\":\"sound\"}},
                    {\"index\":5197,\"name\":\"easyeffects_source\",\"description\":\"Easy Effects Source\",\"properties\":{}},
                    {\"index\":7,\"name\":\"bluez_output.1C_77_54_67_15_46.1.monitor\",\"description\":\"(null)\",\"properties\":{\"device.class\":\"monitor\"}},
                    {\"index\":3265,\"name\":\"bluez_input.1C:77:54:67:15:46\",\"description\":\"(null)\",\"properties\":{}}]")
         ;; Chrome in a call, pinned to EasyEffects' output; a visualizer
         ;; on a speaker; EasyEffects' own stream
         (chrome-on 5197)
         (recordings (lambda ()
                       (format "[{\"index\":1461,\"source\":%d,\"properties\":{\"application.name\":\"Google Chrome input\"}},
                                 {\"index\":1500,\"source\":7,\"properties\":{\"application.name\":\"visualizer\"}},
                                 {\"index\":1600,\"source\":58,\"properties\":{\"application.id\":\"com.github.wwmm.easyeffects\"}}]"
                               chrome-on)))
         (moved '())
         (inhibit-message t))
    (cl-letf (((symbol-function 'my/audio--pactl)
               (lambda (&rest args)
                 (push args calls)
                 (pcase args
                   ('("-f" "json" "list" "sources") sources)
                   ('("-f" "json" "list" "source-outputs") (funcall recordings))
                   ('("get-default-source") (concat default "\n"))
                   (`("set-default-source" ,name) (setq default name) "")
                   (`("move-source-output" ,id ,name)
                    (push (cons id name) moved)
                    (when (equal id "1461")
                      (setq chrome-on (pcase name ("bluez_input.1C:77:54:67:15:46" 3265)
                                        ("easyeffects_source" 5197) (_ 58))))
                    ""))))
              ((symbol-function 'my/music-page-refresh) #'ignore))
      ;; monitors aren't microphones, nor is EasyEffects' own output; the
      ;; AirPods' only when offered (this PC's Bluetooth breaks headset audio)
      (let ((my/audio-offer-airpods-mic nil))
        (should (equal (mapcar #'cdr (my/audio-mic-choices)) '("K66 Analog Stereo"))))
      (let ((my/audio-offer-airpods-mic t))
        (should (equal (mapcar #'cdr (my/audio-mic-choices))
                       '("K66 Analog Stereo" "Blut's AirPods (call quality while it's on)"))))
      ;; with EasyEffects: whichever you pick feeds it (patched live), apps
      ;; stay on its output, voice isolation for every mic
      (let ((ee-input "alsa_input.usb-K66"))
        (cl-letf (((symbol-function 'my/audio-through-ee-p) (lambda () t))
                  ((symbol-function 'my/ee-input) (lambda () ee-input))
                  ((symbol-function 'my/audio--feed-ee) (lambda (name) (setq ee-input name))))
          ;; walk away: the AirPods' mic, headset profile first, into EasyEffects
          (my/audio-use-mic "bluez_input.1C:77:54:67:15:46")
          (should (member '("set-card-profile" "bluez_card.1C_77_54_67_15_46" "headset-head-unit") calls))
          (should (equal ee-input "bluez_input.1C:77:54:67:15:46"))
          (should (equal default "easyeffects_source"))          ; apps: unchanged
          (should (equal my/audio--mic-before "alsa_input.usb-K66"))
          ;; Chrome was already on EasyEffects' output: nothing to move
          (should-not moved)
          ;; back: music quality (off for a moment first, so the music
          ;; link really restarts), EasyEffects on the K66 again
          (setq calls nil)
          (my/audio-mic-back)
          (should (member '("set-card-profile" "bluez_card.1C_77_54_67_15_46" "off") calls))
          (should-not (member '("set-card-profile" "bluez_card.1C_77_54_67_15_46" "a2dp-sink") calls))
          (should (my-test-task-wait 3 (lambda () (member '("set-card-profile" "bluez_card.1C_77_54_67_15_46" "a2dp-sink")
                                                          calls))))
          (should (equal ee-input "alsa_input.usb-K66"))
          (should (equal default "easyeffects_source"))
          ;; the K66 again, from the K66: what you hear isn't touched
          (setq calls nil)
          (my/audio-use-mic "alsa_input.usb-K66")
          (should-not (assoc "set-card-profile" calls))))
      ;; a call that wandered off (recording the K66 itself) comes back to it
      (setq chrome-on 58 moved nil)
      (cl-letf (((symbol-function 'my/audio-through-ee-p) (lambda () t))
                ((symbol-function 'my/ee-input) (lambda () "alsa_input.usb-K66"))
                ((symbol-function 'my/audio--feed-ee) #'ignore))
        (my/audio-use-mic "alsa_input.usb-K66")
        (should (equal moved '(("1461" . "easyeffects_source")))))
      ;; no EasyEffects: the mic itself becomes the default
      (cl-letf (((symbol-function 'my/audio-through-ee-p) #'ignore))
        (my/audio-use-mic "alsa_input.usb-K66")
        (should (equal default "alsa_input.usb-K66"))))))

(require 'modeline)

(ert-deftest airpods/the-tray-and-the-page ()
  (let ((my/airpods--process (start-process "fake-airpods" nil "sleep" "10"))
        (my/airpods--known '("1C:77:54:67:15:46" . "Blut's AirPods"))
        (my/airpods--state (list :name "Blut's AirPods" :mode 'anc
                                 :battery '((left 18 "discharging") (right 55 "discharging") (case 0 "disconnected"))
                                 :ear '("in" "in")))
        (my/airpods-low-battery '(20 10))
        (my/airpods--case-seen nil)
        (my/airpods-tray t))
    (unwind-protect
        (progn
          ;; connected: the lower bud, as a warning
          (let ((icon (my/airpods-tray-icon)))
            ;; %% in the string: the mode line shows it as one %
            (should (string-match-p " 18%%" icon))
            (should (eq (get-text-property (string-match "18" icon) 'face icon) 'warning))
            (should (string-match-p "Blut's AirPods · noise cancellation" (get-text-property 0 'help-echo icon))))
          ;; warnings off: nothing counts as low, nothing breaks
          (let ((my/airpods-low-battery nil))
            (should (my/airpods-tray-icon)))
          ;; the page: battery, modes (current marked), mic
          (cl-letf (((symbol-function 'my/audio-mics) (lambda () '(("k66" . "K66 Analog Stereo"))))
                    ((symbol-function 'my/audio-mic) (lambda () "k66"))
                    ;; not the real EasyEffects' settings
                    ((symbol-function 'my/audio-through-ee-p) #'ignore)
                    ((symbol-function 'display-buffer-in-side-window) (lambda (b _) (display-buffer b))))
            (save-window-excursion
              (my/airpods-page)
              (with-current-buffer my/airpods-page-buffer
                (should (string-match-p "Left .* 18%" (buffer-string)))
                (should (string-match-p "● n  Noise cancellation" (buffer-string)))
                (should (string-match-p "● K66 Analog Stereo" (buffer-string)))
                ;; the case isn't with them and was never seen
                (should (string-match-p "Case   not seen yet" (buffer-string))))
              (kill-buffer my/airpods-page-buffer))))
      (delete-process my/airpods--process))
    ;; away: a dim icon, still a way to the page
    (let ((my/airpods--process nil) (my/airpods--state nil))
      (should (string-match-p "not connected"
                              (get-text-property 0 'help-echo (my/airpods-tray-icon))))
      (let ((my/airpods-tray 'connected))
        (should-not (my/airpods-tray-icon))))))

(ert-deftest airpods/a-drop-while-worn-reconnects-a-few-times ()
  (let ((my/airpods-reconnect t) (my/airpods--worn t) (my/airpods--letting-go nil)
        (my/airpods--tries nil) (my/airpods--known '("1C:77" . "AirPods"))
        (scheduled 0))
    (cl-letf (((symbol-function 'run-at-time) (lambda (&rest _) (cl-incf scheduled))))
      (dotimes (_ 5) (my/airpods--dropped))
      (should (= scheduled 3))                    ; three tries, then it stops
      ;; in the case, or let go on purpose: no reconnecting
      (setq scheduled 0 my/airpods--tries nil my/airpods--worn nil)
      (my/airpods--dropped)
      (setq my/airpods--worn t my/airpods--letting-go t)
      (my/airpods--dropped)
      (should (= scheduled 0)))))

(ert-deftest airpods/the-case-battery-is-kept-when-it-goes ()
  (let ((my/airpods--case-seen nil) (inhibit-message t))
    (cl-letf (((symbol-function 'my/airpods--changed) #'ignore))
      (my/airpods--event '((battery (left 80 "discharging") (case 62 "discharging"))))
      (should (equal (seq-take my/airpods--case-seen 2) '(62 "discharging")))
      ;; the case closed, away: the last level stays
      (my/airpods--event '((battery (left 79 "discharging") (case 0 "disconnected"))))
      (should (equal (car my/airpods--case-seen) 62))
      (should (file-exists-p my/airpods-case-file)))))

(require 'activity-bar)

(ert-deftest airpods/on-the-activity-bar-above-music ()
  (let* ((items my/activity-items)
         (bottom (cdr (memq 'bottom items))))
    ;; first of the bottom group, right above Music
    (should (eq (car (nth 0 bottom)) 'airpods))
    (should (eq (car (nth 1 bottom)) 'music))
    (should (eq (nth 4 (assq 'airpods items)) 'my/airpods-page-toggle)))
  ;; it opens and closes the page
  (cl-letf (((symbol-function 'my/audio-mics) #'ignore)
            ((symbol-function 'display-buffer-in-side-window) (lambda (b _) (display-buffer b))))
    (let ((my/airpods--process nil) (my/airpods--state nil))
      (save-window-excursion
        (my-test-plain-windows)
        (split-window)                  ; somewhere for it to go
        (my/airpods-page-toggle)
        (should (my/airpods-page-shown-p))
        (my/airpods-page-toggle)
        (should-not (my/airpods-page-shown-p))))
    (kill-buffer my/airpods-page-buffer)))

(ert-deftest airpods/debug-logs-every-packet ()
  (let ((command nil) (my/airpods-debug nil) (inhibit-message t))
    (cl-letf (((symbol-function 'make-process)
               (lambda (&rest args) (setq command (plist-get args :command)) nil))
              ((symbol-function 'my/audio-current-mic) #'ignore)
              ((symbol-function 'my/airpods--changed) #'ignore))
      (my/airpods--start "1C:77" "AirPods")
      (should (equal (car command) "python3"))
      (my/airpods-debug)                 ; on: not connected, nothing restarted
      (my/airpods--start "1C:77" "AirPods")
      (should (equal (seq-take command 2) '("sh" "-c")))
      ;; (the address shell-quoted: 1C\:77)
      (should (string-match-p "--debug 1C.?:77 2>>.*airpods-debug.log" (nth 2 command)))
      (should (file-exists-p my/airpods-debug-log))
      (my/airpods-debug)
      (should-not my/airpods-debug))))

(ert-deftest airpods/found-among-connected-devices ()
  (cl-letf (((symbol-function 'call-process)
             (lambda (&rest _)
               (insert "Device 9C:AA:1B:0D:35:52 Xbox Wireless Controller\n"
                       "Device 40:A1:B2:C3:D4:E5 lim's AirPods\n")
               0)))
    (should (equal (my/airpods--find) '("40:A1:B2:C3:D4:E5" . "lim's AirPods"))))
  (cl-letf (((symbol-function 'call-process)
             (lambda (&rest _) (insert "Device 9C:AA:1B:0D:35:52 Xbox Wireless Controller\n") 0)))
    (should-not (my/airpods--find))))

;;; test-airpods.el ends here
