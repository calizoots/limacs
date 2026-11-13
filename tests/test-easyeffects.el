;;; tests/test-easyeffects.el  -*- lexical-binding: t; -*-

;; EasyEffects: its settings written right, applied with a restart
;; (on copies in the sandbox: the real ~/.config/easyeffects is never touched)

(require 'my-easyeffects)

(defmacro my-test-with-ee-db (&rest body)
  "BODY with EasyEffects' settings in a sandbox copy, never restarting it."
  `(my-test-with-dir dir
     (let ((my/ee-db dir) (restarts 0))
       (my-test-write dir "easyeffectsrc"
                      "[StreamInputs]\ninputDevice=alsa_input.usb-K66\nplugins=rnnoise#0,deepfilternet#0\n\n[StreamOutputs]\noutputDevice=bluez_output.1\n")
       (my-test-write dir "rnnoiserc" "[sie][RNNoise#0]\nenableVad=true\nrelease=40\n")
       (my-test-write dir "deepfilternetrc" "[sie][DeepFilterNet#0]\npostFilterBeta=0.02\n")
       (cl-letf (((symbol-function 'my/ee--quit-and-wait) (lambda (then) (funcall then)))
                 ((symbol-function 'my/ee--start) (lambda () (cl-incf restarts)))
                 ((symbol-function 'my/ee-running-p) (lambda () t)))
         ,@body))))

(ert-deftest easyeffects/settings-read-and-written-in-their-sections ()
  (my-test-with-ee-db
   (should (equal (my/ee-input) "alsa_input.usb-K66"))
   ;; an existing key changes in place, the rest stays
   (my/ee--set "easyeffectsrc" "[StreamInputs]" "inputDevice" "bluez_input.X")
   (should (equal (my/ee-input) "bluez_input.X"))
   (should (equal (my/ee--get "easyeffectsrc" "[StreamOutputs]" "outputDevice") "bluez_output.1"))
   (should (equal (my/ee--get "easyeffectsrc" "[StreamInputs]" "plugins") "rnnoise#0,deepfilternet#0"))
   ;; a new key lands in its own section, not the next one
   (my/ee--set "easyeffectsrc" "[StreamInputs]" "useDefaultInputDevice" "false")
   (should (equal (my/ee--get "easyeffectsrc" "[StreamInputs]" "useDefaultInputDevice") "false"))
   (should-not (my/ee--get "easyeffectsrc" "[StreamOutputs]" "useDefaultInputDevice"))
   ;; a new section and a new file
   (my/ee--set "easyeffectsrc" "[Window]" "width" "900")
   (should (equal (my/ee--get "easyeffectsrc" "[Window]" "width") "900"))
   (my/ee--set "gaterc" "[sie][Gate#0]" "bypass" "true")
   (should (equal (my/ee--get "gaterc" "[sie][Gate#0]" "bypass") "true"))))

(ert-deftest easyeffects/voice-isolation-is-only-read ()
  (my-test-with-ee-db
   ;; both in the chain, neither bypassed
   (should (eq (my/ee-isolation) 'both))
   ;; bypassed in EasyEffects, or not in the chain at all
   (my/ee--set "rnnoiserc" "[sie][RNNoise#0]" "bypass" "true")
   (should (eq (my/ee-isolation) 'strong))
   (my/ee--set "easyeffectsrc" "[StreamInputs]" "plugins" "rnnoise#0,equalizer#0")
   (should (eq (my/ee-isolation) 'off))
   ;; and nothing here can change your plugins
   (should-not (fboundp 'my/ee-set-isolation))
   (should (= restarts 0))))

(ert-deftest easyeffects/its-mic-and-a-restart-only-when-it-changes ()
  (my-test-with-ee-db
   (my/ee-set-input "alsa_input.usb-K66")          ; the same: nothing to do
   (should (= restarts 0))
   (my/ee-set-input "bluez_input.1C:77:54:67:15:46")
   (should (equal (my/ee-input) "bluez_input.1C:77:54:67:15:46"))
   (should (equal (my/ee--get "easyeffectsrc" "[StreamInputs]" "useDefaultInputDevice") "false"))
   (should (= restarts 1))))

(ert-deftest easyeffects/restarting-it-never-blocks-emacs ()
  ;; it takes a while to quit: Emacs goes on, the change comes after
  (my-test-with-dir dir
    (let ((my/ee-db dir) (running t) (started 0) (done nil))
      (my-test-write dir "easyeffectsrc" "[StreamInputs]\ninputDevice=a\n")
      (cl-letf (((symbol-function 'my/ee-running-p) (lambda () running))
                ((symbol-function 'my/ee--start) (lambda () (cl-incf started)))
                ((symbol-function 'call-process) #'ignore))     ; no real --quit
        (let ((t0 (float-time)))
          (my/ee-apply '(("easyeffectsrc" "[StreamInputs]" "inputDevice" "b")) (lambda () (setq done t)))
          (should (< (- (float-time) t0) 0.1))   ; back at once
          (should-not done)
          (should (equal (my/ee-input) "a")))    ; not written while it runs
        (setq running nil)                        ; it has quit
        (should (my-test-task-wait 2 (lambda () done)))
        (should (equal (my/ee-input) "b"))
        (should (= started 1))))))

;;; test-easyeffects.el ends here
