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
       (cl-letf (((symbol-function 'my/ee--quit-and-wait) #'ignore)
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

(ert-deftest easyeffects/voice-isolation-levels ()
  (my-test-with-ee-db
   (let ((inhibit-message t))
     (should (eq (my/ee-isolation) 'both))         ; neither bypassed: both on
     (my/ee-set-isolation 'strong)
     (should (eq (my/ee-isolation) 'strong))
     (should (equal (my/ee--get "rnnoiserc" "[sie][RNNoise#0]" "bypass") "true"))
     (should (equal (my/ee--get "rnnoiserc" "[sie][RNNoise#0]" "release") "40"))   ; kept
     (my/ee-set-isolation 'off)
     (should (eq (my/ee-isolation) 'off))
     (my/ee-set-isolation 'light)
     (should (eq (my/ee-isolation) 'light))
     (should (= restarts 3)))))

(ert-deftest easyeffects/its-mic-and-a-restart-only-when-it-changes ()
  (my-test-with-ee-db
   (my/ee-set-input "alsa_input.usb-K66")          ; the same: nothing to do
   (should (= restarts 0))
   (my/ee-set-input "bluez_input.1C:77:54:67:15:46")
   (should (equal (my/ee-input) "bluez_input.1C:77:54:67:15:46"))
   (should (equal (my/ee--get "easyeffectsrc" "[StreamInputs]" "useDefaultInputDevice") "false"))
   (should (= restarts 1))))

;;; test-easyeffects.el ends here
