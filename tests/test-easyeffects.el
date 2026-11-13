;;; tests/test-easyeffects.el  -*- lexical-binding: t; -*-

;; EasyEffects: its settings read (never written), its mic re-patched live
;; (settings are copies in the sandbox; pw-link is pretend)

(require 'my-easyeffects)

(defmacro my-test-with-ee-db (&rest body)
  "BODY with EasyEffects' settings in a sandbox copy."
  `(my-test-with-dir dir
     (let ((my/ee-db dir))
       (my-test-write dir "easyeffectsrc"
                      "[StreamInputs]\ninputDevice=alsa_input.usb-K66\nplugins=rnnoise#0,deepfilternet#0\n\n[StreamOutputs]\noutputDevice=bluez_output.1\n")
       (my-test-write dir "rnnoiserc" "[sie][RNNoise#0]\nenableVad=true\nrelease=40\n")
       (my-test-write dir "deepfilternetrc" "[sie][DeepFilterNet#0]\npostFilterBeta=0.02\n")
       ,@body)))

(ert-deftest easyeffects/settings-are-read-in-their-sections ()
  (my-test-with-ee-db
   (cl-letf (((symbol-function 'my/ee-fed-by) #'ignore))   ; nothing patched
     (should (equal (my/ee-input) "alsa_input.usb-K66")))   ; section on line 1
   (should (equal (my/ee--get "easyeffectsrc" "[StreamOutputs]" "outputDevice") "bluez_output.1"))
   (should-not (my/ee--get "easyeffectsrc" "[StreamOutputs]" "inputDevice"))
   (should-not (fboundp 'my/ee--set))))                     ; nothing writes them

(ert-deftest easyeffects/voice-isolation-is-only-read ()
  (my-test-with-ee-db
   ;; both in the chain, neither bypassed
   (should (eq (my/ee-isolation) 'both))
   ;; bypassed in EasyEffects
   (my-test-write dir "rnnoiserc" "[sie][RNNoise#0]\nbypass=true\n")
   (should (eq (my/ee-isolation) 'strong))
   ;; not in the chain at all
   (my-test-write dir "easyeffectsrc" "[StreamInputs]\nplugins=rnnoise#0,equalizer#0\n")
   (should (eq (my/ee-isolation) 'off))
   (should-not (fboundp 'my/ee-set-isolation))))

(defconst my-test-pw-links
  " 101 alsa_input.usb-K66:capture_FL
 180   |->  235 ee_sie_rnnoise:input_FL
 102 alsa_input.usb-K66:capture_FR
 241   |->  228 ee_sie_rnnoise:input_FR
 245 ee_sie_spectrum:output_FL
 209   |->  160 ee_sie_output_level:input_FL
 236 easyeffects_source:input_FL
 119   |<-  252 ee_sie_output_level:output_FL
"
  "pw-link -l -I as it reads with the K66 feeding EasyEffects.")

(defconst my-test-pw-outputs
  " 101 alsa_input.usb-K66:capture_FL
 102 alsa_input.usb-K66:capture_FR
 221 bluez_input.1C:77:54:67:15:46:capture_MONO
 106 alsa_output.pci:monitor_FL
")

(ert-deftest easyeffects/the-mic-is-repatched-live-new-first ()
  (let ((calls '()))
    (cl-letf (((symbol-function 'my/ee--pw-link)
               (lambda (&rest args)
                 (pcase args
                   ('("-l" "-I") my-test-pw-links)
                   ('("-o" "-I") my-test-pw-outputs)
                   (_ (push args calls) "")))))
      ;; what feeds it now: the K66 (EasyEffects' own links don't count)
      (should (equal (my/ee-fed-by) "alsa_input.usb-K66"))
      (should (equal (mapcar #'car (my/ee--links)) '(180 241)))
      ;; the AirPods' one mono port to both inputs, then the K66 unplugged
      (should (my/ee-feed "bluez_input.1C:77:54:67:15:46"))
      (should (equal (reverse calls)
                     '(("221" "235") ("221" "228") ("-d" "180") ("-d" "241"))))
      ;; already feeding it: nothing to do
      (setq calls nil)
      (should (my/ee-feed "alsa_input.usb-K66"))
      (should-not calls)
      ;; a mic that isn't there: nothing is unplugged
      (should-not (my/ee-feed "alsa_input.gone"))
      (should-not calls))))

;;; test-easyeffects.el ends here
