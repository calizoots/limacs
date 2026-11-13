;;; tests/test-airpods.el  -*- lexical-binding: t; -*-

;; AirPods: the helper's packets, and Emacs's side with a pretend helper

(require 'my-airpods)

(defun my-test-airpods-py (code)
  "Run CODE with the helper loaded as module `aap'; its printed output."
  (with-temp-buffer
    (call-process "python3" nil t nil "-I" "-c"
                  (concat "import importlib.util as u\n"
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
    open(%S, 'a').write(line)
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
              (should (my-test-task-wait 5 (lambda () (file-exists-p sent))))
              (should (equal (with-temp-buffer (insert-file-contents sent) (buffer-string))
                             "mode transparency\n"))
              (should (eq (plist-get my/airpods--state :mode) 'transparency)))
          (my/airpods--stop))
        (should-not (my/airpods-connected-p))))))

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
