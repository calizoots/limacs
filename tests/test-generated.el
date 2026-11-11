;;; tests/test-generated.el  -*- lexical-binding: t; -*-

;; finding what build scripts generated

(require 'my-generated)

(defun my-test-touch (file seconds-ago)
  (set-file-times file (time-subtract (current-time) seconds-ago)))

(ert-deftest generated/newest-out-dir-wins-and-this-package-first ()
  (my-test-with-dir dir
    (let* ((target (expand-file-name "target" dir))
           (old (my-test-write target "debug/build/bench_sqlite-aaa/out/orm.rs" "old"))
           (new (my-test-write target "debug/build/bench_sqlite-bbb/out/orm.rs" "new"))
           (_ (my-test-write target "debug/build/bench_sqlite-bbb/out/users.rs" "u"))
           ;; the build script's own folder: no .rs output there
           (_ (my-test-write target "debug/build/bench_sqlite-ccc/build-script-build" "bin"))
           (_ (my-test-write target "debug/build/bench_postgres-ddd/out/orm.rs" "pg")))
      (my-test-touch old 100)
      (my-test-touch new 10)
      (cl-letf (((symbol-function 'my/generated--metadata)
                 (lambda (_)
                   (list :target target
                         :packages (list (cons "bench_postgres" (expand-file-name "bench/postgres/" dir))
                                         (cons "bench_sqlite" (expand-file-name "bench/sqlite/" dir)))))))
        (let ((files (my/generated-files (expand-file-name "bench/sqlite/src/" dir))))
          ;; this package's files first, from its newest build
          (should (equal (car (car files)) "bench_sqlite › orm.rs"))
          (should (equal (cdr (car files)) new))
          (should (assoc "bench_sqlite › users.rs" files))
          (should (assoc "bench_postgres › orm.rs" files))
          (should (= (length files) 3)))))))

(ert-deftest generated/opens-read-only-without-a-language-server ()
  (my-test-with-dir dir
    (let* ((file (my-test-write dir "out/orm.rs" "pub mod users;"))
           (lsp-called nil))
      (cl-letf (((symbol-function 'lsp) (lambda (&rest _) (setq lsp-called t))))
        (save-window-excursion
          (my/generated-open file "bench_sqlite")
          (unwind-protect
              (progn
                (should buffer-read-only)
                (should my/generated-mode)
                (should (equal (buffer-name) "‹bench_sqlite› orm.rs"))
                (should-not lsp-called))
            (kill-buffer)))))))

;;; test-generated.el ends here
