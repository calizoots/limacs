{{run-docs}}
;; (cargo's own run / build / test / check / clippy are already there)
((:name "run (release)" :command "cargo run --release")
 (:name "test (show output)" :command "cargo test -- --nocapture")
 (:name "check on save" :command "cargo check" :watch t))
