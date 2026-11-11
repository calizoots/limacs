{{run-docs}}
;; (cargo's test / build / check / clippy, and "example demo", are already there)
((:name "test on save" :command "cargo test" :watch t)
 (:name "test (show output)" :command "cargo test -- --nocapture")
 (:name "docs" :command "cargo doc --no-deps --open"))
