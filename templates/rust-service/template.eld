;; a template for New project (Welcome page: n, or SPC p n)
;; see templates/README.md for what each key does
(:title "Rust service (luhproc)"
 :doc "An http app the moth way: luhcli commands, luhproc forks the app and a worker, managers own the state."
 :order 30
 :open "src/main.rs"
 :ports (port)
 :after ("cargo fetch"))
