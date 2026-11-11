;; a template for New project: React in ui/, the Rust service behind it.
;; :extends copies rust-service first; :include copies the react template
;; into ui/; then these files go on top.
(:title "React app + Rust service (luhproc)"
 :doc "Full stack: the React app in ui/ and the Rust service as its API; Vite sends /api to the service."
 :extends "rust-service"
 :include (("react" . "ui"))
 :order 20
 :open "ui/src/App.tsx"
 :ports (port web_port)
 :after ("cd ui && npm install" "cargo fetch"))
