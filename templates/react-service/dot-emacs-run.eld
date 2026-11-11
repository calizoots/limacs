{{run-docs}}
;; "dev: web + api" starts both side by side; the page is
;; http://localhost:{{web_port}}, and Vite sends /api to the service on {{port}}.
((:name "api" :command "cargo run -- app run" :kind server)
 (:name "web" :command "cd ui && npm run dev" :kind server)
 (:name "dev: web + api" :group ("api" "web"))
 (:name "web: install" :command "cd ui && npm install")
 (:name "web: build" :command "cd ui && npm run build")
 (:name "web: typecheck" :command "cd ui && npx tsc")
 (:name "app: start" :command "cargo run -- app start")
 (:name "app: stop" :command "cargo run -- app stop")
 (:name "app: info" :command "cargo run -- app info"))
