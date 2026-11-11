{{run-docs}}
;; "serve" is the app in the foreground, rebuilt and restarted on save.
;; The app: commands are luhproc's background workers (the way it runs
;; for real); their logs are where "app: info" says.
((:name "serve" :command "cargo run -- app run" :kind server :watch t)
 (:name "app: start" :command "cargo run -- app start")
 (:name "app: stop" :command "cargo run -- app stop")
 (:name "app: restart" :command "cargo run -- app restart")
 (:name "app: info" :command "cargo run -- app info")
 (:name "config" :command "cargo run -- config list"))
