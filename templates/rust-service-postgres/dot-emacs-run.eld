{{run-docs}}
;; The database runs in a container (.emacs-containers.eld): start it
;; first with SPC d u (or the Containers panel, SPC d d).
;; "serve" is the app in the foreground, rebuilt and restarted on save.
((:name "serve" :command "cargo run -- app run" :kind server :watch t)
 (:name "app: start" :command "cargo run -- app start")
 (:name "app: stop" :command "cargo run -- app stop")
 (:name "app: restart" :command "cargo run -- app restart")
 (:name "app: info" :command "cargo run -- app info")
 (:name "config" :command "cargo run -- config list"))
