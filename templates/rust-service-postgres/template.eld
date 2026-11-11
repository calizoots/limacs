;; a template for New project: the Rust service, with a Postgres database
;; in a container.  :extends copies rust-service first, then these files
;; on top (same path = replaced).
(:title "Rust service + Postgres (luhproc, container)"
 :doc "The Rust service with a database: a DatabaseManager (sqlx, migrations in migr/), and Postgres in a container."
 :extends "rust-service"
 :order 40
 :open "src/managers/notes.rs"
 :ports (port db_port))
