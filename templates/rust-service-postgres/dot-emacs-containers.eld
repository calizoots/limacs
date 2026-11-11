;; {{name}}'s containers (Emacs: SPC d d the panel, SPC d u start, SPC d k stop)
;;
;; Each is a plist:
;;   :name      the container's name            :image  what it runs
;;   :ports     ("HOST:CONTAINER" ...)           :env    ("KEY=value" ...)
;;   :volumes   ("NAME:/path" ...), kept when the container is recreated
;;   :command   (...) after the image            :args   (...) extra run flags
;;   :shell     what `e' opens inside it (default sh)
;;   :reset     what `x' runs inside it (start over)
;;   :url       what `y' copies
;; Add another with `a' on the Containers page (postgres, redis, … templates),
;; or write one here; after editing a running one, `R' recreates it.
((:name "{{name}}-pg"
  :image "docker.io/library/postgres:17"
  :ports ("{{db_port}}:5432")
  :env ("POSTGRES_USER=dev" "POSTGRES_PASSWORD=dev" "POSTGRES_DB={{crate}}")
  :volumes ("{{name}}-pg-data:/var/lib/postgresql/data")
  :shell ("psql" "-U" "dev" "-d" "{{crate}}")
  :reset "psql -U dev -d {{crate}} -c 'DROP SCHEMA public CASCADE; CREATE SCHEMA public;'"
  :url "postgres://dev:dev@localhost:{{db_port}}/{{crate}}"))
