# Project templates

What **New project** offers (the Welcome page: `n`; `SPC p n`; "new project"
in search).  Each folder here is one template: its files, plus a
`template.eld` that says what it is.

## template.eld

```elisp
(:title "Rust service (luhproc)"   ; what the list shows
 :doc "One line on what you get."  ; shown beside it
 :order 30                         ; place in the list (low first)
 :open "src/main.rs"               ; the file opened when it's made
 :ports (port db_port)             ; free ports to pick (see below)
 :after ("npm install")            ; commands run once it's made (Run panel)
 :extends "rust-service"           ; copy that template's files first
 :include (("react" . "ui")))      ; copy that template into ui/
```

Only `:title` is needed.  With `:extends` and `:include`, files are
copied in that order (extends, includes, then this folder), so a file
here with the same path replaces the one before.  `:after` and `:open`
come from the template itself, else from the one it extends.

## Files

- Paths and contents are copied as they are, with the `{{…}}` below
  filled in.
- A name starting `dot-` becomes a dotfile: `dot-gitignore` is written
  as `.gitignore` (a real `.gitignore` in here would be read by git as
  rules for ~/.emacs.d itself).
- Every project gets `git init`.

## Placeholders

| written      | becomes                                                  |
|--------------|----------------------------------------------------------|
| `{{name}}`   | the name you typed: `my-app`                             |
| `{{crate}}`  | as an identifier: `my_app`                               |
| `{{TASK}}`   | upper case: `MY_APP` (luhproc's worker variables)        |
| `{{title}}`  | as words: `My App`                                       |
| `{{year}}`   | this year                                                |
| `{{port}}`   | a free port from 3000 up (the app / API)                 |
| `{{web_port}}` | a free port from 5173 up (Vite)                        |
| `{{db_port}}`  | a free port from 5432 up (a database container)        |
| `{{run-docs}}` | the comment block from `run-docs.txt` (how .emacs-run.eld works) |

Ports are only worked out for the ones named in `:ports`.

## A new template

1. Make a folder here: `templates/my-thing/`.
2. Put the project's files in it, using the placeholders.
3. Add a `template.eld` with at least a `:title`.
4. Usually a `dot-emacs-run.eld` (start it with `{{run-docs}}`) and, if
   it needs a database or the like, a `dot-emacs-containers.eld`.

It's in the list the next time you open New project.
