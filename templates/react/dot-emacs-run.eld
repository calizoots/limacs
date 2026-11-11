{{run-docs}}
;; (package.json's dev / build / preview / typecheck are already there;
;; "dev" is a server: http://localhost:{{web_port}})
((:name "install" :command "npm install")
 (:name "typecheck on save" :command "npx tsc" :watch t))
