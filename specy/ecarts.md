# auto-build — Écarts

Écarts relevés entre le code et les spécifications, à corriger (issue #37).

Chaque écart décrit l'existant et sa source.

## Écarts constatés

### Anomalies probables

| Id | Constat | Source | Exigence concernée |
|----|---------|--------|--------------------|
| E-01 | Aucun projet du monorepo n'appelle `tasks/frontend`, `tasks/uberjar`, `tasks/repl-fe`, `tasks/web/*`, `project/map` ni `project/shadow/write-edn`. Ces tâches sont gardées. Le livrable uberjar existe en trois variantes, qui appellent chacune un alias de construction du projet (`-T:build compile-jar`, `-T:uberjar`, `-T<alias> :production-dir`) et partagent la livraison git (`tasks/delivery`). | `src/auto_build/tasks/frontend.clj`, `uberjar.clj`, `web/prod_build.clj` | REQ-LIV-001 à 005, REQ-DEV-003 à 005 (priorité `could`) |
