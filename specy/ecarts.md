# auto-build — Écarts

Écarts relevés entre le code et les spécifications, à corriger (issue #37).

Chaque point décrit l'existant et sa source. Deux sections :

- **E** : écart constaté (anomalie, incohérence ou code mort) ;
- **D** : duplication.

## Écarts constatés

### Anomalies probables

| Id | Constat | Source | Exigence concernée |
|----|---------|--------|--------------------|
| E-01 | Aucun projet du monorepo n'appelle `tasks/frontend`, `tasks/uberjar`, `tasks/repl-fe`, `tasks/web/*`, `project/map` ni `project/shadow/write-edn`. Ces tâches sont gardées. Le livrable uberjar existe en trois variantes, qui appellent chacune un alias de construction du projet (`-T:build compile-jar`, `-T:uberjar`, `-T<alias> :production-dir`) et partagent la livraison git (`tasks/delivery`). | `src/auto_build/tasks/frontend.clj`, `uberjar.clj`, `web/prod_build.clj` | REQ-LIV-001 à 005, REQ-DEV-003 à 005 (priorité `could`) |

### Incohérences de comportement entre tâches

| Id | Constat | Source | Exigence concernée |
|----|---------|--------|--------------------|

### Documentation et métadonnées

| Id | Constat | Source | Exigence concernée |
|----|---------|--------|--------------------|
| E-21 | Docstrings copiées-collées : les tâches cljs-node-test et cljs-browser-test sont décrites par « Remove file from `filepaths`… ». `web/dev-repl` et `web/css` citent `uberjar-aliases`, qui n'est pas leur paramètre. `git-data` et `git-subdir-data` annoncent `:git-statuts`. `docs.clj` renvoie au dépôt `automaton-build`. | `src/auto_build/tasks/*.clj`, `src/auto_build/project/cfg_mgt.clj` | — |

## Duplications

| Id | Constat | Source |
|----|---------|--------|
| D-07 | Les workflows GitHub et `.zprintrc` (« V1 - For all projects ») sont communs aux projets. Le commit `34bc8f4` a retiré ce marqueur du workflow de validation. | `.github/workflows/*.yml`, `.zprintrc` (partagés par la tâche `copy`) |
