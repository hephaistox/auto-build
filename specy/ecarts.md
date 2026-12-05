# auto-build — Écarts

Écarts relevés entre le code et les spécifications, à corriger (issue #37).

Chaque point décrit l'existant et sa source. Deux sections :

- **E** : écart constaté (anomalie, incohérence ou code mort) ;
- **D** : duplication.

## Écarts constatés

### Anomalies probables

| Id | Constat | Source | Exigence concernée |
|----|---------|--------|--------------------|
| E-01 | Aucun projet du monorepo n'appelle `tasks/frontend`, `tasks/uberjar`, `tasks/repl-fe`, `tasks/web/*`, `project/map` ni `project/shadow/write-edn`. Ces tâches sont gardées. Le livrable uberjar existe en trois variantes divergentes (`-T:build compile-jar`, `-T:uberjar`, `-T<alias> :production-dir`). | `src/auto_build/tasks/frontend.clj`, `uberjar.clj`, `web/prod_build.clj` | REQ-LIV-001 à 005, REQ-DEV-003 à 005 (priorité `could`) |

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
| D-02 | `extract-project` et `project-dir` sont définis deux fois. | `src/auto_build/tasks/copy.clj`, `src/auto_build/project/cfg_mgt.clj` |
| D-03 | `git-subdir-data` copie `git-data`, sans la vérification du dépôt git. `git-data` lance `git status` avant de vérifier que le répertoire existe. | `src/auto_build/project/cfg_mgt.clj` |
| D-04 | `aliases-in-shadow` est copié à l'identique dans les deux tâches ClojureScript, comme leur `cli-opts`. | `src/auto_build/tasks/cljs_node_test.clj`, `cljs_browser_test.clj` |
| D-05 | Trois constructions d'uberjar et deux surveillances shadow-cljs (`repl-fe`, `web/dev-repl`). | voir E-01 |
| D-07 | Les workflows GitHub et `.zprintrc` (« V1 - For all projects ») sont communs aux projets. Le commit `34bc8f4` a retiré ce marqueur du workflow de validation. | `.github/workflows/*.yml`, `.zprintrc` (partagés par la tâche `copy`) |
