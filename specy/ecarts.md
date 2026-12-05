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
| E-02 | Le lint passe deux fois chaque répertoire à clj-kondo : la commande concatène la liste transformée, puis la liste d'origine. | `src/auto_build/tasks/lint.clj:lint-cmd` | REQ-QUA-004 |
| E-03 | `repl-cljs` appelle `execute-if-success` avec ses arguments dans le désordre (commande à la place de la verbosité, titre à la place de la commande…) : la fonction ne peut pas marcher. | `src/auto_build/tasks/frontend.clj:repl-cljs` | — |
| E-04 | `project/shadow/write-edn` inverse les arguments `printers` et chemin de `edn-utils/write-edn`. | `src/auto_build/project/shadow.clj:write-edn` | — |
| E-05 | `kill` teste `still-running?` (la fonction, toujours vraie) au lieu de l'appeler. | `src/auto_build/os/cmd.clj:kill` | REQ-CMD-009 |
| E-06 | `move-bol-down`, `move-bol-up` et `move-column` écrivent `\0001b` au lieu de `\u001b`. `move-to` termine par `]` au lieu de `H`. | `src/auto_build/os/colorized_text.clj` | — |
| E-08 | Sans variable d'environnement, `web/prod-build/build` rend `nil` au lieu d'un code de sortie : `(exit nil)` échoue alors. La variante avec envoi affiche l'adresse du dépôt de production dans son message d'étape, alors que le code la cache « pour des raisons de sécurité ». | `src/auto_build/tasks/web/prod_build.clj:build`, `build-and-push` | REQ-LIV-004, REQ-NFR-007 |
| E-09 | Sous Linux, `cp -fr <tmp>/<version>/ <version>/` copie le répertoire *dans* le répertoire cible (`<version>/<version>`) ; sous macOS, il en copie le contenu. `index.html` est un lien symbolique vers un répertoire, et GitHub Pages ne le suivrait pas. | `src/auto_build/tasks/docs.clj:docs*` | REQ-DOC-004 |
| E-10 | Les deux fichiers de `test/auto_build/` (`project/deps_test.clj`, `tasks/deps_test.clj`) ne sont lancés par aucun alias : `:test-bb` ne lit que `test/src`. Les tests de `flatten-deps` et de `local-deps` ne tournent donc jamais, ni en local ni en CI. | `deps.edn:test-bb` | REQ-PRJ-001, REQ-PRJ-003 |
| E-11 | `formatter_test.clj` contient des assertions commentées (`#_`), dont une avec un chemin de poste (`/Users/anthonycaumond/.zprintrc`). | `test/src/auto_build/code/formatter_test.clj` | REQ-QUA-002, REQ-QUA-003 |

### Incohérences de comportement entre tâches

| Id | Constat | Source | Exigence concernée |
|----|---------|--------|--------------------|
| E-14 | `clean` déclare des options `--tag` et `--message` qu'il n'utilise pas. `frontend` et `uberjar` lisent `tag` et `message` sans les déclarer. | `src/auto_build/tasks/clean.clj`, `frontend.clj`, `uberjar.clj` | REQ-CLI-002 |
| E-15 | `deps`, `copy`, `init`, `uberjar` et `frontend` n'analysent pas leurs options : pas de `--help`, et une option inconnue est ignorée. `heph-info` affiche son titre avant de traiter `--help`. | `src/auto_build/tasks/*.clj` | REQ-CLI-001, REQ-CLI-002 |
| E-16 | Les tests ClojureScript sont toujours en mode verbeux (`true` passé en dur) : l'option `-v` est sans effet. | `src/auto_build/tasks/cljs_node_test.clj`, `cljs_browser_test.clj` | REQ-CMD-004 |
| E-17 | `repl` et `repl-fe` affichent « Execute » avec `println`, hors des printers. `repl-fe` reprend le titre « Start clj repl ». `css-repl-watch` annonce « Build frontend in production mode » alors qu'il surveille en mode développement. | `src/auto_build/tasks/repl.clj`, `repl_fe.clj`, `web/css.clj` | REQ-DEV-001, REQ-DEV-003, REQ-DEV-005 |
| E-18 | `h1-valid` ne remet pas la couleur par défaut : le texte suivant reste vert. `h1-error` la remet deux fois. `level1-header` n'expose pas `h3`. | `src/auto_build/echo/headers.clj`, `src/auto_build/echo.clj` | REQ-AFF-002 |
| E-19 | Si `formatter-setup` échoue, `format-file` affiche `(normalln message)`, mais `message` n'existe pas dans le résultat : la ligne affichée est vide. | `src/auto_build/code/formatter.clj:format-file` | REQ-QUA-002 |
| E-20 | `analyze-res` ne garde pas ce que la fonction d'analyse ajoute (`:branch-name`, `:run-id`) : seul son statut compte. | `src/auto_build/os/cmd.clj:analyze-res` | — |

### Documentation et métadonnées

| Id | Constat | Source | Exigence concernée |
|----|---------|--------|--------------------|
| E-21 | Docstrings copiées-collées : les tâches cljs-node-test et cljs-browser-test sont décrites par « Remove file from `filepaths`… ». `web/dev-repl` et `web/css` citent `uberjar-aliases`, qui n'est pas leur paramètre. `git-data` et `git-subdir-data` annoncent `:git-statuts`. `docs.clj` renvoie au dépôt `automaton-build`. | `src/auto_build/tasks/*.clj`, `src/auto_build/project/cfg_mgt.clj` | — |
| E-23 | Le README ne cite pas les tâches `copy`, `init`, `heph-info`, `clean` ni `examples`. « Update deps » renvoie à antq, que `bb.edn` lance directement, sans fonction d'auto-build. | `README.org` | — |
| E-24 | Dependabot ne lit pas `deps.edn` : une faille publiée sur une dépendance Clojure ne donne lieu à aucune alerte ni pull request de correction. Seule la mise à jour hebdomadaire la corrige, dans la semaine. | `.github/dependabot.yml` | REQ-MNT-007 |
| E-25 | La règle demande auto-build à jour avant chaque commit ; l'outillage le contrôle avant le push (`bb bp`) et en CI, pas au commit : un hook git n'est pas versionné. | `src/auto_build/tasks/maintenance.clj` | REQ-MNT-001 |

## Duplications

| Id | Constat | Source |
|----|---------|--------|
| D-02 | `extract-project` et `project-dir` sont définis deux fois. | `src/auto_build/tasks/copy.clj`, `src/auto_build/project/cfg_mgt.clj` |
| D-03 | `git-subdir-data` copie `git-data`, sans la vérification du dépôt git. `git-data` lance `git status` avant de vérifier que le répertoire existe. | `src/auto_build/project/cfg_mgt.clj` |
| D-04 | `aliases-in-shadow` est copié à l'identique dans les deux tâches ClojureScript, comme leur `cli-opts`. | `src/auto_build/tasks/cljs_node_test.clj`, `cljs_browser_test.clj` |
| D-05 | Trois constructions d'uberjar et deux surveillances shadow-cljs (`repl-fe`, `web/dev-repl`). | voir E-01 |
| D-07 | Les workflows GitHub et `.zprintrc` (« V1 - For all projects ») sont communs aux projets. Le commit `34bc8f4` a retiré ce marqueur du workflow de validation. | `.github/workflows/*.yml`, `.zprintrc` (partagés par la tâche `copy`) |
