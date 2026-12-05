# auto-build — Écarts et questions

Issue #34. Liste préparée pour la relecture (issue #36). Base analysée : `main` au commit `1116cf9`, plus la branche `init-task`.

Conformément à l'issue, rien n'est corrigé ici : chaque point décrit l'existant et sa source. Quatre sections :

- **E** : écart constaté (anomalie, incohérence ou code mort) ;
- **D** : duplication, dont les candidats au socle commun ;
- **B** : différence entre branches ;
- **Q** : question à trancher.

## Écarts constatés

### Anomalies probables

| Id | Constat | Source | Exigence concernée |
|----|---------|--------|--------------------|
| E-01 | Aucun projet du monorepo n'appelle `tasks/frontend`, `tasks/uberjar`, `tasks/repl-fe`, `tasks/web/*`, `project/map`, `project/shadow/write-edn` ni le mode d'affichage actions. Le livrable uberjar existe en trois variantes divergentes (`-T:build compile-jar`, `-T:uberjar`, `-T<alias> :production-dir`). | `src/auto_build/tasks/frontend.clj`, `uberjar.clj`, `web/prod_build.clj` | REQ-LIV-001 à 005, REQ-DEV-003 à 005, REQ-AFF-006 (priorité `could`) |
| E-02 | Le lint passe deux fois chaque répertoire à clj-kondo : la commande concatène la liste transformée, puis la liste d'origine. | `src/auto_build/tasks/lint.clj:lint-cmd` | REQ-QUA-004 |
| E-03 | `repl-cljs` appelle `execute-if-success` avec ses arguments dans le désordre (commande à la place de la verbosité, titre à la place de la commande…) : la fonction ne peut pas marcher. | `src/auto_build/tasks/frontend.clj:repl-cljs` | — |
| E-04 | `project/shadow/write-edn` inverse les arguments `printers` et chemin de `edn-utils/write-edn`. | `src/auto_build/project/shadow.clj:write-edn` | — |
| E-05 | `kill` teste `still-running?` (la fonction, toujours vraie) au lieu de l'appeler. | `src/auto_build/os/cmd.clj:kill` | REQ-CMD-009 |
| E-06 | `move-bol-down`, `move-bol-up` et `move-column` écrivent `\0001b` au lieu de `\u001b`. `move-to` termine par `]` au lieu de `H`. | `src/auto_build/os/colorized_text.clj` | — |
| E-07 | La tâche `deploy` lit la **dernière** ligne de `gh run list`, c'est-à-dire l'exécution la plus ancienne de la liste. Cette liste n'est filtrée ni par branche ni par commit. | `src/auto_build/tasks/deploy.clj:deploy*` | REQ-PUB-005 (marquée UNCLEAR) |
| E-08 | Sans variable d'environnement, `web/prod-build/build` rend `nil` au lieu d'un code de sortie : `(exit nil)` échoue alors. La variante avec envoi affiche l'adresse du dépôt de production dans son message d'étape, alors que le code la cache « pour des raisons de sécurité ». | `src/auto_build/tasks/web/prod_build.clj:build`, `build-and-push` | REQ-LIV-004, REQ-NFR-007 |
| E-09 | Sous Linux, `cp -fr <tmp>/<version>/ <version>/` copie le répertoire *dans* le répertoire cible (`<version>/<version>`) ; sous macOS, il en copie le contenu. `index.html` est un lien symbolique vers un répertoire, et GitHub Pages ne le suivrait pas. | `src/auto_build/tasks/docs.clj:docs*` | REQ-DOC-004 |
| E-10 | Les deux fichiers de `test/auto_build/` (`project/deps_test.clj`, `tasks/deps_test.clj`) ne sont lancés par aucun alias : `:test-bb` ne lit que `test/src`. Les tests de `flatten-deps` et de `local-deps` ne tournent donc jamais, ni en local ni en CI. | `deps.edn:test-bb` | REQ-PRJ-001, REQ-PRJ-003 |
| E-11 | `formatter_test.clj` contient des assertions commentées (`#_`), dont une avec un chemin de poste (`/Users/anthonycaumond/.zprintrc`). | `test/src/auto_build/code/formatter_test.clj` | REQ-QUA-002, REQ-QUA-003 |

### Incohérences de comportement entre tâches

| Id | Constat | Source | Exigence concernée |
|----|---------|--------|--------------------|
| E-12 | Codes de sortie : une option inconnue rend 127 (« command not found »), une liste sans argument valide rend 128 (en bash : « invalid argument to exit »), une configuration illisible rend 3. | `src/auto_build/os/cli_opts.clj` | REQ-CLI-002, REQ-CLI-009, REQ-CLI-011 |
| E-13 | Sans tag ni message, `deploy` rend 0 (succès) et `docs` rend 128. | `src/auto_build/tasks/deploy.clj:deploy`, `docs.clj:docs` | REQ-PUB-001, REQ-DOC-001 |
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
| E-22 | `pom.xml` : `<name>automan-build</name>`, `<version>LATEST</version>`. | `pom.xml` | REQ-PUB-010 |
| E-23 | Le README ne cite pas les tâches `copy`, `init`, `heph-info`, `clean` ni `examples`. « Update deps » renvoie à antq, que `bb.edn` lance directement, sans fonction d'auto-build. « Build message for monorepo » ne correspond à aucun code identifié. | `README.org` | — |
| E-24 | Dependabot ne lit pas `deps.edn` : une faille publiée sur une dépendance Clojure ne donne lieu à aucune alerte ni pull request de correction. Seule la mise à jour hebdomadaire la corrige, dans la semaine. | `.github/dependabot.yml` | REQ-MNT-007 |
| E-25 | La règle demande auto-build à jour avant chaque commit ; l'outillage le contrôle avant le push (`bb bp`) et en CI, pas au commit : un hook git n'est pas versionné. | `src/auto_build/tasks/maintenance.clj` | REQ-MNT-001 |

## Duplications et candidats au socle

| Id | Constat | Source | Candidat au socle |
|----|---------|--------|-------------------|
| D-01 | `os/` et `echo/` existent aussi dans auto-core (`src/clj/auto_core/os`, `src/clj/auto_core/echo`, `src/cljc/auto_core/os/colorized_text.cljc`). Nombre de lignes différentes, une fois les noms d'espaces de noms alignés : `os/cmd` 127, `os/cli_opts` 61, `formatter` 23, `echo/headers` 17, `os/file` 10, `os/edn_utils` 6, `echo/base` 4, `echo/actions` 4, `os/filename` 0, `os/exit_codes` 0. | auto-core et auto-build | Oui : couche système et affichage. Question Q-01 |
| D-02 | `extract-project` et `project-dir` sont définis deux fois. | `src/auto_build/tasks/copy.clj`, `src/auto_build/project/cfg_mgt.clj` | — |
| D-03 | `git-subdir-data` copie `git-data`, sans la vérification du dépôt git. `git-data` lance `git status` avant de vérifier que le répertoire existe. | `src/auto_build/project/cfg_mgt.clj` | — |
| D-04 | `aliases-in-shadow` est copié à l'identique dans les deux tâches ClojureScript, comme leur `cli-opts`. | `src/auto_build/tasks/cljs_node_test.clj`, `cljs_browser_test.clj` | — |
| D-05 | Trois constructions d'uberjar et deux surveillances shadow-cljs (`repl-fe`, `web/dev-repl`). | voir E-01 | — |
| D-06 | Le `bb.edn` est presque identique d'un projet à l'autre : mêmes tâches, mêmes appels, paramètres différents. | `bb.edn` des projets | Oui : question Q-02 |
| D-07 | Les workflows GitHub et `.zprintrc` (« V1 - For all projects ») sont communs aux projets. Le commit `34bc8f4` a retiré ce marqueur du workflow de validation. | `.github/workflows/*.yml`, `.zprintrc` | Oui : déjà partagés par la tâche `copy` (DEC-014) |

## Différences entre branches et pins

| Id | Constat |
|----|---------|
| B-01 | `init-task` (352489c) = `main` (1116cf9), plus la tâche `examples` et son test. Le commit « init task » de `init-task` (d9d7285) porte le même changement que celui de `main` (1116cf9), sur la même base `cd0854a`. |
| B-02 | La branche locale `main` est en retard d'un commit (`cd0854a`) sur `origin/main` (`1116cf9`). |
| B-03 | Les projets épinglent des versions différentes d'auto-build : `cd0854a` pour auto-core, auto-js, auto-web et auto-sim (sans la tâche `init`) ; `352489c` (`init-task`) pour landing ; `:local/root` pour auto-opti, qui utilise `examples` et `init`. |
| B-04 | Une modification non commitée de `src/auto_build/project/deps.clj` (51 lignes ajoutées, sur `init-task`) ajoute la lecture et l'écriture du `bb.edn` pour le monorepo. Elle n'est pas couverte ici, faute d'être commitée. |
| B-05 | La branche `workflow-sans-historique` (34bc8f4, un commit sur `main`) retire l'historique des commentaires du workflow de validation. Elle est à réintégrer ou à supprimer à l'étape 4. |

## Questions pour la relecture

| Id | Question | Points liés |
|----|----------|-------------|
| Q-01 | Faut-il un socle commun pour `os/` et `echo/`, et lequel fait référence : auto-build ou auto-core ? auto-build ne peut pas dépendre d'auto-core sans inverser le graphe actuel. | D-01 |
| Q-02 | Les tâches doivent-elles rester des fonctions appelées depuis chaque `bb.edn` (contrainte « Tâches assemblées par chaque projet » du PRD), ou auto-build doit-il fournir des tâches prêtes à déclarer ? | D-06 |
| Q-03 | À quoi sert la publication Clojars, puisque les projets consomment auto-build par sha git ? Qui l'utilise ? Faut-il la garder ? | REQ-PRJ-003, REQ-PUB-010 |
| Q-04 | Les tâches de livraison web (`frontend`, `uberjar`, `web/*`, `repl-fe`) sont-elles encore voulues ? Si oui, laquelle des trois variantes garder ? Sinon, les supprimer ? | E-01, D-05 |
| Q-05 | Le mode d'affichage actions est-il encore voulu ? Aucune tâche ne l'utilise, et ses printers n'ont pas `title`. | REQ-AFF-006 |
| Q-06 | Quelle exécution GitHub Actions doit valider une publication : la dernière de la branche `main`, ou celle du commit tagué ? | E-07, REQ-PUB-005 |
| Q-07 | Quels codes de sortie pour une erreur d'usage : faut-il garder 127 et 128, ou rendre 2 partout ? | E-12, E-13 |
| Q-08 | La lecture des options au chargement des espaces de noms doit-elle être gardée ? Elle empêche de tester ou d'enchaîner une tâche avec d'autres options. Les tâches à liste (`clj-test`, `cljs-*-test`) analysent déjà leurs options à l'appel. | REQ-CLI-001 à REQ-CLI-004 |
| Q-09 | La tâche `examples` doit-elle rejoindre `main` en l'état ? | B-01, REQ-EXM-001 à REQ-EXM-006 |
| Q-10 | Que signifie « Build message for monorepo » dans le README ? | E-23 |
| Q-11 | Windows est-il hors périmètre de façon définitive ? | Contrainte « Linux et macOS » du PRD, REQ-NFR-006 |
| Q-12 | Où se trouve ADR-001, citée par ADR-002 ? Réponse : dans le wiki hephaistox (`design/adr.org`) ; reprise en contrainte « Code de domaine en cljc » du PRD. | Résolue |
