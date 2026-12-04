# auto-build — Registre des décisions

Issue #34. Base analysée : `main` au commit `1116cf9`, plus la tâche `examples` de la branche `init-task`.

Deux origines :

- **Wiki** : décision écrite dans le wiki du projet (`adr.org`), reprise telle quelle.
- **Déduite** : décision implicite, repérée dans le code ou la configuration. Elle doit être confirmée, corrigée ou rejetée à la relecture (issue #36).

Chaque décision cite sa source et, quand il y en a, les exigences de `auto_build.sysreq` qui en découlent.

| Id | Décision | Origine | Statut |
|----|----------|---------|--------|
| ADR-002 | auto-build fournit la CI/CD des projets Hephaistox | Wiki | Acceptée |
| DEC-001 | Une bibliothèque de fonctions, appelées depuis le `bb.edn` de chaque projet | Déduite | À confirmer |
| DEC-002 | Babashka à l'exécution, code aussi chargeable en JVM | Déduite | À confirmer |
| DEC-003 | Tout le travail est délégué à des outils en ligne de commande | Déduite | À confirmer |
| DEC-004 | L'affichage est injecté dans chaque tâche (printers), en deux modes | Déduite | À confirmer |
| DEC-005 | Les étapes s'enchaînent par une map de résultat, sans exception | Déduite | À confirmer |
| DEC-006 | Une table de codes de sortie commune, calquée sur bash | Déduite | À confirmer |
| DEC-007 | Les options sont lues au chargement de l'espace de noms de la tâche | Déduite | À confirmer |
| DEC-008 | La sortie du processus est remplaçable, pour enchaîner les tâches | Déduite | À confirmer |
| DEC-009 | Les tâches à liste lisent leurs alias dans la configuration du projet | Déduite | À confirmer |
| DEC-010 | Format zprint, avec les règles du projet | Déduite | À confirmer |
| DEC-011 | Une version = un tag annoté sur `main`, publié sur Clojars par la CI | Déduite | À confirmer |
| DEC-012 | Documentation d'API versionnée sur la branche `gh-pages` | Déduite | À confirmer |
| DEC-013 | Dans le monorepo, auto-build est consommé par sha git, pas par Clojars | Déduite | À confirmer |
| DEC-014 | Les fichiers communs sont copiés depuis les dépôts frères, pas générés | Déduite | À confirmer |
| DEC-015 | Les sorties des commandes sont gardées en mémoire bornée | Déduite | À confirmer |
| DEC-016 | Les applications web sont livrées par git push vers l'hébergeur | Déduite | À confirmer |
| DEC-017 | Linux et macOS seulement | Déduite | À confirmer |
| DEC-018 | Les exemples de la documentation sont exécutés et vérifiés | Déduite (branche `init-task`) | À confirmer |

---

## ADR-002 — Auto-build provides Hephaistox project CICD

Reprise telle quelle du wiki (`adr.org`), en anglais d'origine.

- **Status** : Accepted
- **Context** : As a consequence of ADR-001, `auto-build` manages `build` and `CICD`.
- **Decision** : Build an `auto-build` project, used by all other projects.
- **Consequences** : `auto-build` project offers: repl, testing, linting, API detailed documentation (like codox), update dependancies, build jar and uberjar, deployment.
- **Alternative 1 — Templating** : creates project templates to build a new project with all cicd in it.
  - Advantage : simple to start with.
  - Disadvantage : makes more complicated, near impossible any future updates as code is copied in all templates and all their copies. Specificities of each project will always lead to be mixed-up.
- **Alternative 2 — Constraints on the projects**
  - Advantage : classical approach. When projects are compliant, the usage is plug and play.
  - Disadvantage : don't know how to make this, stay compatible with all future use cases, all technologies, without trying to make the CICD silver bullet.

Remarque : ADR-001 est citée mais n'est pas dans ce wiki. Elle serait dans le wiki `hephaistox` (lien « definitions » du README) : à vérifier.

---

## DEC-001 — Une bibliothèque de fonctions, appelées depuis le `bb.edn` de chaque projet

- **Constat** : auto-build ne déclare pas de tâches à installer. Chaque projet écrit ses propres `:task` dans son `bb.edn`, appelle `auto-build.tasks.<tâche>/<fonction>` avec ses paramètres (répertoires, alias, port, branche), puis passe le code rendu à `exit`.
- **Source** : `bb.edn` d'auto-core, auto-opti, auto-js, auto-web, auto-sim et landing ; `src/auto_build/tasks/*.clj`.
- **Raison déduite** : c'est l'application d'ADR-002, qui écarte les deux alternatives. Pas de gabarit copié (alternative 1) : chaque projet garde ses spécificités dans son `bb.edn`. Pas de contraintes imposées aux projets (alternative 2) : les paramètres sont explicites.
- **Conséquence** : le `bb.edn` de chaque projet est presque identique d'un projet à l'autre (duplication, voir les écarts).
- **Exigences** : REQ-CLI-001, REQ-CLI-010.

## DEC-002 — Babashka à l'exécution, code aussi chargeable en JVM

- **Constat** : les tâches tournent sous babashka. L'alias `:for-clj-repl` ajoute `babashka/fs` et `babashka/process` pour charger le même code dans un REPL Clojure.
- **Source** : `deps.edn` (`:for-clj-repl`) ; `bb.edn` (tâche `repl`, alias `[:for-clj-repl :test-unit :test-bb]`).
- **Raison déduite** : démarrage instantané en ligne de commande, et développement au REPL.
- **Exigences** : REQ-NFR-001.

## DEC-003 — Tout le travail est délégué à des outils en ligne de commande

- **Constat** : zprint, clj-kondo, fd, `clojure -M`/`-X`/`-T`, `npx shadow-cljs`, git, gh et npm sont lancés comme processus (`os/cmd`). Aucune de ces bibliothèques n'est appelée en Clojure.
- **Source** : `src/auto_build/os/cmd.clj:create-process` ; toutes les tâches.
- **Raison déduite** : rester léger sous babashka, et utiliser les mêmes outils et versions que le développeur en ligne de commande.
- **Conséquence** : auto-build dépend d'outils installés sur le poste (voir `stack-binding.yaml`, section `outils`), dont seule la CI fixe les versions.
- **Exigences** : REQ-CMD-003 à REQ-CMD-006, REQ-DEV-011.

## DEC-004 — L'affichage est injecté dans chaque tâche (printers), en deux modes

- **Constat** : chaque tâche reçoit une map de fonctions (`title`, `subtitle`, `normalln`, `errorln`, `uri-str`…). Deux jeux existent : `level1-header` (mode heading, utilisé par tous les projets) et `action-printers` (mode actions, utilisé par aucun).
- **Source** : `src/auto_build/echo.clj`, `src/auto_build/echo/headers.clj`, `src/auto_build/echo/actions.clj`.
- **Raison** : écrite dans le README : `heading` pour une suite de tâches en arbre, `actions` pour des actions longues dont les sorties s'entremêlent.
- **Exigences** : REQ-AFF-001 à REQ-AFF-006.

## DEC-005 — Les étapes s'enchaînent par une map de résultat, sans exception

- **Constat** : une tâche enchaîne `execute-if-success`, `analyze-if-success` et `execute-whateverstatus` sur une map `{:status …}` enrichie à chaque étape. Une étape en échec fait sauter les suivantes. `status-to-exit-code` convertit le résultat final en code de sortie.
- **Source** : `src/auto_build/os/cmd.clj`.
- **Raison déduite** : un enchaînement lisible avec `->`, et un résultat complet, toujours inspectable, même en cas d'échec.
- **Exigences** : REQ-CMD-001, REQ-CMD-002, REQ-CLI-010.

## DEC-006 — Une table de codes de sortie commune, calquée sur bash

- **Source** : `src/auto_build/os/exit_codes.clj` (docstrings « according to Bash documentation »).
- **Raison** : écrite dans le code, « clear and consistent return codes ».
- **Réserve** : l'usage de certains codes s'éloigne de leur sens bash (voir les écarts E-12).
- **Exigences** : REQ-CLI-011.

## DEC-007 — Les options sont lues au chargement de l'espace de noms de la tâche

- **Constat** : la plupart des tâches calculent `cli-opts`, `verbose`, `tag` et `message` dans des `def` qui lisent `*command-line-args*`.
- **Source** : `src/auto_build/tasks/deploy.clj`, `docs.clj`, `clean.clj`, `lint.clj`, `formatting.clj`…
- **Raison déduite** : une tâche correspond à un lancement de bb, donc à une seule ligne de commande.
- **Conséquence** : ces tâches ne peuvent pas être appelées deux fois avec des options différentes dans le même processus, ni testées avec d'autres options. Les tâches à liste (`clj-test`, `cljs-*-test`) font exception et analysent leurs options à l'appel.
- **Exigences** : REQ-CLI-001 à REQ-CLI-004.

## DEC-008 — La sortie du processus est remplaçable, pour enchaîner les tâches

- **Source** : `src/auto_build/os/exiting.clj` (`^:dynamic exit`) ; `bb.edn:bp`, qui la redéfinit pour enchaîner format, lint, deps et clj-test.
- **Exigences** : REQ-CLI-013, REQ-QUA-010.

## DEC-009 — Les tâches à liste lisent leurs alias dans la configuration du projet

- **Constat** : l'argument retenu doit être demandé, prévu par la tâche dans le `bb.edn`, et défini dans `deps.edn` (alias Clojure) ou dans `shadow-cljs.edn` (build de cible `:node-test` ou `:browser-test`).
- **Source** : `src/auto_build/os/cli_opts.clj:parse-argument-list` ; `src/auto_build/tasks/clj_test.clj`, `cljs_node_test.clj`, `cljs_browser_test.clj`.
- **Exigences** : REQ-CLI-006 à REQ-CLI-009, REQ-QUA-009.

## DEC-010 — Format zprint, avec les règles du projet

- **Constat** : `~/.zprintrc` doit contenir `:search-config? true`, pour que zprint lise le `.zprintrc` du projet. Ce fichier est commun aux projets (« V1 - For all projects ») et partagé par la tâche `copy`. La CI vérifie que le code poussé est déjà formaté.
- **Source** : `src/auto_build/code/formatter.clj:formatter-setup` ; `.zprintrc` ; `.github/workflows/commit_validation.yml`.
- **Exigences** : REQ-QUA-001 à REQ-QUA-003, REQ-NFR-003.

## DEC-011 — Une version = un tag annoté sur `main`, publié sur Clojars par la CI

- **Constat** : la tâche `deploy` refuse de taguer hors de la branche cible (`main` dans le `bb.edn`), sur un dépôt sale, sur une branche non poussée ou non validée par la CI. Elle pousse ensuite le tag. Le workflow `deploy_clojar.yml` publie sur chaque tag, avec les secrets de l'organisation.
- **Source** : `src/auto_build/tasks/deploy.clj` ; `.github/workflows/deploy_clojar.yml`.
- **Raison** : écrite dans le workflow. bb décide où et quand taguer ; la publication doit avoir lieu quelle que soit la branche du tag.
- **Exigences** : REQ-PUB-001 à REQ-PUB-010.

## DEC-012 — Documentation d'API versionnée sur la branche `gh-pages`

- **Constat** : codox génère la documentation dans un répertoire temporaire. La branche `gh-pages` en garde un répertoire par version, et `index.html` pointe sur la dernière.
- **Source** : `src/auto_build/tasks/docs.clj`.
- **Exigences** : REQ-DOC-001 à REQ-DOC-005.

## DEC-013 — Dans le monorepo, auto-build est consommé par sha git, pas par Clojars

- **Constat** : les projets déclarent `com.github.hephaistox/auto-build {:git/sha …}` dans leur `bb.edn`, alors que Clojars publie `org.clojars.hephaistox/auto-build`. Les tâches `local` et `latest` du monorepo basculent ce sha vers `:local/root` et inversement.
- **Source** : `bb.edn` des projets ; `pom.xml` ; `CLAUDE.md` du monorepo.
- **Raison déduite** : pas d'attente de publication entre deux dépôts du monorepo.
- **Question** : à quoi sert alors la publication Clojars ? Voir les écarts, Q-03.
- **Exigences** : REQ-PRJ-003.

## DEC-014 — Les fichiers communs sont copiés depuis les dépôts frères, pas générés

- **Constat** : la tâche `copy` lit un edn (`ext_src.edn` dans auto-core) et copie les fichiers listés depuis `../<projet>`, en supposant ces dépôts frères déjà au bon commit.
- **Source** : `src/auto_build/tasks/copy.clj` (docstring) ; `bb.edn` d'auto-core et auto-opti.
- **Raison déduite** : partager quelques fichiers sans gabarit. ADR-002 écarte l'alternative 1 pour le code, pas pour ces fichiers.
- **Exigences** : REQ-DEV-007 à REQ-DEV-009.

## DEC-015 — Les sorties des commandes sont gardées en mémoire bornée

- **Constat** : une file de taille fixe garde au plus 100 lignes par flux pour une étape, et 1000 pour une lecture de résultat. Un flux vide est relu toutes les 10 ms.
- **Source** : `src/auto_build/data/fixed_size_queue.clj` ; `src/auto_build/os/cmd.clj`.
- **Exigences** : REQ-NFR-004, REQ-NFR-005.

## DEC-016 — Les applications web sont livrées par git push vers l'hébergeur

- **Constat** : l'uberjar est commité dans un dépôt git neuf, sur la branche `master`, puis poussé en force vers le distant `clever` (hébergeur, déduit : Clever Cloud). Dans `web/prod-build`, l'adresse vient d'une variable d'environnement « pour des raisons de sécurité ».
- **Source** : `src/auto_build/tasks/frontend.clj`, `uberjar.clj`, `web/prod_build.clj`.
- **Réserve** : aucun projet du monorepo n'appelle ces tâches (voir les écarts, E-01).
- **Exigences** : REQ-LIV-001 à REQ-LIV-005, REQ-NFR-007.

## DEC-017 — Linux et macOS seulement

- **Source** : `.github/workflows/commit_validation.yml`, qui ne lance que `ubuntu-latest`. Les raisons (Windows retiré, « There is a path issue » ; macOS retiré « to save github costs ») étaient en commentaire jusqu'au commit `34bc8f4`, qui les a retirées : elles restent dans l'historique git. Appels à `rm`, `cp`, `ln`, `fd`.
- **Exigences** : REQ-NFR-006.

## DEC-018 — Les exemples de la documentation sont exécutés et vérifiés

- **Constat** : chaque bloc Clojure d'un fichier `.org` est exécuté, et sa sortie est comparée au `#+RESULTS:` qui le suit. Une ligne contenant `...` sert de joker. Le projet fournit la liste des fichiers et la commande d'exécution.
- **Source** : branche `init-task`, `src/auto_build/tasks/examples.clj` ; utilisée par auto-opti (`bb.edn`, tâche `examples`, appelée par `bp`).
- **Exigences** : REQ-EXM-001 à REQ-EXM-006.
