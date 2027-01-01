(ns ^:long auto-build.tasks.ship-branches-test
  "The paths of `bb la` and `bb prod` on a real git, each once: what they decide is in `ship-test` and
  `ship-version-test`."
  (:require
   [auto-build.tasks.maintenance  :as maintenance]
   [auto-build.tasks.ship         :as sut]
   [auto-build.tasks.ship-helpers :refer [commit-on-remote!
                                          green
                                          project
                                          remote-branches
                                          remote-log
                                          run-of
                                          run-task
                                          ship]]
   [auto-build.test-helpers       :as th]
   [babashka.fs                   :as fs]
   [clojure.edn                   :as edn]
   [clojure.string                :as str]
   [clojure.test                  :refer [deftest is testing]]))

(deftest delivery-test
  (testing
    "REQ-SHP-001 REQ-SHP-002 the work is one commit, put on top of a main that moved, validated on a branch, then on main"
    (let
      [wait
       "sh -c 'i=0; until [ -f .git/checked ]; do i=$((i+1)); [ $i -lt 100 ] || exit 1; sleep 0.1; done'"
       dir (project ["wip 1" "wip 2"] wait)]
      (commit-on-remote! dir "main" "other")
      (let [{:keys [exit printed]} (ship dir {:kind :tool} green "-m" "Fonction A")]
        (is (= 0 exit) @printed)
        (is (= ["Fonction A" "other" "tasks" "init"] (remote-log dir "main")))
        (is (fs/exists? (fs/path dir "other")) "The work of the other developer is kept")
        (is (= #{"main" "la"} (remote-branches dir))
            "The branch is deleted once main has the commit")
        (testing
          "REQ-SHP-004 the gaps with the socle are looked for during the fast tests, which wait for them here"
          (is (th/printed? printed :normalln "Gap: REQ-A-1")))))))

(deftest stale-proposals-test
  (let [dir (project ["wip"])
        remote (th/remote-of dir)
        failure [(run-of sut/validation "failure")]]
    (is (= 1 (:exit (ship dir {:kind :tool} failure "-m" "Fonction A"))))
    (is (contains? (remote-branches dir) "ship/fonction-a"))
    ;; the work of someone else, and one that is on main already
    (commit-on-remote! dir "main" "other")
    (th/git remote "update-ref" "refs/heads/ship/arrived" "main")
    (th/git remote "update-ref" "refs/heads/ship/theirs" "main")
    (commit-on-remote! dir "ship/theirs" "theirs")
    (spit (str (fs/path dir "fix")) "f")
    (th/git dir "add" "-A")
    (th/git dir "commit" "-q" "-m" "fix")
    (testing
      "REQ-SHP-026 delivered under another name, the work takes away the branch of the delivery that failed, and no other"
      (let [{:keys [exit printed]} (ship dir {:kind :tool} green "-m" "Fonction A corrigée")]
        (is (= 0 exit) @printed)
        (is (= #{"main" "la" "ship/theirs"} (remote-branches dir)))
        (is (th/printed? printed :normalln "ship/fonction-a"))))))

(deftest pins-test
  (testing
    "REQ-SHP-013 the pins are one commit after the work, on a main that moved ; REQ-SHP-014 tried out of the chantier"
    (let [dir (project [] "sh -c '[ \"$AUTO_BUILD_CHANTIER\" = off ]'")
          f (str (fs/path dir "bb.edn"))
          old "0000000000"
          new "1111111111"]
      (spit f
            (pr-str (-> (edn/read-string (slurp f))
                        (assoc :deps {'io.github.hephaistox/none {:git/sha old}}))))
      ;; bb would fetch the dependency before any task: the pin is only read here
      (let [content (slurp f)]
        (fs/create-dirs (fs/path dir "outils"))
        (spit (str (fs/path dir "outils" "bb.edn")) content)
        (spit f (pr-str (dissoc (edn/read-string content) :deps))))
      (th/git dir "add" "-A")
      (th/git dir "commit" "-q" "-m" "Fonction A")
      (commit-on-remote! dir "main" "other")
      (let [{:keys [exit printed]} (with-redefs [maintenance/latest-sha (constantly new)
                                                 maintenance/pins-in-delivery (constantly [])]
                                     (ship dir {:kind :tool} green "--keep" "--pins"))]
        (is (= 0 exit) @printed)
        (is (= ["Épinglages : none 1111111" "Fonction A" "other" "tasks" "init"]
               (remote-log dir "main")))
        (is (empty? (th/git dir "status" "--porcelain")))))))

(defn- consumer
  "A project taking the library `lib-core`, beside it, and a file of it, the library having a commit since, `:new`: `{:dir
  :new}`. Its fast tests are the command `bp`; by default they fail: they must not be run."
  [& [bp]]
  (let [root (th/temp-dir)
        lib (str (fs/path root "lib_core"))
        dir (str (fs/path root "app"))
        commit! (fn [d files]
                  (doseq [[f s] files] (spit (str (fs/path d f)) s))
                  (th/git d "add" "-A")
                  (th/git d "commit" "-q" "-m" "Fichiers")
                  (first (th/git d "rev-parse" "HEAD")))]
    (fs/copy-tree (th/git-repo) lib)
    (fs/copy-tree (project [] (or bp "false")) dir)
    (let [old (commit! lib {"shared.txt" "old"})
          new (commit! lib {"shared.txt" "new"})]
      (commit! dir
               {"deps.edn" (str ";; its library\n"
                                (pr-str {:deps {'com.github.hephaistox/lib-core {:git/sha old}}}))
                "ext_src.edn" (pr-str {'com.github.hephaistox/lib-core {:files ["shared.txt"]}})
                "shared.txt" "old"})
      (th/git dir "push" "-q" "origin" "main" "main:la")
      {:dir dir
       :new new})))

(deftest shared-files-test
  (testing
    "REQ-SHP-013 the shared files come from the commit pinned, with the library beside or not"
    (doseq [beside [:absent :changed]]
      (let [{:keys [dir new]} (consumer "true")
            lib (str (fs/path (fs/parent dir) "lib_core"))
            remote (str (fs/path (th/temp-dir) "remote"))]
        (fs/copy-tree lib remote)
        (if (= :absent beside)
          (fs/delete-tree lib)
          (spit (str (fs/path lib "shared.txt")) "not committed"))
        (spit (str (fs/path dir "work")) "w")
        (th/git dir "add" "-A")
        (th/git dir "commit" "-q" "-m" "Fonction A")
        (let [{:keys [exit printed]} (with-redefs [maintenance/latest-sha (constantly new)
                                                   maintenance/dep-url (constantly remote)
                                                   maintenance/pins-in-delivery (constantly [])]
                                       (ship dir {:kind :tool} green "--keep" "--pins"))]
          (is (= 0 exit) @printed)
          (is (= "new" (slurp (str (fs/path dir "shared.txt")))) beside)
          (is (= (str "Épinglages : lib-core " (subs new 0 7)) (first (remote-log dir "main"))))
          (is (empty? (th/git dir "status" "--porcelain")))
          (is (= (= :changed beside) (fs/exists? lib)) "nothing is written beside the project"))))))

(defn- local-state
  "What `--pins-only` must leave as it is in `dir`: files, current branch, local branches, working copies."
  [dir]
  [(th/git dir "status" "--porcelain" "--branch" "--untracked-files=all")
   (th/git dir "diff")
   (th/git dir "for-each-ref" "--format=%(refname) %(objectname)" "refs/heads")
   (count (th/git dir "worktree" "list"))])

(defn- pins-only
  [{:keys [dir new]} path runs & args]
  (with-redefs [maintenance/latest-sha (constantly new)
                maintenance/pins-in-delivery (constantly [])
                maintenance/pins-off-main (constantly [])]
    (apply ship dir path runs "--pins-only" args)))

(deftest pins-only-test
  (let [{:keys [dir new]
         :as app}
        (consumer)]
    ;; a work in progress: a branch, a commit not delivered, a change and a new file
    (spit (str (fs/path dir "work.txt")) "w")
    (th/git dir "add" "-A")
    (th/git dir "commit" "-q" "-m" "Travail pas livré")
    (th/git dir "switch" "-q" "-c" "essai")
    (spit (str (fs/path dir "deps.edn")) "{}")
    (spit (str (fs/path dir "new.txt")) "n")
    (let [before (local-state dir)
          told (str (fs/path (th/temp-dir) "told"))]
      (testing "REQ-SHP-018 --dry-run shows the commit, and pushes nothing"
        (let [{:keys [exit printed]} (pins-only app {:kind :tool} green "--dry-run")]
          (is (= 0 exit) @printed)
          (is (th/printed? printed :normalln "Épinglages : lib-core"))
          (is (= ["tasks" "init"] (rest (remote-log dir "main"))))
          (is (= #{"main" "la"} (remote-branches dir)))))
      (testing "REQ-SHP-018 a check of GitHub that fails leaves main as it is"
        (let [{:keys [exit]} (pins-only app {:kind :tool} [(run-of sut/validation "failure")])]
          (is (= 1 exit))
          (is (= ["Fichiers" "tasks" "init"] (remote-log dir "main"))))
        ;; its copy is kept to look into it
        (is (= 2 (count (th/git dir "worktree" "list"))))
        (let [w (second (re-find #"^(\S+)" (second (th/git dir "worktree" "list"))))]
          (th/git dir "worktree" "remove" "--force" w)))
      (testing
        "REQ-SHP-018 one commit, the pins and the shared files, on what is published: neither the work here nor a test here"
        (let [{:keys [exit printed]} (pins-only app
                                                {:kind :tool}
                                                green
                                                "--pin" (str "com.github.hephaistox/lib-core=" new)
                                                "--pushed" told)]
          (is (= 0 exit) @printed)
          (is (= [(str "Épinglages : lib-core " (subs new 0 7)) "Fichiers" "tasks" "init"]
                 (remote-log dir "main")))
          (is (= [(str ";; its library")
                  (pr-str {:deps {'com.github.hephaistox/lib-core {:git/sha new}}})]
                 (th/git dir "show" "origin/main:deps.edn"))
              "Only the sha changes")
          (is (= ["new"] (th/git dir "show" "origin/main:shared.txt")))
          (is (= (slurp told) (first (th/git dir "rev-parse" "origin/main"))))
          (is (= #{"main" "la"} (remote-branches dir)))))
      (testing "REQ-SHP-018 up to date, nothing is pushed nor told"
        (fs/delete told)
        (let [{:keys [exit printed]} (pins-only app {:kind :tool} green "--pushed" told)]
          (is (= 0 exit) @printed)
          (is (th/printed? printed :normalln "Already up to date"))
          (is (not (fs/exists? told)))))
      (testing "REQ-SHP-018 an application: a pull request, then la"
        (let [{:keys [exit printed gh]} (pins-only app {:kind :application} green)]
          (is (= 0 exit) @printed)
          (is (some #(= ["pr" "create"] (take 2 %)) gh))
          (is (= 1 (count (filter #(str/starts-with? % "Épinglages") (remote-log dir "la")))))))
      (testing "REQ-SHP-018 the files, the branches and the work in progress are untouched"
        (is (= before (local-state dir)))))
    (testing "REQ-SHP-018 --branch: main itself brings its commits, unless it diverged"
      (let [{:keys [exit printed]} (pins-only app {:kind :tool} green "--branch" "main")]
        (is (= 1 exit))
        (is (th/printed? printed :errorln "has diverged"))))))

(deftest pins-only-branch-test
  (let [{:keys [dir]
         :as app}
        (consumer)
        adapt! (fn [file content]
                 (th/git dir "switch" "-q" "adapt")
                 (spit (str (fs/path dir file)) content)
                 (th/git dir "add" "-A")
                 (th/git dir "commit" "-q" "-m" "Adaptation")
                 (th/git dir "switch" "-q" "main"))]
    (th/git dir "branch" "adapt")
    (adapt! "adapted.txt" "yes")
    (testing "REQ-SHP-019 a branch that does not exist is told"
      (is (= 1 (:exit (pins-only app {:kind :tool} green "--branch" "absente")))))
    (testing "REQ-SHP-019 the adaptation goes with the pins, on a main that moved"
      (commit-on-remote! dir "main" "other")
      (let [{:keys [exit printed]} (pins-only app {:kind :tool} green "--branch" "adapt")]
        (is (= 0 exit) @printed)
        (is (= ["Adaptation" "other" "Fichiers"] (take 3 (rest (remote-log dir "main")))))))
    (testing "REQ-SHP-019 a branch in conflict is not pushed"
      (commit-on-remote! dir "main" "clash")
      (adapt! "clash" "another content")
      (let [{:keys [exit printed]} (pins-only app {:kind :tool} green "--branch" "adapt")]
        (is (= 1 exit))
        (is (th/printed? printed :errorln "does not rebase"))
        (is (= "clash" (first (remote-log dir "main"))))))))

(deftest pins-only-site-test
  (let [path {:kind :site
              :deploy "Deploy"}
        {:keys [dir new]
         :as app}
        (consumer)
        f (str (fs/path dir "bb.edn"))
        tried (str (fs/path (th/temp-dir) "tried"))]
    (spit f
          (pr-str (assoc-in (edn/read-string (slurp f))
                   [:tasks 'local]
                   (list 'shell "cp" "deps.edn" tried))))
    (th/git dir "commit" "-q" "-am" "local")
    (th/git dir "push" "-q" "origin" "main" "main:la")
    (testing "REQ-SHP-021 a site GitHub refuses is not tried, and does not arrive on la"
      (is (= 1 (:exit (pins-only app path [(run-of sut/validation "failure")]))))
      (is (not (fs/exists? tried)))
      (is (= "local" (first (remote-log dir "la")))))
    (testing
      "REQ-SHP-021 on la as an application, it is started here with the last versions, main untouched"
      (let [{:keys [exit printed gh]} (pins-only app path green)]
        (is (= 0 exit) @printed)
        (is (some #(= ["pr" "create"] (take 2 %)) gh))
        (is (str/includes? (slurp tried) new))
        (is (str/starts-with? (first (remote-log dir "la")) "Épinglages"))
        (is (= "local" (first (remote-log dir "main"))))
        (is (= #{"main" "la"} (remote-branches dir)) "no branch waits for bb prod")
        (is (th/printed? printed :normalln "bb prod"))))))

(deftest pins-only-untried-site-test
  (testing "REQ-SHP-021 one that can't be started here fails, and tells how to try it"
    (let [{:keys [dir]
           :as app}
          (consumer)
          f (str (fs/path dir "bb.edn"))]
      (spit f (pr-str (assoc-in (edn/read-string (slurp f)) [:tasks 'local] '(shell "false"))))
      (th/git dir "commit" "-q" "-am" "local")
      (th/git dir "push" "-q" "origin" "main" "main:la")
      (let [{:keys [exit printed]} (pins-only app {:kind :site} green)]
        (is (= 1 exit))
        (is (th/printed? printed :errorln "try it by `bb local`"))))))

(deftest pins-only-check-test
  (testing "REQ-SHP-020 with --check, the tests run here before the push, which waits for them"
    (doseq [[command exit-expected] [["false" 1] ["true" 0]]]
      (let [{:keys [dir]
             :as app}
            (consumer)
            f (str (fs/path dir "bb.edn"))]
        (spit f (pr-str (assoc-in (edn/read-string (slurp f)) [:tasks 'gha] (list 'shell command))))
        (th/git dir "commit" "-q" "-am" "gha")
        (th/git dir "push" "-q" "origin" "main")
        (let [{:keys [exit printed]} (pins-only app {:kind :tool} green "--check")]
          (is (= exit-expected exit) @printed)
          (is (= (if (= 0 exit-expected) 5 4) (count (remote-log dir "main")))))))))

(deftest branches-test
  (testing "REQ-SHP-006 an application: a pull request, then la, never main"
    (let [dir (project [])]
      (th/git dir "switch" "-q" "-c" "ecran" "origin/la")
      (spit (str (fs/path dir "a.txt")) "a")
      (th/git dir "add" "-A")
      (th/git dir "commit" "-q" "-m" "wip")
      (th/git dir "push" "-q" "origin" "ecran")
      (let [{:keys [exit gh]} (ship dir {:kind :application} green "-m" "Écran")]
        (is (= 0 exit))
        (is (some #(= ["pr" "create" "--head" "ship/ecran" "--base" "la"] (take 6 %)) gh))
        (is (= ["Écran" "tasks" "init"] (remote-log dir "la")))
        (is (= ["tasks" "init"] (remote-log dir "main")))
        (is (= ["la"] (th/git dir "branch" "--show-current")))
        (testing "REQ-SHP-003 the branch of the work and the one proposing it are deleted"
          (is (= #{"main" "la"} (remote-branches dir))))))))

(deftest chantier-branch-test
  (let [on-branch (fn []
                    (let [dir (project [])]
                      (th/git dir "switch" "-q" "-c" "menu")
                      (doseq [m ["A" "B"]]
                        (spit (str (fs/path dir (str m ".txt"))) m)
                        (th/git dir "add" "-A")
                        (th/git dir "commit" "-q" "-m" m))
                      dir))]
    (testing
      "REQ-SHP-003 from the branch of a chantier, its commits kept, the project comes back on its main, the branch deleted"
      (let [dir (on-branch)]
        (is (= 0 (:exit (ship dir {:kind :tool} green "--keep"))))
        (is (= ["B" "A" "tasks" "init"] (remote-log dir "main")))
        (is (= ["main"] (th/git dir "branch" "--format=%(refname:short)")))
        (is (= (th/git dir "rev-parse" "main") (th/git dir "rev-parse" "origin/main")))
        (is (= #{"main" "la"} (remote-branches dir)))))))

(deftest site-test
  (let [path {:kind :site
              :deploy "Deploy"}
        dir (project [])]
    (th/git dir "switch" "-q" "-c" "la" "origin/la")
    (spit (str (fs/path dir "a.txt")) "a")
    (th/git dir "add" "-A")
    (th/git dir "commit" "-q" "-m" "wip")
    (testing
      "REQ-SHP-011 a site goes on la as an application, then is started on the computer, main untouched"
      (let [{:keys [exit printed gh]} (ship dir path green "-m" "Concert")]
        (is (= 0 exit) @printed)
        (is (some #(= ["pr" "create" "--head" "ship/concert" "--base" "la"] (take 6 %)) gh))
        (is (= ["Concert" "tasks" "init"] (remote-log dir "la")))
        (is (= ["tasks" "init"] (remote-log dir "main")))
        (is (= #{"main" "la"} (remote-branches dir)))
        (is (fs/exists? (fs/path dir ".git" "tried")))
        (is (th/printed? printed :normalln "bb prod"))))
    (testing
      "REQ-SHP-011 run again with nothing to deliver, it is started again: its trial may have failed"
      (fs/delete (fs/path dir ".git" "tried"))
      (is (= 0 (:exit (ship dir path green "--keep"))))
      (is (fs/exists? (fs/path dir ".git" "tried"))))
    (testing "REQ-SHP-011 one that could not be tried fails, and how to try it is told"
      (spit (str (fs/path dir "bb.edn"))
            (pr-str {:tasks {'bp '(shell "true")
                             'local '(shell "false")}}))
      (th/git dir "commit" "-q" "-am" "broken")
      (let [{:keys [exit printed]} (ship dir path green "--keep")]
        (is (= 1 exit))
        (is (th/printed? printed :errorln "try it by `bb local`"))))))

(deftest secret-test
  (testing
    "REQ-SHP-009 REQ-NFR-007 a secret is found in what git says of the commits, its file told"
    (let [dir (th/git-repo)
          [base] (th/git dir "rev-parse" "HEAD")
          token (str "ghp_" (str/join (repeat 36 "a")))]
      (spit (str (fs/path dir "conf.edn")) (pr-str {:token token}))
      (th/git dir "add" "-A")
      (th/git dir "commit" "-q" "-m" "conf")
      (is (thrown-with-msg? clojure.lang.ExceptionInfo
                            #"GitHub token in conf.edn"
                            (sut/refuse-secrets! dir base "HEAD")))
      (is (nil? (sut/refuse-secrets! dir "HEAD" "HEAD"))))))

(deftest refused-push-test
  (testing "REQ-SHP-010 a push refused while the branch did not move ends at once, with the answer"
    (let [dir (project ["A"])
          hook (str (fs/path (th/remote-of dir) "hooks" "update"))]
      (fs/create-dirs (fs/parent hook))
      (spit
       hook
       "#!/bin/sh\n[ \"$1\" != refs/heads/main ] || { echo 'not allowed here' >&2; exit 1; }\n")
      (fs/set-posix-file-permissions hook "rwxr-xr-x")
      (let [{:keys [exit printed]} (ship dir {:kind :tool} green "-m" "A")]
        (is (= 1 exit))
        (is (th/printed? printed :errorln "not allowed here"))
        (is (not (th/printed? printed :normalln "moved meanwhile")))
        (is (contains? (remote-branches dir) "ship/a"))))))

(deftest tag-test
  (let [dir (th/git-repo true)
        remote (th/remote-of dir)
        [tried] (th/git dir "rev-parse" "HEAD")
        promote #(:exit (run-task sut/promote dir {:kind :tool} green "1.0.0"))]
    ;; its checks ran on the branch that proposed it
    (th/git remote "update-ref" "refs/heads/ship/tried" tried)
    (commit-on-remote! dir "main" "next")
    (testing "REQ-SHP-005 a tag that GitHub refuses does not stay on the computer"
      (let [hook (fs/path remote "hooks" "pre-receive")]
        (fs/create-dirs (fs/parent hook))
        (spit (str hook) "#!/bin/sh\nexit 1\n")
        (fs/set-posix-file-permissions hook "rwxr-xr-x")
        (is (= 1 (promote)))
        (is (empty? (th/git dir "tag" "-l")))
        (fs/delete hook)))
    (testing "REQ-SHP-005 the tag of a tool is put on the commit tried, though main went further"
      (is (= 0 (promote)))
      (is (= [tried] (th/git remote "rev-parse" "1.0.0^{commit}")))
      (is (= ["Version 1.0.0"] (th/git dir "tag" "-l" "--format=%(contents:subject)" "1.0.0"))))))
