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

(deftest pins-test
  (testing
    "REQ-SHP-013 the pins and the shared files are one commit after the work, on a main that moved ; REQ-SHP-014 tried out of the chantier"
    (let [dir (project [] "sh -c '[ \"$AUTO_BUILD_CHANTIER\" = off ]'")
          f (str (fs/path dir "bb.edn"))
          old "0000000000"
          new "1111111111"]
      (spit f
            (pr-str (-> (edn/read-string (slurp f))
                        (assoc :deps {'io.github.hephaistox/none {:git/sha old}})
                        (assoc-in [:tasks 'copy] '(spit "shared.txt" "s")))))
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
        (is (= "s" (slurp (str (fs/path dir "shared.txt")))))
        (is (empty? (th/git dir "status" "--porcelain")))))))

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
        (is (= #{"main" "la"} (remote-branches dir)))))
    (testing "REQ-SHP-011 a site stays on it until `bb prod`, which does the same"
      (let [dir (on-branch)
            path {:kind :site
                  :deploy "Deploy"}]
        (is (= 0 (:exit (ship dir path green "--keep"))))
        (is (= ["menu"] (th/git dir "branch" "--show-current")))
        (is (= 0 (:exit (run-task sut/promote dir path (conj green (run-of "Deploy" "success"))))))
        (is (= ["B" "A" "tasks" "init"] (remote-log dir "main")))
        (is (= ["main"] (th/git dir "branch" "--format=%(refname:short)")))
        (is (= #{"main" "la"} (remote-branches dir)))))))

(deftest site-test
  (let [path {:kind :site
              :deploy "Deploy"}
        dir (project ["A"])]
    (testing "REQ-SHP-011 a site is validated, then started on the computer, main untouched"
      (let [{:keys [exit printed]} (ship dir path green "-m" "Concert")]
        (is (= 0 exit))
        (is (= ["tasks" "init"] (remote-log dir "main")))
        (is (= #{"main" "la" "ship/concert"} (remote-branches dir)))
        (is (fs/exists? (fs/path dir ".git" "tried")))
        (is (th/printed? printed :normalln "bb prod"))))
    (testing "REQ-SHP-011 once agreed, main moves to the commit tried, and its branch is deleted"
      (is (= 0 (:exit (run-task sut/promote dir path (conj green (run-of "Deploy" "success"))))))
      (is (= ["Concert" "tasks" "init"] (remote-log dir "main")))
      (is (= #{"main" "la"} (remote-branches dir))))))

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
