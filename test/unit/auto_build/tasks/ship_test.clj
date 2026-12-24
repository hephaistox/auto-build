(ns ^:long auto-build.tasks.ship-test
  (:require
   [auto-build.tasks.deploy      :as build-deploy]
   [auto-build.tasks.maintenance :as maintenance]
   [auto-build.tasks.ship        :as sut]
   [auto-build.test-helpers      :as th]
   [babashka.fs                  :as fs]
   [cheshire.core                :as json]
   [clojure.string               :as str]
   [clojure.test                 :refer [deftest is testing]]))

(defn- run-of
  [workflow conclusion]
  {:workflowName workflow
   :status (if conclusion "completed" "in_progress")
   :conclusion conclusion
   :url "http://run"
   :createdAt "2026-12-23T10:00:00Z"})

(def green [(run-of sut/validation "success")])

(defn- project
  "A repository whose fast tests are the command `bp`, with a branch la, and the work commits `messages`."
  ([messages] (project messages "true"))
  ([messages bp]
   (let [dir (th/git-repo true)]
     (spit (str (fs/path dir "bb.edn"))
           (pr-str {:tasks {'bp (list 'shell bp)
                            'deps-check (list 'println "Gap: REQ-A-1")}}))
     (th/git dir "add" "-A")
     (th/git dir "commit" "-q" "-m" "tasks")
     (th/git dir "push" "-q" "origin" "main" "main:la")
     (doseq [[i m] (map-indexed vector messages)]
       (spit (str (fs/path dir (str "f" i ".txt"))) m)
       (th/git dir "add" "-A")
       (th/git dir "commit" "-q" "-m" m))
     dir)))

(defn- runs-on-branches
  "The `runs`, once for each remote branch of `dir` on the commit the `gh` command `args` asks for."
  [dir args runs]
  (let [sha (second (drop-while #(not= "--commit" %) args))]
    (for [l (th/git dir "ls-remote" "--heads" "origin")
          :let [[_ head branch] (re-matches #"(\S+)\s+refs/heads/(.+)" l)]
          :when (= sha head)
          run runs]
      (assoc run :headBranch branch))))

(defn- ship
  "Delivers `dir` along `path`, GitHub answering the `runs` and recording the other `gh` commands. Returns
  `{:exit :printed :gh}`."
  [dir path runs & cli-args]
  (let [printed (atom [])
        gh (atom [])
        sh sut/sh]
    (with-redefs [sut/pause-ms 0
                  sut/sh (fn [d & [cmd & args :as all]]
                           (if (= "gh" cmd)
                             (do (when-not (= ["run" "list"] (take 2 args))
                                   (swap! gh conj (vec args)))
                                 {:ok? true
                                  :out (if (= "run" (first args))
                                         (json/generate-string (runs-on-branches d args runs))
                                         "")
                                  :err ""})
                             (apply sh d all)))]
      (binding [*command-line-args* cli-args]
        {:exit (sut/ship (th/recording-printers printed) dir path)
         :printed printed
         :gh @gh}))))

(defn- remote-log
  [dir branch]
  (th/git dir "fetch" "-q" "origin")
  (th/git dir "log" "--format=%s" (str "origin/" branch)))

(defn- remote-branches
  [dir]
  (set (map #(str/replace % #".*refs/heads/" "") (th/git dir "ls-remote" "--heads" "origin"))))

(deftest branch-name-test
  (is (= "ship/ecran-d-accueil-refait" (sut/branch-name "Écran d'accueil : refait\n\nsuite"))))

(deftest message-with-authors-test
  (testing "REQ-SHP-002 the co-authors of the gathered commits are kept, once"
    (is (= "M\n\nCo-Authored-By: A <a@x>"
           (sut/message-with-authors "M"
                                     ["1\n\nCo-Authored-By: A <a@x>"
                                      "2\n\nCo-Authored-By: A <a@x>"])))
    (is (= "M" (sut/message-with-authors "M" ["1"])))))

(deftest checks-state-test
  (testing "REQ-SHP-003 the last run of each check decides"
    (is (= {:failed []
            :pending ["B"]
            :missing ["C"]}
           (sut/checks-state ["A" "B" "C"]
                             [(assoc (run-of "A" "failure") :createdAt "2026-12-22T10:00:00Z")
                              (run-of "A" "success")
                              (run-of "B" nil)])))
    (is (= ["A"]
           (map :workflowName (:failed (sut/checks-state ["A"] [(run-of "A" "cancelled")]))))))
  (testing
    "REQ-SHP-003 the run of the pull request decides over the one its push started, even the later one"
    (is (= ["A"]
           (map :workflowName
                (:failed (sut/checks-state ["A"]
                                           [(assoc (run-of "A" "failure") :event "pull_request")
                                            (assoc (run-of "A" "success")
                                                   :event "push"
                                                   :createdAt "2026-12-23T10:00:05Z")])))))))

(deftest proposal-branch-test
  (testing "REQ-SHP-003 the branch proposing the work says where it goes"
    (is (= "ship/ecran" (sut/proposal-branch "ecran" "la" "Écran" false)))
    (is (= "ship/ecran" (sut/proposal-branch "ship/ecran" "la" "Écran" false)))
    (is (= "ship/a-b" (sut/proposal-branch "la" "la" "A b" false))))
  (testing "REQ-SHP-003 a branch that has a pull request already keeps its name"
    (is (= "ecran" (sut/proposal-branch "ecran" "la" "Écran" true)))))

(deftest next-candidate-test
  (testing "REQ-SHP-005 a new candidate follows the former ones of its version"
    (is (= "1.2.3-rc.1" (sut/next-candidate "1.2.3" ["1.2.2-rc.4" "1.2.2"])))
    (is (= "1.2.3-rc.11" (sut/next-candidate "1.2.3" ["1.2.3-rc.2" "1.2.3-rc.10"])))))

(deftest ship-test
  (testing
    "REQ-SHP-001 REQ-SHP-002 a tool: the work is one commit, validated on a branch, then on main"
    (let [dir (project ["wip 1" "wip 2"])
          {:keys [exit printed]} (ship dir {:kind :tool} green "-m" "Fonction A")]
      (is (= 0 exit) @printed)
      (is (= ["Fonction A" "tasks" "init"] (remote-log dir "main")))
      (is (= #{"main" "la"} (remote-branches dir)) "The branch is deleted once main has the commit")
      (testing "REQ-SHP-004 the gaps with the socle are told before the push"
        (is (th/printed? printed :normalln "Gap: REQ-A-1")))))
  (testing "REQ-SHP-002 with --keep, the commits stay as they are"
    (let [dir (project ["A" "B"])]
      (is (= 0 (:exit (ship dir {:kind :library} green "--keep"))))
      (is (= ["B" "A" "tasks" "init"] (remote-log dir "main")))))
  (testing "REQ-SHP-001 the fast tests failing, nothing is pushed"
    (let [dir (project ["A"] "false")
          {:keys [exit]} (ship dir {:kind :library} green "-m" "A")]
      (is (= 1 exit))
      (is (= ["tasks" "init"] (remote-log dir "main")))))
  (testing "REQ-SHP-001 changes not committed are not delivered"
    (let [dir (project ["A"])]
      (spit (str (fs/path dir "README.md")) "changed")
      (is (= 1 (:exit (ship dir {:kind :library} green "-m" "A"))))
      (is (= ["tasks" "init"] (remote-log dir "main")))))
  (testing
    "REQ-SHP-003 a check failing on GitHub, main does not move, the branch stays to be repaired"
    (let [dir (project ["A"])
          {:keys [exit printed]}
          (ship dir {:kind :tool} [(run-of sut/validation "failure")] "-m" "A")]
      (is (= 1 exit))
      (is (th/printed? printed :errorln "GitHub refuses"))
      (is (= ["tasks" "init"] (remote-log dir "main")))
      (is (contains? (remote-branches dir) "ship/a"))))
  (testing "REQ-SHP-003 a dependency not on its main yet, main does not move, the branch stays"
    (let [dir (project ["A"])
          {:keys [exit printed]} (with-redefs [maintenance/pins-in-delivery (constantly ['o/lib])]
                                   (ship dir {:kind :library} green "-m" "A"))]
      (is (= 1 exit))
      (is (th/printed? printed :errorln "not on their main yet: o/lib"))
      (is (= ["tasks" "init"] (remote-log dir "main")))
      (is (contains? (remote-branches dir) "ship/a"))))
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
          (is (= #{"main" "la"} (remote-branches dir)))))))
  (testing "REQ-SHP-003 a remote branch holding other commits than the work delivered stays"
    (let [dir (project [])]
      (th/git dir "switch" "-q" "-c" "ecran" "origin/la")
      (th/git dir "commit" "-q" "--allow-empty" "-m" "of another")
      (th/git dir "push" "-q" "origin" "ecran")
      (th/git dir "reset" "-q" "--hard" "origin/la")
      (spit (str (fs/path dir "a.txt")) "a")
      (th/git dir "add" "-A")
      (th/git dir "commit" "-q" "-m" "wip")
      (is (= 0 (:exit (ship dir {:kind :tool} green "-m" "Écran"))))
      (is (= #{"main" "la" "ecran"} (remote-branches dir)))))
  (testing "REQ-SHP-001 the work is put on top of a branch that moved"
    (let [dir (project ["A"])
          other (str (fs/path (th/temp-dir) "other"))]
      (th/git "." "clone" "-q" (th/remote-of dir) other)
      (th/git other
              "-c"
              "user.name=o" "-c"
              "user.email=o@x" "commit"
              "-q" "--allow-empty"
              "-m" "other")
      (th/git other "push" "-q" "origin" "main")
      (is (= 0 (:exit (ship dir {:kind :tool} green "-m" "A"))))
      (is (= ["A" "other" "tasks" "init"] (remote-log dir "main")))))
  (testing "REQ-SHP-003 a library failing its checks stays on its branch, as any other project"
    (let [dir (project ["A"])]
      (is (= 1 (:exit (ship dir {:kind :library} [(run-of sut/validation "failure")] "-m" "A"))))
      (is (= ["tasks" "init"] (remote-log dir "main")))
      (is (contains? (remote-branches dir) "ship/a"))))
  (testing "REQ-SHP-007 a library without version stops once main has the validated commit"
    (let [dir (project ["A"])
          {:keys [exit gh]} (ship dir {:kind :library} green "-m" "A")]
      (is (= 0 exit))
      (is (empty? gh))
      (is (= ["A" "tasks" "init"] (remote-log dir "main")))))
  (testing "A wrong use ends with 2"
    (doseq [[kind args] {:tool ["1.2.3" "-m" "M"]
                         :library []
                         :site ["--unknown"]}]
      (is (= 2 (:exit (apply ship "." {:kind kind} [] args)))))))

(deftest secret-test
  (testing
    "REQ-SHP-009 a secret in the commits stops the delivery before any push, and is not printed"
    (doseq [kind [:library :tool]
            :let [dir (project ["A"])
                  token (str "ghp_" (str/join (repeat 36 "a")))]]
      (spit (str (fs/path dir "conf.edn")) (pr-str {:token token}))
      (th/git dir "add" "-A")
      (th/git dir "commit" "-q" "-m" "conf")
      (let [{:keys [exit printed]} (ship dir {:kind kind} green "-m" "A")]
        (is (= 1 exit))
        (is (th/printed? printed :errorln "GitHub token in conf.edn"))
        (is (not (str/includes? (pr-str @printed) token)))
        (is (= ["tasks" "init"] (remote-log dir "main")))
        (is (= #{"main" "la"} (remote-branches dir)))))))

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

(deftest release-test
  (testing "A version has its form and its message"
    (doseq [args [["1.2"] ["1.2.3"] ["1.2.3-beta" "-m" "M"] []]]
      (binding [*command-line-args* args]
        (is (= 2 (sut/release (th/recording-printers (atom [])) ".")) args)))))

(defn- library-version
  "Runs `claude-ship 1.0.0` on a library already on main, `candidate?` telling whether it has a candidate, GitHub giving
  the `progresses` of its trial, one a reading. Returns the exit code, what was done and what was printed."
  [candidate? progresses & args]
  (let [dir (project [])
        done (atom [])
        printed (atom [])
        progresses (atom progresses)]
    (when candidate? (th/git dir "tag" "1.0.0-rc.1") (th/git dir "push" "-q" "origin" "1.0.0-rc.1"))
    (with-redefs [sut/monorepo-of (constantly "monorepo")
                  sut/release! (fn [_ _ tag _] (swap! done conj tag))
                  sut/run-bb (fn [_ & args] (swap! done conj (first args)) true)
                  sut/consumer-dir (fn [_ repo] repo)
                  build-deploy/consumer-state (constantly {:repo "o/app"
                                                           :pins #{}
                                                           :validation :success})
                  build-deploy/consumer-refusals (constantly [])
                  build-deploy/read-trial-progress (fn [_ _]
                                                     (let [[p & more] @progresses]
                                                       (reset! progresses more)
                                                       p))]
      (binding [*command-line-args* (concat ["1.0.0" "-m" "M"] args)]
        [(sut/ship (th/recording-printers printed)
                   dir
                   {:kind :library
                    :release {:consumers ["o/app"]
                              :coordinate "o/lib"}})
         @done
         printed]))))

(def ^:private untried
  {:untried ["o/app does not pin it on its la"]
   :to-promote []})

(def ^:private tried
  {:untried []
   :to-promote ["o/app"]})

(deftest library-version-test
  (testing "REQ-SHP-007 the candidate, its propagation, then the agreement is asked"
    (let [[exit done printed] (library-version false [untried tried])]
      (is (= [0 ["1.0.0-rc.1" "claude-propagate"]] [exit done]))
      (is (th/printed? printed :normalln "puts in production o/app"))))
  (testing "REQ-SHP-007 once agreed, the applications in production, then the final version"
    (is (= [0 ["claude-promote" "1.0.0"]] (take 2 (library-version true [tried] "--agreed")))))
  (testing "REQ-SHP-007 an agreement given before the trial does not count"
    (is (= [0 ["1.0.0-rc.1" "claude-propagate"]]
           (take 2 (library-version false [untried tried] "--agreed"))))
    (is (= [0 ["claude-propagate"]] (take 2 (library-version true [untried tried] "--agreed")))))
  (testing "REQ-SHP-007 a consumer the propagation does not reach is named"
    (let [[exit done printed] (library-version true [untried untried])]
      (is (= [1 ["claude-propagate"]] [exit done]))
      (is (th/printed? printed :errorln "Not tried everywhere yet")))))

(deftest consumer-dir-test
  (testing "REQ-SHP-007 an application is found by its name, its remote being the one waited for"
    (let [monorepo (th/temp-dir)
          dir (str (fs/path monorepo "my_app"))]
      (fs/create-dirs dir)
      (th/git dir "init" "-q")
      (th/git dir "remote" "add" "origin" "git@github.com:o/my-app.git")
      (is (= dir (sut/consumer-dir monorepo "o/my-app")))
      (is (nil? (sut/consumer-dir monorepo "other/my-app")))
      (is (nil? (sut/consumer-dir monorepo "o/absent"))))))

(deftest promote-again-test
  (testing "REQ-SHP-008 a commit on main whose deployment failed is deployed again, and followed"
    (doseq [kind [:site :application]]
      (let [dir (project [])
            conclusion (atom "failure")
            gh (atom [])
            sh sut/sh
            promote #(with-redefs [sut/pause-ms 0
                                   sut/sh (fn [d & [cmd & args :as all]]
                                            (if (= "gh" cmd)
                                              (do (when (= "rerun" (second args))
                                                    (swap! gh conj (vec args))
                                                    (reset! conclusion "success"))
                                                  {:ok? true
                                                   :out (json/generate-string
                                                         [(assoc (run-of "Deploy" @conclusion)
                                                                 :databaseId
                                                                 7)])
                                                   :err ""})
                                              (apply sh d all)))]
                       (sut/promote! (th/recording-printers (atom []))
                                     dir
                                     {:kind kind
                                      :checks [sut/validation]
                                      :deploy "Deploy"}))]
        (promote)
        (is (= [["run" "rerun" "7"]] @gh) kind)
        (testing "a deployment that succeeded is left as it is"
          (promote)
          (is (= 1 (count @gh)) kind))))))
