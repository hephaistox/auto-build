(ns ^:long auto-build.tasks.ship-test
  (:require
   [auto-build.tasks.maintenance  :as maintenance]
   [auto-build.tasks.ship         :as sut]
   [auto-build.tasks.ship-helpers :refer [green project remote-branches remote-log run-of ship]]
   [auto-build.test-helpers       :as th]
   [babashka.fs                   :as fs]
   [clojure.test                  :refer [deftest is testing]]))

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
  (testing
    "REQ-SHP-002 with --keep, the commits stay as they are ; REQ-SHP-007 a library without version stops there"
    (let [dir (project ["A" "B"])
          {:keys [exit gh]} (ship dir {:kind :library} green "--keep")]
      (is (= 0 exit))
      (is (empty? gh))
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
    "REQ-SHP-003 a check failing on GitHub, whatever the project, main does not move, the branch stays to be repaired"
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
  (testing "REQ-SHP-004 the gaps are looked for during the fast tests, not after"
    (let
      [wait
       "sh -c 'i=0; until [ -f .git/checked ]; do i=$((i+1)); [ $i -lt 100 ] || exit 1; sleep 0.1; done'"
       dir (project ["A"] wait)]
      (is (= 0 (:exit (ship dir {:kind :tool} green "-m" "A")))))))
