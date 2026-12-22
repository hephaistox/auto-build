(ns auto-build.tasks.tidy-test
  (:require
   [auto-build.tasks.tidy :as sut]
   [clojure.test          :refer [deftest is testing]]))

(def clean
  {:status []
   :stashes []
   :unpushed []
   :local-branches ["main" "gh-pages"]
   :remote-branches ["main" "gh-pages"]
   :issues []
   :prs []
   :runs [{"workflowName" "Commit validation"
           "status" "completed"
           "conclusion" "failure"
           "createdAt" "2026-12-21T10:00:00Z"}
          {"workflowName" "Commit validation"
           "status" "completed"
           "conclusion" "success"
           "createdAt" "2026-12-22T10:00:00Z"}
          {"workflowName" "Dependabot merge"
           "status" "completed"
           "conclusion" "skipped"
           "createdAt" "2026-12-22T10:00:00Z"}]})

(deftest findings-test
  (testing
    "REQ-MNT-024 a repository whose last runs are green and with only the branches of the project is clean"
    (is (empty? (sut/findings clean ["main" "gh-pages"]))))
  (testing "REQ-MNT-024 everything left in progress is told"
    (is
     (= [["uncommitted change" "bb.edn"]
         ["untracked file" "notes.md"]
         ["stash" "stash@{0}: WIP"]
         ["unpushed commit" "abc Fix"]
         ["local branch" "old"]
         ["remote branch" "feature"]
         ["open issue" "#3 Bug"]
         ["open pull request" "#4 Fix"]
         ["workflow not green" "Commit validation failure"]
         ["workflow not green" "Release in_progress"]]
        (sut/findings (-> clean
                          (assoc :status [" M bb.edn" "?? notes.md"]
                                 :stashes ["stash@{0}: WIP"]
                                 :unpushed ["abc Fix"]
                                 :issues [{"number" 3
                                           "title" "Bug"}]
                                 :prs [{"number" 4
                                        "title" "Fix"}])
                          (update :local-branches conj "old")
                          (update :remote-branches conj "feature")
                          (update :runs
                                  conj
                                  {"workflowName" "Commit validation"
                                   "status" "completed"
                                   "conclusion" "failure"
                                   "createdAt" "2026-12-22T11:00:00Z"}
                                  {"workflowName" "Release"
                                   "status" "in_progress"
                                   "createdAt" "2026-12-22T11:00:00Z"}))
                      ["main" "gh-pages"])))))

(deftest refused-for-consumers?-test
  (testing
    "REQ-MNT-024 a release refused only because of its consumers is told from the other failures"
    (is
     (sut/refused-for-consumers?
      "x\tNot published: o/a does not pin it on its main\nx\tNot published: o/b has not validated its la"))
    (is
     (not
      (sut/refused-for-consumers?
       "Not published: o/a does not pin it on its main\nNot published: the commit is not the one of a candidate")))
    (is (not (sut/refused-for-consumers? "Fail to push tag 1.0.0")))
    (is (not (sut/refused-for-consumers? nil)))))

(deftest report-test
  (let [pending {:sha "8dc8df599aea"
                 :refusals ["o/a does not pin it on its main"]}]
    (testing
      "REQ-MNT-024 a clean project is told ok, without a word on consumers when no release waits"
      (is (= [:ok] (map first (sut/report [] nil)))))
    (testing
      "REQ-MNT-024 a clean project whose consumers are not up to date is told ok, the consumers named"
      (let [[project & consumers] (sut/report [] pending)]
        (is (= :ok (first project)))
        (is (= [[:error "Consumers not up to date:" "the release waits for them to pin 8dc8df5"]
                [:error "  -" "o/a does not pin it on its main"]]
               consumers))))
    (testing "REQ-MNT-024 what is left in the project is told besides the consumers"
      (is (= [:error "stash:" "s"] (first (sut/report [["stash" "s"]] pending)))))
    (testing "REQ-MNT-024 once the consumers are up to date, the release is to run again"
      (is (= "Release to run again:"
             (second (last (sut/report [] (assoc pending :refusals [])))))))))
