(ns auto-build.tasks.repo-state-test
  (:require
   [auto-build.tasks.repo-state :as sut]
   [clojure.test                :refer [deftest is testing]]))

(def clean
  {:status []
   :stashes []
   :unpushed []
   :local-branches ["main" "gh-pages"]
   :remote-branches ["main" "gh-pages"]
   :issues []
   :labels [{"name" "bug"} {"name" "bloquant"}]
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
  (testing
    "REQ-MNT-024 a branch written by the chain is not a work in progress on origin, it is one locally"
    (is (= [["local branch" "measures"]]
           (sut/findings (-> clean
                             (update :local-branches conj "measures")
                             (update :remote-branches conj "measures"))
                         ["main" "gh-pages"]))))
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

(deftest waiting-issues-test
  (let [issue (fn [number day & labels]
                {"number" number
                 "title" "T"
                 "labels" (for [l labels] {"name" l})
                 "updatedAt" (str day "T10:00:00Z")})
        facts (assoc clean
                     :issues
                     [(issue 1 "2026-12-20" "en attente" "socle")
                      (issue 2 "2026-12-10" "en attente")
                      (issue 3 "2026-12-01" "en attente" "bloquant")
                      (issue 4 "2026-12-01")])]
    (testing "REQ-MNT-024 the issues waiting are told apart, the oldest first"
      (is (= ["#2 T, last activity on 2026-12-10" "#1 T, last activity on 2026-12-20"]
             (sut/waiting-issues facts))))
    (testing "REQ-MNT-024 a blocking issue is never waiting"
      (is (= [["open issue" "#3 T"] ["open issue" "#4 T"]]
             (sut/findings facts ["main" "gh-pages"])))
      (is (= [["open issue" "#3 T"]]
             (sut/version-findings (select-keys facts [:remote-branches :issues :labels :prs :runs])
                                   ["main" "gh-pages"]))))))

(deftest version-findings-test
  (let [remote (select-keys clean [:remote-branches :issues :labels :prs :runs])
        kept ["main" "gh-pages"]]
    (testing
      "REQ-PUB-011 a clean remote repository gives a version, whatever its publication runs and the vulnerabilities published since"
      (is (empty? (sut/version-findings remote kept)))
      (doseq [workflow ["Release" "Vulnerabilities"]
              run [{"status" "in_progress"}
                   {"status" "completed"
                    "conclusion" "failure"}]]
        (is (empty? (sut/version-findings
                     (update remote
                             :runs
                             conj
                             (assoc run "workflowName" workflow "createdAt" "2026-12-22T11:00:00Z"))
                     kept)))))
    (testing "REQ-PUB-011 what is left in progress on GitHub is told"
      (is (= [["remote branch" "feature"] ["open issue" "#3 Bug"]]
             (sut/version-findings (-> remote
                                       (update :remote-branches conj "feature")
                                       (assoc :issues
                                              [{"number" 3
                                                "title" "Bug"
                                                "labels" [{"name" "bug"} {"name" "bloquant"}]}]))
                                   kept))))
    (testing "REQ-PUB-011 an open issue without the blocking label does not keep a version back"
      (is (empty? (sut/version-findings (assoc remote
                                               :issues
                                               [{"number" 4
                                                 "title" "Idea"
                                                 "labels" []}
                                                {"number" 5
                                                 "title" "Later"
                                                 "labels" [{"name" "enhancement"}]}])
                                        kept))))
    (testing
      "REQ-PUB-011 without the blocking label in the repository, no issue could keep a version back"
      (is (= [["missing label" "bloquant"]]
             (sut/version-findings (assoc remote :labels [{"name" "bug"}]) kept))))
    (testing "REQ-PUB-011 a fact that can't be read is not taken as clean"
      (doseq [k [:remote-branches :issues :labels :prs :runs]]
        (is (= ["not readable on GitHub"]
               (map first (sut/version-findings (assoc remote k nil) kept)))
            k)))))

(deftest followers-test
  (testing "REQ-SHP-023 the workflows started after another one, read in their files"
    (is
     (=
      {"Documentation" #{"Commit validation"}
       "Merge" #{"A" "B c"}}
      (sut/followers
       ["name: Documentation\non:\n  workflow_run:\n    workflows: [Commit validation]\n    types: [completed]\n"
        "name: 'Merge'\non:\n  workflow_run:\n    workflows:\n      - A\n      - \"B c\"\n    types: [completed]\n"
        "name: Links\non:\n  push:\n    branches: [main]\n"])))
    (is (contains? (get (sut/read-followers ".") "Documentation") "Commit validation"))))

(deftest version-progress-test
  (let [run (fn [workflow status conclusion created updated & [branch]]
              {"workflowName" workflow
               "status" status
               "conclusion" conclusion
               "createdAt" (str "2026-12-31T" created "Z")
               "updatedAt" (str "2026-12-31T" updated "Z")
               "headBranch" (or branch "main")})
        validated (run "Commit validation" "completed" "success" "10:00:00" "10:03:00")
        documented (run "Documentation" "completed" "success" "09:00:00" "09:01:00")
        progress (fn [now & runs]
                   (sut/version-progress
                    (assoc (select-keys clean [:remote-branches :issues :labels :prs]) :runs runs)
                    ["main" "gh-pages"]
                    {"Documentation" #{"Commit validation"}}
                    "main"
                    (java.time.Instant/parse (str "2026-12-31T" now "Z"))))]
    (testing "REQ-SHP-023 a workflow about to follow the one just over is waited for, not for ever"
      (is (= ["Documentation"] (:running (progress "10:03:10" validated documented))))
      (is (= ["Documentation"] (:running (progress "10:03:10" validated))))
      (is (empty? (:running (progress "10:05:10" validated documented)))))
    (testing "REQ-SHP-023 once it has started, its own run counts"
      (let [now "10:03:10"
            again #(run "Documentation" %1 %2 "10:03:05" "10:03:09")]
        (is (= ["Documentation"] (:running (progress now validated (again "in_progress" nil)))))
        (is (= {:running []
                :refused []}
               (progress now validated (again "completed" "success"))))
        (is (= [["workflow not green" "Documentation failure"]]
               (:refused (progress now validated (again "completed" "failure")))))))
    (testing "REQ-SHP-023 a validation on a work branch is followed by nothing"
      (is (empty? (:running
                   (progress "10:03:10" (assoc validated "headBranch" "ship/m") documented)))))
    (testing "REQ-PUB-011 a version running and the vulnerabilities looked for are not waited for"
      (is (= {:running []
              :refused []}
             (progress "12:00:00"
                       (run "Release" "in_progress" nil "11:00:00" "11:00:00")
                       (run "Vulnerabilities" "in_progress" nil "11:00:00" "11:00:00")))))))
