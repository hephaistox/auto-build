(ns auto-build.tasks.deploy-test
  (:require
   [auto-build.tasks.deploy :as sut]
   [clojure.test            :refer [deftest is testing]]))

(deftest gh-run-list-cmd-test
  (is (= ["gh" "run" "list" "--branch" "main" "--workflow" "commit_validation.yml" "--limit" "1"]
         (sut/gh-run-list-cmd "main"))))

(deftest last-run-status-test
  (testing "The last run of the branch decides"
    (is (= {:run-id "123"
            :status :success}
           (sut/last-run-status
            "completed\tsuccess\tmsg\tCommit validation\tmain\tpush\t123\t1m\t2h")))
    (is (= :run-failed
           (:status (sut/last-run-status
                     "completed\tfailure\tmsg\tCommit validation\tmain\tpush\t123\t1m\t2h"))))
    (is (= :run-failed
           (:status (sut/last-run-status
                     "completed\tcancelled\tmsg\tCommit validation\tmain\tpush\t123\t1m\t2h"))))
    (is (= :wip
           (:status (sut/last-run-status
                     "in_progress\t\tmsg\tCommit validation\tmain\tpush\t123\t1m\t2h")))))
  (testing "No run on the branch"
    (is (= {:status :no-run} (sut/last-run-status nil)))
    (is (= {:status :no-run} (sut/last-run-status "")))))
