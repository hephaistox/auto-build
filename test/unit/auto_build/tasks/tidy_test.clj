(ns auto-build.tasks.tidy-test
  (:require
   [auto-build.tasks.repo-state     :as repo-state]
   [auto-build.tasks.socle-registry :as socle-registry]
   [auto-build.tasks.spec-choices   :as spec-choices]
   [auto-build.tasks.tidy           :as sut]
   [auto-build.test-helpers         :as th]
   [clojure.test                    :refer [deftest is testing]]))

(deftest refused-for-consumers?-test
  (testing
    "REQ-MNT-024 a release refused only because of its consumers is told from the other failures"
    (is
     (sut/refused-for-consumers?
      "x\tNot published: o/a does not pin it on its main\nx\tNot published: o/b has not validated its la"))
    (is
     (not
      (sut/refused-for-consumers?
       "Not published: o/a does not pin it on its main\nNot published: blocked in the repository, open issue: #3 Bug")))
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

(deftest tidy-socle-test
  (let [run (fn [socle-findings choices-findings]
              (let [printed (atom [])]
                (with-redefs [repo-state/facts (constantly {})
                              socle-registry/findings (constantly socle-findings)
                              spec-choices/findings (constantly choices-findings)]
                  [(sut/tidy (th/recording-printers printed) "." "main" []) printed])))]
    (testing "REQ-MNT-024 a clean repository conforming to the socle is told ok"
      (let [[code printed] (run [] [])]
        (is (= 0 code))
        (is (th/printed? printed :normalln "conforming to the socle"))))
    (testing "REQ-MNT-024 a clean repository not conforming to the socle fails, the reason told"
      (let [[code printed] (run [["socle requirement to classify" "REQ-DPT-1 « Vérifié »"]] [])]
        (is (= 1 code))
        (is (th/printed? printed :errorln "socle requirement to classify: REQ-DPT-1 « Vérifié »"))))
    (testing "REQ-MNT-034 a clean repository with a choice not agreed fails, the choice told"
      (let [[code printed] (run [] [["choice of the project refused" "« C »: plus court"]])]
        (is (= 1 code))
        (is (th/printed? printed :errorln "choice of the project refused: « C »: plus court"))))))
