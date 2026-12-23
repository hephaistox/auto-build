(ns auto-build.tasks.gha-test
  (:require
   [auto-build.tasks.gha    :as sut]
   [auto-build.test-helpers :as th]
   [babashka.fs             :as fs]
   [clojure.test            :refer [deftest is testing]]))

(deftest gha-test
  (let [dir (th/git-repo)
        run (fn [cmds opts]
              (let [printed (atom [])]
                [(sut/gha (th/recording-printers printed) dir cmds opts) printed]))]
    (testing "REQ-QUA-013 each check is run, until the first one that fails"
      (is (= 0 (first (run ["true" "true"] {:format "true"}))))
      (let [[res printed] (run ["true" "false" "touch after"] {})]
        (is (= 1 res))
        (is (th/printed? printed :errorln "Failed: false"))
        (is (not (fs/exists? (fs/path dir "after"))))))
    (testing "REQ-QUA-013 a code the formatting rewrites is refused"
      (let [[res printed] (run ["touch after"] {:format "cp .git/HEAD README.md"})]
        (is (= 1 res))
        (is (th/printed? printed :errorln "The code is not formatted"))
        (is (not (fs/exists? (fs/path dir "after"))))))
    (testing "REQ-QUA-013 a change not committed yet, already formatted, is accepted"
      (is (= 0 (first (run ["true"] {:format "true"})))))))
