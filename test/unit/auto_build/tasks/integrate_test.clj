(ns auto-build.tasks.integrate-test
  (:require
   [auto-build.tasks.integrate :as sut]
   [auto-build.test-helpers    :as th]
   [babashka.process           :as p]
   [clojure.test               :refer [deftest is testing]]))

(deftest integrate-test
  (testing "REQ-SOC-002 the script run is the one of the version of auto-build being run"
    (is (= (slurp ".github/scripts/integrate.sh") (slurp (sut/script))))
    (let [called (atom nil)]
      (with-redefs [p/shell (fn [_ & args] (reset! called args) {:exit 3})]
        (is (= 3 (sut/integrate (th/recording-printers (atom [])) "27")))
        (is (= ["bash" (sut/script) "27"] @called)))))
  (testing "REQ-SOC-002 without a pull request, nothing is run"
    (is (= 2 (sut/integrate (th/recording-printers (atom [])) nil)))
    (is (= 2 (sut/integrate (th/recording-printers (atom [])) "x; y")))))
