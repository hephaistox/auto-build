(ns auto-build.os.cmd-test
  (:require
   [auto-build.os.cmd :as sut]
   [clojure.test      :refer [deftest is testing]]))

(deftest kill-test
  (testing "A running process is killed"
    (let [process (sut/muted-non-blocking ["sleep" "30"] ".")
          out (atom [])
          killed (sut/kill process #(swap! out conj %))]
      (is (:killed? killed))
      (is (= ["process `sleep 30` is killed"] @out))
      (Thread/sleep 200)
      (is (not (sut/still-running? killed)))))
  (testing "A finished process is returned as is"
    (let [process (sut/muted ["true"] ".")] (is (= process (sut/kill process nil))))))
