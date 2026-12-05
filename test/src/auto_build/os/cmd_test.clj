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

(deftest analyze-res-test
  (let [res (sut/analyze-res {:status :success}
                             {:normalln println
                              :errorln println}
                             "."
                             nil
                             ["echo" "main"]
                             nil
                             "Wrong branch"
                             :git-branch
                             (fn [{:keys [out-stream]}]
                               {:branch-name (first out-stream)
                                :status :success}))]
    (is (= :success (:status res)))
    (is (= "main" (get-in res [:git-branch :branch-name])) "What the analysis adds is kept")))

(deftest quote-arg-test
  (doseq [s ["Version 1.0" "l'aide \"citée\""]]
    (is (= [s] (:out-stream (sut/as-string ["printf" "%s" (sut/quote-arg s)] "."))) s)))
