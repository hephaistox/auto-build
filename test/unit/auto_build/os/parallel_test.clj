(ns auto-build.os.parallel-test
  (:require
   [auto-build.os.parallel :as sut]
   [clojure.test           :refer [deftest is testing]]))

(deftest in-parallel-test
  (testing "The results are in the order asked, `nil`, `false` and twice the same included"
    (is (= [[3] [nil] [1] [false] [3]]
           (sut/in-parallel 3 (fn [x] (when (= 3 x) (Thread/sleep 20)) [x]) [3 nil 1 false 3])))
    (is (= [] (sut/in-parallel 3 identity []))))
  (testing "Several run at once, never more than asked"
    (let [now (atom 0)
          most (atom 0)]
      (sut/in-parallel 2
                       (fn [_] (swap! most max (swap! now inc)) (Thread/sleep 30) (swap! now dec))
                       (range 6))
      (is (= 2 @most))))
  (testing "The exception is the one thrown, and what is not started stays so"
    (let [started (atom 0)]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo
                            #"no answer"
                            (sut/in-parallel
                             1
                             (fn [_] (swap! started inc) (throw (ex-info "no answer" {})))
                             (range 5))))
      (is (= 1 @started)))))
