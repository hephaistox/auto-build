(ns auto-build.data.fixed-size-queue-test
  (:require
   [auto-build.data.fixed-size-queue :as sut]
   [clojure.test                     :refer [deftest is]]))

(deftest enqueue-test
  (is (= [:b :c] (sut/content (reduce sut/enqueue (sut/init 2) [:a :b :c])))
      "The oldest values are dropped")
  (is (= [:a :b] (sut/content (reduce sut/enqueue (sut/init 3) [:a :b])))
      "The values are kept in order")
  (is (= [] (sut/content (sut/enqueue (sut/init 0) :a))) "A queue of size 0 keeps nothing")
  (is (= :b (sut/peek (reduce sut/enqueue (sut/init 2) [:a :b :c])))
      "Peek returns the oldest value"))
