(ns auto-build.os.colorized-text-test
  (:require
   [auto-build.os.colorized-text :as sut]
   [clojure.test                 :refer [deftest is]]))

(deftest cursor-moves-test
  (is (= "\u001b[3;5H" (sut/move-to 3 5)))
  (is (= "\u001b[2E" (sut/move-bol-down 2)))
  (is (= "\u001b[2F" (sut/move-bol-up 2)))
  (is (= "\u001b[7G" (sut/move-column 7))))
