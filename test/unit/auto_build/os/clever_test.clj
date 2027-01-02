(ns auto-build.os.clever-test
  (:require
   [auto-build.os.clever :as sut]
   [clojure.test         :refer [deftest is testing]]))

(deftest app-test
  (testing "REQ-SHP-016 the application stopped is the one of the address, no other is guessed"
    (is (= "app_01234567-89ab-cdef-0123-456789abcdef"
           (sut/app "https://app-01234567-89ab-cdef-0123-456789abcdef.cleverapps.io")))
    (is (nil? (sut/app "https://la.example.org")))
    (is (nil? (sut/app "https://app-1.cleverapps.io")))))
