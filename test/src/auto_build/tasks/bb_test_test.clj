(ns auto-build.tasks.bb-test-test
  (:require
   [auto-build.tasks.bb-test :as sut]
   [babashka.fs              :as fs]
   [clojure.test             :refer [deftest is testing]]))

(deftest test-namespaces-test
  (testing "REQ-QUA-012 the namespaces of the test files of a directory, to run under babashka"
    (let [dir (fs/create-temp-dir)]
      (fs/create-dirs (fs/path dir "my" "lib"))
      (spit (str (fs/path dir "my" "lib" "a_b_test.clj")) "")
      (spit (str (fs/path dir "my" "helper.clj")) "")
      (is (= ['my.lib.a-b-test] (sut/test-namespaces dir))))))
