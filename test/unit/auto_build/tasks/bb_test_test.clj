(ns auto-build.tasks.bb-test-test
  (:require
   [auto-build.tasks.bb-test :as sut]
   [auto-build.test-helpers  :as th]
   [babashka.fs              :as fs]
   [clojure.test             :refer [deftest is testing]]))

(defn- write!
  [dir files]
  (doseq [[f content] files]
    (fs/create-dirs (fs/parent (fs/path dir f)))
    (spit (str (fs/path dir f)) content))
  dir)

(deftest test-namespaces-test
  (testing "REQ-QUA-012 the namespaces of the test files of a directory, to run under babashka"
    (let [dir (write! (th/temp-dir)
                      {"my/lib/a_b_test.clj" ""
                       "my/helper.clj" ""})]
      (is (= ['my.lib.a-b-test] (sut/test-namespaces dir))))))

(deftest bb-test-test
  (let [test-file
        (fn [ns-form res]
          (str "(ns " ns-form " (:require [clojure.test :as t])) (t/deftest x (t/is " res "))"))
        dir (write! (th/temp-dir)
                    {"src/a.clj" "(ns a)"
                     "test/quick_test.clj" (test-file "quick-test" "true")
                     "test/slow_test.clj" (test-file "^:long slow-test" "true")})
        run (fn [& [opts]]
              (let [printed (atom [])]
                [(sut/bb-test (th/recording-printers printed)
                              dir
                              (merge {:source-dirs ["src"]
                                      :test-dirs ["test"]}
                                     opts))
                 printed]))]
    (testing "REQ-QUA-012 REQ-QUA-014 every test is run, and counted, but the long ones, named"
      (let [[exit printed] (run)]
        (is (= 0 exit))
        (is (th/printed? printed :normalln "`bb test-long`: slow-test"))
        (is (th/printed? printed :normalln "1 tests, 1 assertions passed"))))
    (testing "REQ-QUA-014 the long tests are run when asked, alone"
      (let [[exit printed] (run {:long-only? true})]
        (is (= 0 exit))
        (is (not (th/printed? printed :normalln "`bb test-long`")))
        (is (th/printed? printed :normalln "1 tests, 1 assertions passed"))))
    (testing "REQ-QUA-012 a failing test, or one that can't be loaded, ends with 1 and is named"
      (doseq [content [(test-file "broken-test" "false") "(ns broken-test) (absent)"]]
        (write! dir {"test/broken_test.clj" content})
        (let [[exit printed] (run)]
          (is (= 1 exit))
          (is (th/printed? printed :errorln "Failed: broken-test")))))))
