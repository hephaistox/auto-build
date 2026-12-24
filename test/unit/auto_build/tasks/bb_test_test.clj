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

(def ^:private srcs
  {'a.core {:file "src/a/core.clj"
            :text "(ns a.core (:require [a.util :as u]))"}
   'a.util {:file "src/a/util.clj"
            :text "(ns a.util) (a.core/f)"}
   'a.other {:file "src/a/other.clj"
             :text "(ns a.other)"}
   'a.core-test {:file "test/a/core_test.clj"
                 :text "(ns ^:long a.core-test (:require [a.core :as sut]))"}})

(deftest unchanged-test
  (testing "REQ-QUA-014 a test is made of its file and of those it depends on, step by step"
    (is (= #{"test/a/core_test.clj" "src/a/core.clj" "src/a/util.clj"}
           (sut/files-of srcs 'a.core-test))))
  (testing "REQ-QUA-014 a long test is left out only when nothing it depends on changed"
    (let [unchanged? #(sut/unchanged? srcs ["test/resources"] % 'a.core-test)]
      (is (unchanged? #{}))
      (is (unchanged? #{"src/a/other.clj" "README.org" "test/resources.md"}))
      (doseq [f ["src/a/util.clj"
                 "test/a/core_test.clj"
                 "test/resources/x.edn"
                 "bb.edn"
                 "deps.edn"
                 ".github/tool-versions.env"]]
        (is (not (unchanged? #{"README.org" f})) f))))
  (testing "REQ-QUA-014 what changed being unknown, it is run"
    (is (not (sut/unchanged? srcs [] nil 'a.core-test)))))

(deftest changed-files-test
  (let [dir (th/git-repo)
        [commit] (th/git dir "rev-parse" "HEAD")
        changed (fn [validated]
                  (with-redefs [sut/validated-commit (constantly validated)]
                    (sut/changed-files dir)))]
    (is (= #{} (changed commit)))
    (write! dir {"src/a.clj" "a"})
    (th/git dir "add" "-A")
    (th/git dir "commit" "-q" "-m" "a")
    (write! dir
            {"README.md" "changed"
             "new.clj" "new"})
    (testing "REQ-QUA-014 since the last validated commit, the work not committed yet included"
      (is (= #{"src/a.clj" "README.md" "new.clj"} (changed commit))))
    (testing "REQ-QUA-014 unknown when GitHub does not answer, or when the commit is not here"
      (is (nil? (changed nil)))
      (is (nil? (changed "0123456789012345678901234567890123456789"))))))

(deftest bb-test-test
  (let [test-file
        (fn [ns-form res]
          (str "(ns " ns-form " (:require [clojure.test :as t])) (t/deftest x (t/is " res "))"))
        dir (write! (th/temp-dir)
                    {"src/a.clj" "(ns a)"
                     "test/quick_test.clj" (test-file "quick-test" "true")
                     "test/slow_test.clj" (test-file "^:long slow-test" "true")})
        run (fn [changed & [opts]]
              (let [printed (atom [])]
                (with-redefs [sut/changed-files (constantly changed)]
                  [(sut/bb-test (th/recording-printers printed)
                                dir
                                (merge {:source-dirs ["src"]
                                        :test-dirs ["test"]}
                                       opts))
                   printed])))]
    (testing "REQ-QUA-012 every test is run, and counted"
      (let [[exit printed] (run nil)]
        (is (= 0 exit))
        (is (th/printed? printed :normalln "2 tests, 2 assertions passed"))))
    (testing "REQ-QUA-014 a long test whose code did not change is named, not run"
      (let [[exit printed] (run #{"README.md"})]
        (is (= 0 exit))
        (is (th/printed? printed :normalln "last validated commit: slow-test"))
        (is (th/printed? printed :normalln "1 tests, 1 assertions passed"))))
    (testing "REQ-QUA-014 the long tests are all run together when asked"
      (is (th/printed? (second (run #{} {:long-only? true})) :normalln "1 tests, 1 assertions")))
    (testing "REQ-QUA-012 a failing test, or one that can't be loaded, ends with 1 and is named"
      (doseq [content [(test-file "broken-test" "false") "(ns broken-test) (absent)"]]
        (write! dir {"test/broken_test.clj" content})
        (let [[exit printed] (run nil)]
          (is (= 1 exit))
          (is (th/printed? printed :errorln "Failed: broken-test")))))))
