(ns auto-build.tasks.gha-test
  (:require
   [auto-build.tasks.gha            :as sut]
   [auto-build.tasks.spec-agreement :as spec-agreement]
   [auto-build.test-helpers         :as th]
   [babashka.fs                     :as fs]
   [clojure.test                    :refer [deftest is testing]]))

(deftest gha-test
  (let [dir (th/temp-dir)
        readme (fs/file (fs/path dir "README.md"))
        _ (spit readme "test")
        _ (spit (fs/file (fs/path dir "other")) "other")
        agreed (atom 0)
        run (fn [cmds opts & args]
              (let [printed (atom [])]
                (with-redefs [sut/diff (fn [& _] (slurp readme))
                              spec-agreement/check (constantly @agreed)]
                  (binding [*command-line-args* args]
                    [(sut/gha (th/recording-printers printed) dir cmds opts) printed]))))]
    (testing "REQ-QUA-013 each check is run, until the first one that fails"
      (is (= 0 (first (run ["true" "true"] {:format "true"}))))
      (let [[res printed] (run ["true" "false" "touch after"] {:format "true"})]
        (is (= 1 res))
        (is (th/printed? printed :errorln "Failed: false"))
        (is (not (fs/exists? (fs/path dir "after"))))))
    (testing "REQ-QUA-013 a code the formatting rewrites is refused"
      (let [[res printed] (run ["touch after"] {:format "cp other README.md"})]
        (is (= 1 res))
        (is (th/printed? printed :errorln "The code is not formatted"))
        (is (not (fs/exists? (fs/path dir "after"))))))
    (testing "REQ-QUA-013 a change not committed yet, already formatted, is accepted"
      (is (= 0 (first (run ["true"] {:format "true"})))))
    (testing "REQ-QUA-013 the parts run side by side in the chain are all run by the task alone"
      (let [parts [["tests" ["touch t"]] ["slow" ["touch s"]]]
            made #(set (map (comp str fs/file-name) (fs/glob dir "{t,s,f}")))
            clean #(doseq [f ["t" "s" "f"]] (fs/delete-if-exists (fs/path dir f)))]
        (doseq [[args expected] [[[] #{"f" "t" "s"}] [["tests"] #{"f" "t"}] [["slow"] #{"s"}]]]
          (clean)
          (is (= 0 (first (apply run parts {:format "touch f"} args))))
          (is (= expected (made)) args))
        (is (= 2 (first (run parts {:format "true"} "unknown"))))))
    (testing
      "REQ-MNT-039 specs changed without an agreement are refused, once, before anything else"
      (reset! agreed 1)
      (fs/delete-if-exists (fs/path dir "after"))
      (let [parts [["tests" ["touch after"]] ["slow" ["true"]]]]
        (is (= 1 (first (run parts {:format "true"}))))
        (is (not (fs/exists? (fs/path dir "after"))))
        (is (= 0 (first (run parts {:format "true"} "slow")))))
      (reset! agreed 0))
    (testing "REQ-QUA-014 the long tests of a project are named, and not run, whatever the part"
      (doseq [[long-checks args] [[["touch long"] []]
                                  [[["accessibility" ["touch long"]]] []]
                                  [["touch long"] ["tests"]]]]
        (let [[res printed] (apply run
                                   [["tests" ["true"]]]
                                   {:format "true"
                                    :long long-checks}
                                   args)]
          (is (= 0 res))
          (is (th/printed? printed :normalln "`bb test-long`: touch long"))
          (is (not (fs/exists? (fs/path dir "long")))))))))

(deftest test-long-test
  (let [dir (th/temp-dir)
        run (fn [long-checks & args]
              (let [printed (atom [])]
                (binding [*command-line-args* args]
                  [(sut/test-long (th/recording-printers printed) dir long-checks) printed])))
        made? #(fs/exists? (fs/path dir %))]
    (testing "REQ-QUA-014 the long tests are run by one task, until the first one that fails, named"
      (is (= 0 (first (run ["touch a" "touch b"]))))
      (is (and (made? "a") (made? "b")))
      (let [[res printed] (run ["false" "touch after"])]
        (is (= 1 res))
        (is (th/printed? printed :errorln "Failed: false"))
        (is (not (made? "after")))))
    (testing "REQ-QUA-014 one part of them is run alone when asked"
      (let [parts [["browser" ["touch c"]] ["properties" ["touch d"]]]]
        (is (= 0 (first (run parts "properties"))))
        (is (and (made? "d") (not (made? "c"))))
        (is (= 2 (first (run parts "unknown"))))))))
