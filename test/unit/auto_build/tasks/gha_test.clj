(ns auto-build.tasks.gha-test
  (:require
   [auto-build.tasks.gha    :as sut]
   [auto-build.test-helpers :as th]
   [babashka.fs             :as fs]
   [clojure.test            :refer [deftest is testing]]))

(deftest gha-test
  (let [dir (th/temp-dir)
        readme (fs/file (fs/path dir "README.md"))
        _ (spit readme "test")
        _ (spit (fs/file (fs/path dir "other")) "other")
        run (fn [cmds opts & args]
              (let [printed (atom [])]
                (with-redefs [sut/diff (fn [& _] (slurp readme))]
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
        (is (= 2 (first (run parts {:format "true"} "unknown"))))))))
