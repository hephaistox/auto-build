(ns auto-build.tasks.lint-test
  (:require
   [auto-build.tasks.lint :as sut]
   [clojure.test          :refer [deftest is]]))

(deftest lint-cmd-test
  (is (= ["clj-kondo" "--parallel" "--lint" "src" "test"] (sut/lint-cmd false ["src" "test"]))
      "Each path is linted once")
  (is (= ["clj-kondo" "--parallel" "--debug" "--lint" "src"] (sut/lint-cmd true ["src"])))
  (is (nil? (sut/lint-cmd false []))))
