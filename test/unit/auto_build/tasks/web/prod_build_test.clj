(ns auto-build.tasks.web.prod-build-test
  (:require
   [auto-build.tasks.web.prod-build :as sut]
   [clojure.string                  :as str]
   [clojure.test                    :refer [deftest is]]))

(deftest missing-repo-url-test
  (let [out (with-out-str (is (= 3 (sut/missing-repo-url println "CLEVER_REPO"))
                              "An exit code, not `nil`"))]
    (is (str/includes? out "`CLEVER_REPO`"))))
