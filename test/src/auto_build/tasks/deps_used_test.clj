(ns auto-build.tasks.deps-used-test
  (:require
   [auto-build.tasks.deps-used :as sut]
   [babashka.fs                :as fs]
   [clojure.test               :refer [deftest is testing]]))

(deftest unused-test
  (let [dir (fs/create-temp-dir)
        used (fs/path dir "used")
        unused (fs/path dir "unused")
        java (fs/path dir "java")]
    (fs/create-dirs (fs/path used "a"))
    (fs/create-dirs (fs/path unused "b"))
    (fs/create-dirs java)
    (spit (str (fs/path used "a" "core.clj")) "(ns a.core)")
    (spit (str (fs/path unused "b" "util_fn.cljc")) "(ns b.util-fn)")
    (testing
      "REQ-MNT-023 a delivered dependency none of whose namespaces the sources name is unused"
      (is (= {:unused ['x/unused]
              :unknown ['x/java]}
             (sut/unused {'x/used [(str used)]
                          'x/unused [(str unused)]
                          'x/java [(str java)]}
                         "(ns my.ns (:require [a.core :as a]))"))))
    (testing "REQ-MNT-023 a namespace named as a prefix of another is not a use"
      (is (not (sut/named-in? #{"a.core"} "(:require [a.core-extra])"))))))
