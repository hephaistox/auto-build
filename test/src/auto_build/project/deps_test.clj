(ns auto-build.project.deps-test
  (:require
   [auto-build.project.deps :as sut]
   [clojure.test            :refer [deftest is]]))

(def sha "51070f5793bd5c3526a1d5812ac9ded1bfceafeb")

(deftest flatten-deps-test
  ;; REQ-PRJ-003
  (is (= [{:path [:deps 'com.github.hephaistox/auto-core]
           :dep-alias 'com.github.hephaistox/auto-core
           :is-local? true
           :dir "../auto_core"
           :dep {:local/root "../auto_core"
                 :hephaistox/dir "../auto_core"}}]
         (sut/flatten-deps [[[:deps]
                             {'com.github.hephaistox/auto-core {:local/root "../auto_core"
                                                                :hephaistox/dir "../auto_core"}}]]
                           "."))
      "A local dependency")
  (is (= ["../auto_web/auto_web_cljs"]
         (->> (sut/flatten-deps [[[:aliases :cljs :extra-deps]
                                  {'com.github.hephaistox/auto-web-cljs
                                   {:git/sha sha
                                    :hephaistox/dir "../auto_web"
                                    :hephaistox/root "auto_web_cljs"}}]]
                                ".")
              (mapv :dir)))
      "A sub project, its root is appended to its directory")
  (is (= ["../auto_core"]
         (->> (sut/flatten-deps [[[:deps]
                                  {'com.github.hephaistox/auto-core {:git/sha sha
                                                                     :hephaistox/dir
                                                                     "../../auto_core"}}]]
                                "../auto_web/auto_web_cljc")
              (mapv :dir)))
      "The directory is relative to the project")
  (is (= [nil]
         (->> (sut/flatten-deps [[[:deps] {'com.github.hephaistox/auto-web {:git/sha sha}}]] ".")
              (mapv :dir)))
      "No directory when it is not declared")
  (is (empty? (sut/flatten-deps [[[:deps] {'org.clojure/clojure {:mvn/version "1.12.0"}}]] "."))
      "Only hephaistox dependencies"))
