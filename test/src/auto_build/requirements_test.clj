(ns auto-build.requirements-test
  "Each requirement of `specs/auto_build.sysreq` is covered by a test naming it, or its rationale says how it is
  verified (« Vérifiée hors test : … »)."
  (:require
   [babashka.fs    :as fs]
   [clojure.string :as str]
   [clojure.test   :refer [deftest is]]))

(def req-id
  "An id of auto-build; one of the socle, cited `socle:REQ-…`, is not."
  #"(?<!socle:)REQ-[A-Z]+-\d{3}")

(defn requirements
  []
  (set (re-seq #"(?m)(?<=^  )REQ-[A-Z]+-\d{3}" (slurp "specs/auto_build.sysreq"))))

(defn tested
  "The requirements named in the tests, but this one."
  []
  (->> (concat (fs/glob "test/src" "**.clj") (fs/glob "env/unit/test" "**.clj"))
       (remove #(= "requirements_test.clj" (fs/file-name %)))
       (mapcat #(re-seq req-id (slurp (str %))))
       set))

(defn verified-otherwise
  "The requirements whose rationale says « Vérifiée hors test : … »."
  []
  (->> (str/split (slurp "specs/auto_build.sysreq") #"(?m)^(?=  REQ-[A-Z]+-\d{3} )")
       rest
       (filter #(re-find #"Vérifiée\s+hors\s+test\s+:" %))
       (map #(re-find req-id %))
       set))

(deftest requirements-coverage-test
  (let [reqs (requirements)
        tested (tested)
        otherwise (verified-otherwise)]
    (is (< 100 (count reqs)) "The requirements are read")
    (is (empty? (remove (into tested otherwise) (sort reqs)))
        "Each requirement is tested or verified otherwise")
    (is (empty? (remove reqs (sort (into tested otherwise))))
        "Only existing requirements are named")
    (is (empty? (filter tested (sort otherwise)))
        "A tested requirement is not listed as verified otherwise")))
