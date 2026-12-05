(ns auto-build.requirements-test
  "Each requirement of `specy/auto_build.sysreq` is covered by a test naming it, or by a verification described in
  the « Vérification hors tests automatiques » section of `specy/sysreq-gaps.report`."
  (:require
   [babashka.fs  :as fs]
   [clojure.test :refer [deftest is]]))

(def req-id #"REQ-[A-Z]+-\d{3}")

(defn requirements
  []
  (set (re-seq #"(?m)(?<=^  )REQ-[A-Z]+-\d{3}" (slurp "specy/auto_build.sysreq"))))

(defn tested
  "The requirements named in the tests, but this one."
  []
  (->> (concat (fs/glob "test/src" "**.clj") (fs/glob "env/unit/test" "**.clj"))
       (remove #(= "requirements_test.clj" (fs/file-name %)))
       (mapcat #(re-seq req-id (slurp (str %))))
       set))

(defn verified-otherwise
  "The requirements of the « Vérification hors tests automatiques » section of the report."
  []
  (let [report (slurp "specy/sysreq-gaps.report")
        section (second (re-find #"(?s)## Vérification hors tests automatiques\n(.*?)(?:\n## |\z)"
                                 report))]
    (set (re-seq #"(?m)(?<=^- )REQ-[A-Z]+-\d{3}" (or section "")))))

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
