(ns auto-build.tasks.spec-choices-test
  (:require
   [auto-build.tasks.socle-registry :as registry]
   [auto-build.tasks.spec-choices   :as sut]
   [auto-build.test-helpers         :as th]
   [babashka.fs                     :as fs]
   [clojure.string                  :as str]
   [clojure.test                    :refer [deftest is testing]]))

(def ^:private prd
  "prd \"P\" {
  // a comment with \"a quote
  constraint \"C\" {
    statement \"Une { accolade\"
  }

  feature FEAT-001 \"F\" {
    summary \"S\"
  }
}
")

(def ^:private sysreq
  "requirements \"R\" scoped-to C {
  REQ-AAA-1 \"Décrit\" : ubiquitous
    \"Le projet doit.\"
    priority must

  REQ-AAA-2 \"Décidé\" : ubiquitous
    source \"Décision de l'éditeur, 2026-12-02\"
    \"Le projet doit.\"
    priority must

  REQ-AAA-3 \"Dérogation\" : ubiquitous
    source \"Décision de l'éditeur, 2026-12-02\"
    \"Le projet doit.\"
    priority must
}
")

(deftest choice?-test
  (testing "REQ-MNT-034 a constraint, a question, a requirement telling who decided it"
    (is (sut/choice? "constraint" ""))
    (is (sut/choice? "open-question" ""))
    (is (sut/choice? "requirement" "décisions\n  d'Anthony Caumond du 2026-12-23"))
    (is (sut/choice? "requirement" ":: \"Décidé le 2026-12-25\""))
    (is (not (sut/choice? "requirement"
                          "la décision de l'utilisateur ; une décision d'allocation")))
    (is (not (sut/choice? "component" "Décision de l'éditeur")))))

(deftest read-choices-test
  (testing "REQ-MNT-034 the choices of a PRD, not what describes the product"
    (is (= [["C" nil]] (map (juxt :name :opinion) (sut/read-choices "p.prd" prd #{})))))
  (testing "REQ-MNT-034 a requirement setting a rule of the socle aside is judged with that rule"
    (is (= ["REQ-AAA-2"] (map :name (sut/read-choices "p.sysreq" sysreq #{"REQ-AAA-3"})))))
  (testing "REQ-MNT-034 the opinion above a choice is read, and leaves its fingerprint as it is"
    (let [[{:keys [fingerprint]}] (sut/read-choices "p.prd" prd #{})
          judged (str/replace
                  prd
                  "  constraint"
                  (str "  // avis : refus 2026-12-27 " fingerprint " — plus court\n  constraint"))]
      (is (= [{:fingerprint fingerprint
               :opinion {:verdict :refus
                         :le "2026-12-27"
                         :lu fingerprint
                         :commentaire "plus court"}}]
             (map #(select-keys % [:fingerprint :opinion])
                  (sut/read-choices "p.prd" judged #{})))))))

(deftest findings-test
  (let [dir (th/temp-dir)
        write! (fn [file text]
                 (fs/create-dirs (fs/path dir "specs"))
                 (spit (str (fs/path dir file)) text))]
    (write! "specs/p.prd" prd)
    (write! "specs/p.sysreq" sysreq)
    (write! registry/registry-path
            (pr-str {:exigences {"socle_depot.sysreq" {"REQ-DPT-1" {:statut :derogation
                                                                    :par "REQ-AAA-3"}}}}))
    (testing "REQ-MNT-034 every choice of the specs without an opinion is told"
      (is (= [["choice of the project never reviewed" "2 - C, REQ-AAA-2"]] (sut/findings dir))))
    (testing "REQ-MNT-034 the files of the socle and its policies are not choices of a project"
      (write! "organisation.prd" prd)
      (write! "socle_depot.sysreq" sysreq)
      (is (= 1 (count (sut/findings dir))))
      (is (= ["specs/p.prd" "specs/p.sysreq"] (map :file (sut/choices dir)))))))
