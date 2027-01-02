(ns auto-build.tasks.opinions-test
  (:require
   [auto-build.tasks.opinions       :as sut]
   [auto-build.tasks.socle-registry :as registry]
   [auto-build.tasks.spec-choices   :as spec-choices]
   [auto-build.test-helpers         :as th]
   [babashka.fs                     :as fs]
   [clojure.edn                     :as edn]
   [clojure.string                  :as str]
   [clojure.test                    :refer [deftest is testing]]))

(def ^:private socle
  "requirements \"R\" scoped-to R {
  REQ-A-1 \"Un\" : ubiquitous
    \"Le projet doit
     faire.\"
    priority must

  REQ-A-2 \"Deux\" : ubiquitous
    \"Le projet doit.\"
    priority should
}
")

(def ^:private rules (registry/requirements socle))

(def ^:private registry-text
  ";; kept
{:adopte [\"socle_a.sysreq\"]
 :exigences {\"socle_a.sysreq\" {\"REQ-A-1\" {:titre \"Un\"
                                            :statut :derogation
                                            :raison \"r\"
                                            :par \"REQ-P-1\"
                                            :le \"2026-01-01\"
                                            :lu \"x\"}}}}
")

(def ^:private entry
  (get-in (edn/read-string registry-text) [:exigences "socle_a.sysreq" "REQ-A-1"]))

(def ^:private avis
  {:verdict :accord
   :le "2026-12-26"
   :lu (registry/digest (get-in rules ["REQ-A-1" :fingerprint]) entry)})

(def ^:private prd
  "prd \"P\" {
  constraint \"C\" {
    statement \"Une\"
  }

  feature FEAT-001 \"F\" {
    summary \"S\"
  }
}
")

(deftest write-in-registry-test
  (let [[text outcomes] (sut/write-in-registry registry-text rules [["REQ-A-1" avis]])]
    (testing "REQ-MNT-038 the opinion is in the entry it judges, nothing else changes"
      (is (= {"REQ-A-1" :written} outcomes))
      (is (str/starts-with? text ";; kept\n"))
      (is (= (assoc-in (edn/read-string registry-text)
              [:exigences "socle_a.sysreq" "REQ-A-1" :avis]
              avis)
             (edn/read-string text)))
      (is (nil? (registry/malformation #{"REQ-P-1"} (assoc entry :avis avis)))
          "the check of the registry accepts it")
      (is (= [text {"REQ-A-1" :same}]
             (sut/write-in-registry text rules [["REQ-A-1" avis]]))))
    (testing "REQ-MNT-038 an entry that is not the one judged is left alone, and told"
      (is (= [registry-text {"REQ-A-1" :changed
                             "REQ-A-2" :changed}]
             (sut/write-in-registry registry-text
                                    rules
                                    [["REQ-A-1" (assoc avis :lu "old")] ["REQ-A-2" avis]]))))))

(deftest several-texts-judged-test
  (testing
    "REQ-MNT-038 the opinion on the present text is written, whatever the order, those on other texts are left out"
    (let [other (assoc avis :lu "000000000000" :verdict :refus)
          alone (sut/write-in-registry registry-text rules [["REQ-A-1" avis]])]
      (is (= {"REQ-A-1" :written} (second alone)))
      (is (= alone
             (sut/write-in-registry registry-text rules [["REQ-A-1" other] ["REQ-A-1" avis]])
             (sut/write-in-registry registry-text rules [["REQ-A-1" avis] ["REQ-A-1" other]])))
      (let [{:keys [id fingerprint]} (first (spec-choices/decisions "specs/p.prd" prd))
            good [id (assoc avis :lu fingerprint)]
            bad [id other]
            alone (sut/write-in-spec "specs/p.prd" prd [good])]
        (is (= {id :written} (second alone)))
        (is (= alone
               (sut/write-in-spec "specs/p.prd" prd [bad good])
               (sut/write-in-spec "specs/p.prd" prd [good bad])))))))

(deftest write-in-spec-test
  (let [[c f] (spec-choices/decisions "p.prd" prd)
        avis {:verdict :refus
              :le "2026-12-26"
              :lu (:fingerprint f)
              :commentaire "à\nrevoir"}
        [text outcomes] (sut/write-in-spec "p.prd" prd [[(:id f) avis]])
        reread (spec-choices/decisions "p.prd" text)]
    (testing "REQ-MNT-038 the opinion is above the decision, read back, and nothing else changes"
      (is (= {(:id f) :written} outcomes))
      (is (= {:verdict "refus"
              :le "2026-12-26"
              :lu (:fingerprint f)
              :commentaire "à revoir"}
             (:avis (spec-choices/opinion-above text (:start (second reread))))))
      (is (= (map (juxt :id :fingerprint) [c f]) (map (juxt :id :fingerprint) reread)))
      (is (= prd (str/replace text #"(?m)^ *// avis : .*\n" ""))))
    (testing "REQ-MNT-038 another opinion replaces it"
      (is (= [text {(:id f) :same}]
             (sut/write-in-spec "p.prd" text [[(:id f) avis]])))
      (is (= 1
             (count (re-seq #"// avis"
                            (first (sut/write-in-spec "p.prd"
                                                      text
                                                      [[(:id f)
                                                        (assoc avis :verdict :accord)]])))))))
    (testing "REQ-MNT-038 a decision changed since, or gone, is left alone"
      (is (= [prd {(:id c) :changed
                   "gone" :changed}]
             (sut/write-in-spec "p.prd"
                                prd
                                [[(:id c) (assoc avis :lu "0123456789ab")]
                                 ["gone" (dissoc avis :lu)]]))))))

(deftest write!-test
  (let [dir (th/temp-dir)
        socle-dir (th/temp-dir)
        said (atom [])
        say (fn [& texts] (swap! said conj (str/join " " texts)))
        printers {:normalln say
                  :errorln say
                  :uri-str str}
        [_ f] (spec-choices/decisions "specs/p.prd" prd)
        on-f {:verdict :accord
              :le "2026-12-26"
              :lu (:fingerprint f)}]
    (spit (str (fs/path socle-dir "socle_a.sysreq")) socle)
    (fs/create-dirs (fs/path dir "specs"))
    (spit (str (fs/path dir registry/registry-path)) registry-text)
    (spit (str (fs/path dir "specs/p.prd")) prd)
    (testing "REQ-MNT-038 the registry and the specs are written"
      (is (zero? (sut/write! printers
                             dir
                             socle-dir
                             {:rules [["REQ-A-1" avis]]
                              :specs {"specs/p.prd" [[(:id f) on-f]]}})))
      (is (= avis
             (get-in (registry/read-registry dir) [:exigences "socle_a.sysreq" "REQ-A-1" :avis])))
      (is (str/includes? (slurp (str (fs/path dir "specs/p.prd"))) "// avis : accord 2026-12-26")))
    (testing "REQ-MNT-038 one that can't be written is named, and fails"
      (reset! said [])
      (is (= 1
             (sut/write! printers
                         dir
                         socle-dir
                         {:specs {"specs/p.prd" [[(:id f) (assoc on-f :lu "old")]]}})))
      (is (some #(str/ends-with? % "judged: FEAT-001") @said)))
    (testing "REQ-MNT-038 nothing is written out of the specs"
      (is (= 1 (sut/write! printers dir socle-dir {:specs {"../p.prd" []}})))
      (is (= 1 (sut/write! printers dir socle-dir {:specs {"specs/none.prd" []}}))))))
