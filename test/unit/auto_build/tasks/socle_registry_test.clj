(ns auto-build.tasks.socle-registry-test
  (:require
   [auto-build.tasks.socle-registry :as sut]
   [auto-build.test-helpers         :as th]
   [babashka.fs                     :as fs]
   [clojure.string                  :as str]
   [clojure.test                    :refer [deftest is testing use-fixtures]]))

(defn- req
  [id title statement]
  (str "  " id
       " \"" title
       "\" : ubiquitous\n" "    :: \"Raison\"\n"
       "    \"" statement
       "\"\n" "    priority must\n"))

(defn- sysreq [& reqs] (str "requirements \"R\" scoped-to C {\n" (str/join "\n" reqs) "}\n"))

(use-fixtures :each th/socle-at-hand)

(defn- write! [dir files] (doseq [[f content] files] (spit (str (fs/path dir f)) content)) dir)

(defn- socle-repo
  "A socle with a requirement for repositories, one for libraries and one for web code, both including repositories."
  []
  (write! (th/temp-dir)
          {"socle_depot.sysreq" (str "// Inclut : aucun autre fichier\n"
                                     (sysreq
                                      (req "REQ-DPT-1" "Vérifié" "Le projet doit être vérifié.")))
           "socle_vieux.sysreq" (sysreq (req "REQ-OLD-1" "Vieux" "Le projet doit être vieux."))
           "socle_bibliotheque.sysreq"
           (str "// Inclut : socle_depot.sysreq\n"
                (sysreq (req "REQ-BIB-1" "Portable" "La bibliothèque doit être portable.")))
           "socle_web.sysreq"
           (str "// Inclut : socle_depot.sysreq, socle_absent.sysreq\n"
                (sysreq (req "REQ-SWB-1" "Texte" "Le code web doit afficher du texte.")))}))

(defn- project
  "A project with `registry` and a sysreq defining REQ-SOC-2."
  [registry]
  (let [dir (th/temp-dir)]
    (fs/create-dirs (fs/path dir "specs"))
    (spit (str (fs/path dir "specs" "p.sysreq"))
          (sysreq (req "REQ-SOC-2" "Dérogation" "Le projet doit.")))
    (when registry (spit (str (fs/path dir sut/registry-path)) (pr-str registry)))
    dir))

(defn- fingerprint-of [socle id] (get-in (sut/socle-requirements socle []) [id :fingerprint]))

(deftest requirements-test
  (let [reqs (sut/requirements (sysreq (req "REQ-AAA-1" "Titre" "Énoncé.")
                                       (req "REQ-AAA-2" "Autre" "Autre énoncé.")))]
    (is (= ["REQ-AAA-1" "REQ-AAA-2"] (keys reqs)))
    (is (= "Titre" (get-in reqs ["REQ-AAA-1" :title])))
    (is (str/ends-with? (get-in reqs ["REQ-AAA-1" :text]) "priority must"))
    (testing "The fingerprint ignores the blanks, not the words"
      (is (= (sut/fingerprint "a  b\n c") (sut/fingerprint "a b c")))
      (is (not= (sut/fingerprint "a b c") (sut/fingerprint "a b d"))))))

(deftest applicable-files-test
  (let [socle (socle-repo)]
    (testing
      "REQ-MNT-016 a project takes the files it adopts and those they include, each once, included first"
      (is (= {:files ["socle_depot.sysreq" "socle_bibliotheque.sysreq"]
              :missing []
              :without-includes []}
             (sut/applicable-files socle ["socle_bibliotheque.sysreq"])))
      (is (= ["socle_depot.sysreq" "socle_bibliotheque.sysreq"]
             (:files (sut/applicable-files socle
                                           ["socle_depot.sysreq" "socle_bibliotheque.sysreq"])))))
    (is (= ["socle_inconnu.sysreq"]
           (:missing (sut/applicable-files socle ["socle_inconnu.sysreq"]))))
    (is (= ["socle_absent.sysreq"] (:missing (sut/applicable-files socle ["socle_web.sysreq"]))))
    (testing "REQ-MNT-018 a file of the socle without its line `// Inclut :` is told"
      (is (= ["socle_vieux.sysreq"]
             (:without-includes (sut/applicable-files socle ["socle_vieux.sysreq"])))))))

(deftest review-test
  (let [socle (socle-repo)
        reqs (sut/socle-requirements socle ["socle_depot.sysreq" "socle_bibliotheque.sysreq"])
        dpt (fingerprint-of socle "REQ-DPT-1")]
    (testing "REQ-MNT-017 an applicable requirement absent from the registry is to classify"
      (is (= ["REQ-BIB-1"]
             (map first
                  (:to-classify (sut/review reqs
                                            {:exigences {"socle_depot.sysreq" {"REQ-DPT-1"
                                                                               {:statut :tenue
                                                                                :le "2026-12-21"
                                                                                :lu dpt}}}}
                                            #{}))))))
    (testing "REQ-MNT-017 a requirement whose text changed since read is told"
      (is (= ["REQ-DPT-1"]
             (map first
                  (:changed (sut/review reqs
                                        {:exigences {"socle_depot.sysreq" {"REQ-DPT-1"
                                                                           {:statut :tenue
                                                                            :le "2026-12-21"
                                                                            :lu "autre"}}}}
                                        #{}))))))
    (testing "REQ-MNT-017 a classified requirement that no longer applies is told"
      (is (= ["REQ-SWB-1" "REQ-XXX-1"]
             (map first
                  (:gone (sut/review reqs
                                     {:exigences {"socle_web.sysreq" {"REQ-SWB-1" {:statut :tenue
                                                                                   :le "2026-12-21"
                                                                                   :lu "x"}}
                                                  "socle_ancien.sysreq" {"REQ-XXX-1" {:statut :tenue
                                                                                      :le
                                                                                      "2026-12-21"
                                                                                      :lu "x"}}}}
                                     #{}))))))))

(deftest misplaced-test
  (let [socle (socle-repo)
        reqs (sut/socle-requirements socle ["socle_depot.sysreq" "socle_bibliotheque.sysreq"])
        entry {:statut :tenue
               :le "2026-12-21"
               :lu (fingerprint-of socle "REQ-DPT-1")}]
    (testing
      "REQ-MNT-017 an entry under another file of the socle keeps its classification and is told to be moved"
      (let [reviewed
            (sut/review reqs {:exigences {"socle_application.sysreq" {"REQ-DPT-1" entry}}} #{})]
        (is (= [["REQ-DPT-1"
                 {:under "socle_application.sysreq"
                  :file "socle_depot.sysreq"}]]
               (:misplaced reviewed)))
        (is (= ["REQ-DPT-1"] (map first (:classified reviewed))))
        (is (empty? (:changed reviewed)))
        (is (empty? (:gone reviewed)))))))

(deftest malformation-test
  (testing "REQ-MNT-018 an entry is well formed"
    (let [ok {:le "2026-12-21"
              :lu "abc"}]
      (is (nil? (sut/malformation #{} (assoc ok :statut :tenue :preuve "LICENSE.md"))))
      (is (re-find #":preuve" (sut/malformation #{} (assoc ok :statut :tenue))))
      (is (re-find #"without its date"
                   (sut/malformation #{} (assoc ok :statut :tenue :preuve "Relecture de src/"))))
      (is (nil? (sut/malformation #{} (assoc ok :statut :ecart :issue 67))))
      (is (nil? (sut/malformation
                 #{"REQ-SOC-2"}
                 (assoc ok :statut :derogation :par "REQ-SOC-2" :raison "Pourquoi"))))
      (is (re-find #":raison"
                   (sut/malformation #{"REQ-SOC-2"}
                                     (assoc ok :statut :derogation :par "REQ-SOC-2"))))
      (is (nil? (sut/malformation #{} (assoc ok :statut :sans-objet :raison "Aucun code livré"))))
      (is (re-find #":sans-objet gives its :raison"
                   (sut/malformation #{} (assoc ok :statut :sans-objet))))
      (is (re-find #":statut" (sut/malformation #{} (assoc ok :statut :oui))))
      (is (re-find #":issue" (sut/malformation #{} (assoc ok :statut :ecart))))
      (is (re-find #"REQ-SOC-9"
                   (sut/malformation
                    #{"REQ-SOC-2"}
                    (assoc ok :statut :derogation :par "REQ-SOC-9" :raison "Pourquoi"))))
      (is (re-find #":le"
                   (sut/malformation #{}
                                     {:statut :tenue
                                      :lu "abc"}))))))

(deftest free-gap-test
  (let [gap {:title "Dépôt propre"
             :statut :ecart
             :le "2026-12-21"
             :lu "abc"}
        free
        (assoc gap :text "    :: \"Écart admis sans\n        issue ni raison, par exception\"")]
    (testing "REQ-MNT-018 a gap the socle admits without an issue needs none"
      (is (nil? (sut/malformation #{} free)))
      (is (re-find #":issue" (sut/malformation #{} (assoc gap :text "    :: \"Autre\"")))))
    (testing "REQ-MNT-016 it is counted, neither listed nor told"
      (let [printed (atom [])]
        (#'sut/tell-classified
         {:normalln (fn [& texts] (swap! printed conj (apply str (interpose " " texts))))
          :uri-str identity}
         {"REQ-A" free
          "REQ-B" (assoc gap :issue 3)})
        (is (re-find #" 2 in gap" (first @printed)))
        (is (= 2 (count @printed)))
        (is (re-find #"REQ-B" (second @printed))))
      (is (= ["REQ-B « Dépôt propre » - issue #3"]
             (map second
                  (#'sut/review-findings
                   {:classified [["REQ-A" free] ["REQ-B" (assoc gap :issue 3)]]})))))))

(deftest gap-test
  (let [socle (socle-repo)
        dpt (fingerprint-of socle "REQ-DPT-1")
        check (fn [state]
                (let [printed (atom [])]
                  (with-redefs [sut/issue-state (constantly state)]
                    [(sut/check (th/recording-printers printed)
                                (project {:adopte ["socle_depot.sysreq"]
                                          :exigences {"socle_depot.sysreq" {"REQ-DPT-1"
                                                                            {:statut :ecart
                                                                             :issue 67
                                                                             :le "2026-12-21"
                                                                             :lu dpt}}}})
                                socle)
                     printed])))]
    (testing "REQ-MNT-018 a gap followed by an open issue is accepted, with a warning"
      (let [[res printed] (check :open)]
        (is (nil? res))
        (is (th/printed? printed
                         :normalln
                         "Gap with the socle: REQ-DPT-1 « Vérifié », issue #67 open"))))
    (testing "REQ-MNT-018 a gap whose issue is closed or does not exist fails"
      (doseq [[state why] {:closed "is closed"
                           :missing "does not exist"}]
        (let [[res printed] (check state)]
          (is (= 1 res))
          (is (th/printed? printed :errorln why)))))
    (testing "REQ-MNT-018 GitHub not answering does not fail"
      (let [[res printed] (check :unknown)]
        (is (nil? res))
        (is (th/printed? printed :normalln "not readable on GitHub"))))))

(deftest check-test
  (let [socle (socle-repo)
        dpt (fingerprint-of socle "REQ-DPT-1")]
    (testing "A project without registry is told, the check does not fail"
      (let [printed (atom [])]
        (is (nil? (sut/check (th/recording-printers printed) (project nil) socle)))
        (is (th/printed? printed :normalln "No conformity registry"))))
    (testing "REQ-MNT-017 a requirement to classify is told with its date, and fails"
      (let [printed (atom [])]
        (is (= 1
               (sut/check (th/recording-printers printed)
                          (project {:adopte ["socle_bibliotheque.sysreq"]
                                    :exigences {"socle_depot.sysreq" {"REQ-DPT-1" {:statut :ecart
                                                                                   :issue 67
                                                                                   :le "2026-12-21"
                                                                                   :lu dpt}}}})
                          socle)))
        (is (th/printed? printed :normalln "To classify: `REQ-BIB-1` « Portable »"))
        (testing "REQ-MNT-016 with the files it adopts and those applying"
          (is
           (th/printed?
            printed
            :normalln
            "Adopted `socle_bibliotheque.sysreq` - applies socle_depot.sysreq → socle_bibliotheque.sysreq")))
        (is (th/printed? printed :normalln "in the socle since"))
        (testing "REQ-MNT-016 a gap is told with its date and its issue"
          (is (th/printed? printed
                           :normalln
                           "Gap: `REQ-DPT-1` « Vérifié » since 2026-12-21 - issue #67")))))
    (testing "REQ-MNT-016 a requirement without object is counted and told with its date and why"
      (let [printed (atom [])]
        (is (nil? (sut/check (th/recording-printers printed)
                             (project {:adopte ["socle_depot.sysreq"]
                                       :exigences {"socle_depot.sysreq" {"REQ-DPT-1"
                                                                         {:statut :sans-objet
                                                                          :raison "Aucun code livré"
                                                                          :le "2026-12-21"
                                                                          :lu dpt}}}})
                             socle)))
        (is (th/printed? printed :normalln "1 without object"))
        (is (th/printed?
             printed
             :normalln
             "Without object: `REQ-DPT-1` « Vérifié » since 2026-12-21 - Aucun code livré"))))
    (testing "REQ-MNT-017 a requirement changed in the socle since read is told with both dates"
      (let [p (project {:adopte ["socle_depot.sysreq"]
                        :exigences {"socle_depot.sysreq" {"REQ-DPT-1" {:statut :tenue
                                                                       :preuve "specs/p.sysreq"
                                                                       :le "2026-12-20"
                                                                       :lu dpt}}}})
            _ (write! socle
                      {"socle_depot.sysreq"
                       (str "// Inclut : aucun autre fichier\n"
                            (sysreq (req "REQ-DPT-1" "Vérifié" "Le projet doit être testé.")))})
            printed (atom [])]
        (is (nil? (sut/check (th/recording-printers printed) p socle)))
        (is (th/printed? printed :normalln "Changed since read: `REQ-DPT-1`"))
        (is (th/printed? printed :normalln "classified tenue on 2026-12-20 - changed on"))))
    (testing
      "REQ-MNT-018 a malformed entry, a file unknown to the socle or a missing line Inclut fails"
      (let [printed (atom [])]
        (is (= 1
               (sut/check (th/recording-printers printed)
                          (project
                           {:adopte ["socle_inconnu.sysreq" "socle_web.sysreq" "socle_vieux.sysreq"]
                            :exigences {"socle_depot.sysreq" {"REQ-DPT-1" {:statut :derogation
                                                                           :par "REQ-SOC-9"
                                                                           :le "2026-12-21"
                                                                           :lu dpt}}}})
                          socle)))
        (is (th/printed? printed :errorln "`socle_inconnu.sysreq` is not a file of the socle"))
        (is (th/printed? printed :errorln "`socle_absent.sysreq` is not a file of the socle"))
        (is (th/printed? printed :errorln "The file `socle_vieux.sysreq` of the socle has no line"))
        (is (th/printed? printed :errorln "The entry `REQ-DPT-1` is malformed"))))
    (testing "REQ-MNT-018 a requirement held without proof fails"
      (let [printed (atom [])]
        (is (= 1
               (sut/check (th/recording-printers printed)
                          (project {:adopte ["socle_depot.sysreq"]
                                    :exigences {"socle_depot.sysreq"
                                                {"REQ-DPT-1" {:statut :tenue
                                                              :le "2026-12-21"
                                                              :lu (fingerprint-of socle
                                                                                  "REQ-DPT-1")}}}})
                          socle)))
        (is (th/printed? printed :errorln "is malformed: a :tenue gives its :preuve"))))
    (testing "REQ-MNT-033 a proof naming what does not exist is told, without failing"
      (let [printed (atom [])]
        (is (nil? (sut/check (th/recording-printers printed)
                             (project {:adopte ["socle_depot.sysreq"]
                                       :exigences {"socle_depot.sysreq"
                                                   {"REQ-DPT-1"
                                                    {:statut :tenue
                                                     :preuve "specs/p.sysreq, src/no.clj"
                                                     :le "2026-12-21"
                                                     :lu (fingerprint-of socle "REQ-DPT-1")}}}})
                             socle)))
        (is (th/printed?
             printed
             :normalln
             "Proof to review: `REQ-DPT-1` « Vérifié » names `src/no.clj` - not found"))))
    (testing "REQ-MNT-037 a document an entry rests on, changed since read, is told without failing"
      (let [entry (fn [lu]
                    {:adopte ["socle_depot.sysreq"]
                     :exigences {"socle_depot.sysreq" {"REQ-DPT-1" {:statut :tenue
                                                                    :preuve "specs/p.sysreq"
                                                                    :le "2026-12-21"
                                                                    :lu (fingerprint-of socle
                                                                                        "REQ-DPT-1")
                                                                    :document {:url "http://page"
                                                                               :lu lu}}}}})
            told (fn [text lu]
                   (let [printed (atom [])]
                     (with-redefs [sut/read-document (constantly text)]
                       (is (nil? (sut/check (th/recording-printers printed)
                                            (project (entry lu))
                                            socle))))
                     printed))]
        (is (th/printed? (told "New rules" "former")
                         :normalln
                         (str "write its `:lu`: " (sut/fingerprint "New rules"))))
        (is (th/printed? (told nil "former") :normalln "Can't read `http://page`"))
        (is (not (th/printed? (told "New  rules" (sut/fingerprint "New rules"))
                              :normalln
                              "http://page")))))
    (testing "REQ-MNT-015 a registry whose socle can't be read is not checked, and fails"
      (let [printed (atom [])]
        (is (= 1
               (sut/check (th/recording-printers printed)
                          (project {:adopte ["socle_bibliotheque.sysreq"]})
                          "/nonexistent")))
        (is (th/printed? printed :errorln "Can't read `/nonexistent`"))))))

(deftest findings-test
  (let [socle (socle-repo)
        entry (fn [id m]
                (let [e (merge {:statut :tenue
                                :preuve "specs/p.sysreq"
                                :le "2026-12-21"
                                :lu (fingerprint-of socle id)}
                               m)]
                  (merge {:avis {:verdict :accord
                                 :le "2026-12-22"
                                 :lu (sut/digest (fingerprint-of socle id) e)}}
                         e)))
        found (fn [adopted exigences]
                (sut/findings (project {:adopte adopted
                                        :exigences exigences})
                              socle))
        depot (fn [m] {"socle_depot.sysreq" {"REQ-DPT-1" (entry "REQ-DPT-1" m)}})]
    (testing "REQ-MNT-024 a requirement held, set aside or without object conforms"
      (is (empty? (found ["socle_depot.sysreq"] (depot {}))))
      (is (empty? (found ["socle_depot.sysreq"]
                         (depot {:statut :derogation
                                 :par "REQ-SOC-2"
                                 :raison "Pourquoi"}))))
      (is (empty? (found ["socle_depot.sysreq"]
                         (depot {:statut :sans-objet
                                 :raison "Aucun code"})))))
    (testing "REQ-MNT-024 what does not conform to the socle is told"
      (is (= [["socle requirement to classify" "REQ-BIB-1 « Portable »"]]
             (found ["socle_bibliotheque.sysreq"] (depot {}))))
      (is (= [["socle requirement changed since read" "REQ-DPT-1 « Vérifié »"]]
             (found ["socle_depot.sysreq"] (depot {:lu "autre"}))))
      (is (= [["socle requirement in gap" "REQ-DPT-1 « Vérifié » - issue #67"]]
             (found ["socle_depot.sysreq"]
                    (depot {:statut :ecart
                            :issue 67}))))
      (is (= ["malformed entry of the socle registry"]
             (map first (found ["socle_depot.sysreq"] (depot {:statut :oui})))))
      (is (= [["proof of a socle requirement naming what does not exist"
               "REQ-DPT-1 « Vérifié »: a-test/no-test"]]
             (found ["socle_depot.sysreq"] (depot {:preuve "Test a-test/no-test"}))))
      (is (= [["socle requirement no longer applying" "REQ-SWB-1"]]
             (found ["socle_depot.sysreq"]
                    (assoc (depot {}) "socle_web.sysreq" {"REQ-SWB-1" (entry "REQ-SWB-1" {})}))))
      (is (= [["socle requirement moved" "REQ-DPT-1 is now in socle_depot.sysreq"]]
             (found ["socle_depot.sysreq"]
                    {"socle_application.sysreq" {"REQ-DPT-1" (entry "REQ-DPT-1" {})}})))
      (is (= [["not a file of the socle" "socle_inconnu.sysreq"]]
             (found ["socle_depot.sysreq" "socle_inconnu.sysreq"] (depot {}))))
      (is (= ["file of the socle without its includes" "socle requirement to classify"]
             (map first (found ["socle_depot.sysreq" "socle_vieux.sysreq"] (depot {})))))
      (let [p (project {:adopte ["socle_depot.sysreq"]
                        :exigences (depot {})})]
        (spit (str (fs/path p "specs" "p.prd")) (str "socle" ":REQ-ZZZ-9"))
        (is (= [["cited, not in the socle" "REQ-ZZZ-9 in specs/p.prd"]] (sut/findings p socle)))))
    (testing "REQ-MNT-034 a requirement without an agreement that holds is told"
      (is (= [["socle requirement never reviewed" "1 - REQ-DPT-1"]]
             (found ["socle_depot.sysreq"] (depot {:avis nil}))))
      (is (= [["socle requirement changed since its review" "1 - REQ-DPT-1"]]
             (found ["socle_depot.sysreq"]
                    (depot {:avis {:verdict :accord
                                   :lu "autre"}})))))
    (testing
      "REQ-MNT-024 without registry, or with a socle not readable, nothing is supposed conform"
      (is (= [["no conformity registry to the socle" "specs/socle.edn"]]
             (sut/findings (project nil) socle)))
      (is (= [["socle not readable" "/nonexistent"]]
             (sut/findings (project {:adopte ["socle_depot.sysreq"]}) "/nonexistent"))))))

(deftest digest-test
  (testing "REQ-MNT-034 an opinion holds until what was judged changes"
    (let [held {:statut :tenue
                :raison "R"
                :preuve "P"}
          same? (fn [a b] (= (sut/digest "f" a) (sut/digest "f" b)))]
      (is (same? held (assoc held :preuve "Q" :le "2026-12-27")) "the proof of a reason given")
      (is (not (same? held (assoc held :raison "S"))))
      (is (not (same? held (assoc held :statut :ecart :issue 1))))
      (is (not (same? {:statut :tenue
                       :preuve "P"}
                      {:statut :tenue
                       :preuve "Q"})))
      (is (not= (sut/digest "f" held) (sut/digest "g" held)) "the rule itself"))))

(deftest opinion-findings-test
  (let [judged (fn [short opinion]
                 {:short short
                  :label (str "« " short " »")
                  :fingerprint "f"
                  :opinion opinion})
        opinion (fn [verdict lu]
                  {:verdict verdict
                   :lu lu})]
    (testing "REQ-MNT-034 an agreement that holds is not told"
      (is (empty? (sut/opinion-findings "choice" [(judged "A" (opinion :accord "f"))]))))
    (testing
      "REQ-MNT-034 those not reviewed, and those changed since, are counted, the first ones named"
      (is (= [["choice never reviewed" "7 - 1, 2, 3, 4, 5 and 2 more"]
              ["choice changed since its review" "2 - A, B"]]
             (sut/opinion-findings "choice"
                                   (concat (map #(judged (str %) nil) (range 1 8))
                                           [(judged "A" (opinion :accord "x"))
                                            (judged "B" (opinion :refus "x"))])))))
    (testing "REQ-MNT-034 each one refused is told, with its comment"
      (is (= [["choice refused" "« A »: à revoir"] ["choice refused" "« B »"]]
             (sut/opinion-findings "choice"
                                   [(judged "A"
                                            (assoc (opinion :refus "f") :commentaire "à revoir\n"))
                                    (judged "B" (opinion :refus "f"))]))))))

(deftest entry-to-write-test
  (let [req {:title "Vérifié"
             :fingerprint "abc"}]
    (testing "REQ-MNT-019 the entry of a new requirement offers its proof"
      (is (str/includes? (sut/entry-to-write "REQ-DPT-1" req "2026-12-21")
                         ":tenue avec :preuve \"…\"")))
    (testing "REQ-MNT-019 a requirement changed keeps its proof"
      (is
       (=
        "\"REQ-DPT-1\" {:titre \"Vérifié\" :statut :tenue :preuve \"LICENSE.md\" :le \"2026-12-21\" :lu \"abc\"}"
        (sut/entry-to-write "REQ-DPT-1"
                            (assoc req :statut :tenue :preuve "LICENSE.md")
                            "2026-12-21"))))
    (testing "REQ-MNT-019 one held without proof is told to give it"
      (is (str/ends-with? (sut/entry-to-write "REQ-DPT-1" (assoc req :statut :tenue) "2026-12-21")
                          "; :preuve \"…\" à donner")))))

(deftest pending-markdown-test
  (let [socle (socle-repo)
        reviewed (sut/review (sut/socle-requirements socle ["socle_depot.sysreq"])
                             {:exigences {"socle_ancien.sysreq" {"REQ-OLD-1" {:statut :tenue
                                                                              :le "2026-12-01"
                                                                              :lu "x"}}}}
                             #{})
        md (sut/pending-markdown socle "2026-12-21" reviewed)]
    (testing "REQ-MNT-019 the list to classify gives each requirement with its text, one box each"
      (is (str/includes? md "## À classer"))
      (is (str/includes?
           md
           "- [ ] **REQ-DPT-1** « Vérifié » (`socle_depot.sysreq`), dans le socle depuis le"))
      (is (str/includes? md "Le projet doit être vérifié."))
      (testing "with the entry to write, its status to choose"
        (is (str/includes? md "Sous `\"socle_depot.sysreq\"`"))
        (is (str/includes? md
                           (str
                            "\"REQ-DPT-1\" {:titre \"Vérifié\" :statut :? :le \"2026-12-21\" :lu \""
                            (fingerprint-of socle "REQ-DPT-1")
                            "\"}"))))
      (is (str/includes? md "## Plus applicables"))
      (is (str/includes? md "**REQ-OLD-1**, classée tenue le 2026-12-01")))
    (is (nil? (sut/pending-markdown socle
                                    "2026-12-21"
                                    {:to-classify []
                                     :changed []
                                     :gone []}))
        "Nothing pending")))
