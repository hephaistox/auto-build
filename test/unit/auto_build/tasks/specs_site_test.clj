(ns auto-build.tasks.specs-site-test
  (:require
   [auto-build.tasks.docs       :as build-docs]
   [auto-build.tasks.specs-site :as sut]
   [auto-build.test-helpers     :as th]
   [babashka.fs                 :as fs]
   [clojure.string              :as str]
   [clojure.test                :refer [deftest is testing]]
   [nextjournal.markdown        :as md]))

(def opts
  {:lang "fr"
   :site-title "Socle"})

(defn- project
  "A temporary project with `models`, `{path markdown}`."
  [models]
  (let [dir (th/temp-dir)]
    (doseq [[path text] models]
      (fs/create-dirs (fs/parent (fs/path dir path)))
      (spit (fs/file dir path) text))
    dir))

(defn- site
  "Writes the site of the project `dir`, its models being already in markdown. Returns `[exit-code printed]`."
  [dir site-opts]
  (let [printed (atom [])]
    (th/with-no-cli-args [sut/cli-opts]
                         (with-redefs [build-docs/specy-md-cmd
                                       (fn [file md-file] ["cp" file md-file])]
                           [(sut/specs-site (th/recording-printers printed)
                                            dir
                                            {:name "specs-site"}
                                            (merge opts site-opts))
                            printed]))))

(deftest page-ids-test
  (is (= {"EX-A-001" "a.html"
          "FEAT-901" "a.html"}
         (sut/page-ids "a.html"
                       (md/parse
                        "# Bloc\n\n## EX-A-001 Un\n\nVoir EX-A-002\n\n## feature FEAT-901 Deux")))
      "Only what a heading defines, not what a text names"))

(deftest model-page-test
  (let [page (sut/model-page
              opts
              {"EX-A-001" "a.html"
               "EX-B-001" "b.html"}
              "Exigences"
              (md/parse (str "## EX-A-001 Un titre\n\n"
                             "**Priority:** must\n**Depends on:** EX-B-001, EX-X-009\n\n"
                             "Dans test/<sorte>/ & ailleurs\n\n<script>alert(1)</script>\n")))]
    (testing "REQ-DOC-012 A requirement has a stable address, its identifier"
      (is (str/includes? page "id=\"EX-A-001\""))
      (is (str/includes? page "<a href=\"#EX-A-001\">EX-A-001 Un titre</a>")))
    (testing
      "REQ-DOC-012 An identifier leads to its definition, in another page too; an unknown one stays a text"
      (is (str/includes? page "<a href=\"b.html#EX-B-001\">EX-B-001</a>, EX-X-009")))
    (testing "A field per line" (is (str/includes? page "must<br>")))
    (testing "The text of a model is never read as html"
      (is (str/includes? page "test/&lt;sorte&gt;/ &amp; ailleurs"))
      (is (not (str/includes? page "<script"))))
    (testing "The language and the title are those of the project"
      (is (str/includes? page "<html lang=\"fr\">"))
      (is (str/includes? page "<title>Exigences — Socle</title>")))))

(deftest specs-site-test
  (testing "REQ-DOC-012 A page per model of the directory asked, and an index leading to each"
    (let [dir (project {"a.prd" "---\nspecy: prd\n---\n# product A\n"
                        "b.sysreq" "# requirements B\n"
                        "target/site/old.html" "old"})]
      (is (= 0
             (first (site dir
                          {:specs-dir "."
                           :target-dir "target/site"}))))
      (is (= ["a-prd.html" "b-sysreq.html" "index.html"]
             (sort (map fs/file-name (fs/list-dir (fs/path dir "target/site")))))
          "The previous pages are removed")
      (is (str/includes? (slurp (fs/file dir "target/site/index.html"))
                         "<a href=\"a-prd.html\">Spécification : fiche produit (a.prd)</a>"))))
  (testing "The models are read in specs by default"
    (let [dir (project {"specs/a.prd" "# product A\n"})]
      (is (= 0 (first (site dir {:target-dir "out"}))))
      (is (fs/exists? (fs/path dir "out/a-prd.html")))))
  (testing
    "REQ-DOC-013 Without model, or with one which can't be converted, it fails and writes nothing"
    (let [dir (project {"README.md" ""})
          [exit-code printed] (site dir {:target-dir "out"})]
      (is (= 1 exit-code))
      (is (th/printed? printed :errorln "No Specy model"))
      (is (not (fs/exists? (fs/path dir "out")))))
    (let [dir (project {"specs/a.prd" "# product A\n"
                        "out/index.html" "previous"})]
      (th/with-no-cli-args [sut/cli-opts]
                           (with-redefs [build-docs/specy-md-cmd (constantly ["false"])]
                             (is (= 1
                                    (sut/specs-site (th/recording-printers (atom []))
                                                    dir
                                                    {:name "specs-site"}
                                                    (assoc opts :target-dir "out"))))))
      (is (= "previous" (slurp (fs/file dir "out/index.html")))))))
