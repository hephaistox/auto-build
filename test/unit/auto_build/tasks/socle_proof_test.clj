(ns auto-build.tasks.socle-proof-test
  (:require
   [auto-build.tasks.socle-proof :as sut]
   [auto-build.test-helpers      :as th]
   [babashka.fs                  :as fs]
   [clojure.string               :as str]
   [clojure.test                 :refer [deftest is testing use-fixtures]]))

(deftest flaw-test
  (testing "REQ-MNT-018 a requirement held gives its proof"
    (is (re-find #":preuve" (sut/flaw nil)))
    (is (re-find #":preuve" (sut/flaw " ")))
    (is (re-find #":preuve" (sut/flaw 12)))
    (is (nil? (sut/flaw "LICENSE.md"))))
  (testing "REQ-MNT-018 a rereading gives its date"
    (is (re-find #"without its date" (sut/flaw "Relecture de src/")))
    (is (re-find #"without its date" (sut/flaw "bb lint ; relecture : aucun innerHTML")))
    (is (nil? (sut/flaw "Relecture du 2026-12-23 de src/")))
    (is (nil? (sut/flaw "Le fichier témoin est relu en ligne"))
        "A task rereading is no rereading")))

(deftest cited-test
  (let [files (comp :files sut/cited)
        tests (comp (partial map :cited) :tests sut/cited)]
    (testing "REQ-MNT-033 the files a proof names"
      (is
       (=
        ["src/a/b.clj" "release.yml" ".github/tool-versions.env" "README.org"]
        (files
         "src/a/b.clj, release.yml ; .github/tool-versions.env (README.org, relu le 2026-12-23).")))
      (is (= ["a.cljc" "b.clj"] (files "a.cljc/controls et b.clj:refresher")))
      (is (= ["proof.js"] (files "chargé par ./proof.js"))))
    (testing "REQ-MNT-033 what only looks like a file is not one"
      (is (empty?
           (files "Node.js, w3.org, https://a.fr/b.html, *_test.clj, footer.{fr,en}.html, 0.0.8"))))
    (testing "REQ-MNT-033 the tests a proof names, by namespace or by file"
      (is (= ["ci-test/a-test" "tasks.b-test/ok?" "c_test.clj:d-test" "x/e_test.cljc/f-test"]
             (tests
              "ci-test/a-test, tasks.b-test/ok? ; c_test.clj:d-test et x/e_test.cljc/f-test."))))
    (testing "A function is not a test" (is (empty? (tests "handler.clj:wrap, a.b/c"))))))

(deftest names-another-project-test
  (is (sut/names-another-project? "agora" "limits.cljc d'auto-core"))
  (is (sut/names-another-project? "agora" "Vigie, src/vigie/targets.clj"))
  (is (sut/names-another-project? "agora" "hephaistox/box63, a.clj"))
  (is (not (sut/names-another-project? "agora" "src/agora/a.clj")))
  (is (not (sut/names-another-project? "agora" "test a-test/b d'auto-build"))
      "auto-build is at hand")
  (is (not (sut/names-another-project? "auto_network_design" "auto-network-design, a.clj"))
      "The project itself"))

(use-fixtures :each th/socle-at-hand)

(deftest missing-test
  (let [dir (th/temp-dir)
        socle (th/temp-dir)
        write! (fn [root path content]
                 (fs/create-dirs (fs/parent (fs/path root path)))
                 (spit (str (fs/path root path)) content))
        _ (write! dir "src/a/b.clj" "(ns a.b)")
        _ (write! dir ".gitignore" "target/\n")
        _ (write! dir
                  "test/unit/a/b_test.clj"
                  "(deftest one-test) (defspec ^:long two-property 10) (call three-test)")
        _ (write! socle "socle_depot.sysreq" "")
        sources (sut/sources dir socle)
        missing (partial sut/missing dir sources)]
    (testing "REQ-MNT-033 what exists is not told, a file may be named by the end of its path"
      (is
       (empty?
        (missing
         "src/a/b.clj, b.clj, a/b_test.clj, b-test/one-test, a.b-test/two-property, b_test.clj:one-test"))))
    (testing "REQ-MNT-033 a file or a test that does not exist is told"
      (is (= ["src/a/c.clj" "xb.clj" "b-test/three-test" "z-test/one-test"]
             (missing "src/a/c.clj, xb.clj, b.clj, b-test/three-test, z-test/one-test"))))
    (testing "REQ-MNT-033 the socle and the running auto-build are at hand too"
      (is (empty? (missing "socle_depot.sysreq ; socle-proof-test/missing-test d'auto-build")))
      (is (= ["socle-proof-test/gone-test"] (missing "socle-proof-test/gone-test d'auto-build"))))
    (testing "REQ-MNT-033 a file built, or of another project, is not told"
      (is (empty? (missing "target/mesures.json")))
      (is (empty? (missing "limits.cljc d'auto-core"))))
    (testing "A project git does not read has nothing said missing"
      (let [no-repo "/nonexistent"]
        (is (nil? (sut/sources no-repo socle)))
        (is (empty? (sut/missing no-repo nil "src/a/c.clj")))))
    (is (str/ends-with? (first (last sources)) (str (fs/file-name (fs/cwd)))))))
