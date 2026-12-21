(ns auto-build.tasks.socle-test
  (:require
   [auto-build.tasks.socle  :as sut]
   [auto-build.test-helpers :as th]
   [babashka.fs             :as fs]
   [clojure.string          :as str]
   [clojure.test            :refer [deftest is testing]]))

(deftest references-test
  (is (= #{"REQ-CHD-11" "AC-901-01"}
         (sut/references
          "source \"socle:REQ-CHD-11, socle:AC-901-01 ; auto-opti:REQ-EXE-2 ; REQ-XYZ-1\""))))

(deftest definitions-test
  (is (= #{"REQ-AFF-1" "FEAT-901" "US-901" "AC-901-01"}
         (sut/definitions (str/join "\n"
                                    ["  REQ-AFF-1 \"Choix du mode d'affichage\" : ubiquitous"
                                     "    source \"AC-901-01\""
                                     "  feature FEAT-901 \"Modes d'affichage\" {"
                                     "      US-901 \"En tant qu'utilisateur\""
                                     "          AC-901-01 \"Je peux choisir\""])))))

(defn- socle-repo
  "A socle repository defining REQ-AAA-1."
  []
  (let [dir (th/git-repo)]
    (spit (str (fs/path dir "socle_commun.sysreq")) "  REQ-AAA-1 \"Une exigence\" : ubiquitous\n")
    (th/git dir "add" ".")
    (th/git dir "commit" "-q" "-m" "REQ-AAA-1")
    dir))

(defn- project
  "A project whose specs cite `text`."
  [text]
  (let [dir (th/git-repo)]
    (fs/create-dirs (fs/path dir "specs"))
    (spit (str (fs/path dir "specs" "p.sysreq")) text)
    dir))

(deftest check-references-test
  (let [socle (socle-repo)]
    (testing "REQ-MNT-013 an id cited and defined in the main of the socle passes"
      (let [printed (atom [])]
        (is (nil? (sut/check (th/recording-printers printed)
                             (project "source \"socle:REQ-AAA-1\"")
                             socle)))
        (is (th/printed? printed :normalln "1 requirement(s) of the socle cited"))))
    (testing
      "REQ-MNT-013 an id missing from the main of the socle fails, naming it and the file citing it"
      (let [printed (atom [])]
        (is (= 1
               (sut/check (th/recording-printers printed)
                          (project "socle:REQ-AAA-1 socle:REQ-AAA-2")
                          socle)))
        (is (th/printed? printed :errorln "socle:REQ-AAA-2` is cited in specs/p.sysreq"))
        (is (not (th/printed? printed :errorln "REQ-AAA-1")))))
    (testing "A project citing nothing, with no submodule, does not read the socle"
      (let [printed (atom [])]
        (is (nil?
             (sut/check (th/recording-printers printed) (project "no reference") "/nonexistent")))
        (is (th/printed? printed :normalln "No reference to the socle"))))
    (testing
      "REQ-MNT-015 a socle that can't be read is told, nothing is checked, the check does not fail"
      (let [printed (atom [])]
        (is (nil? (sut/check (th/recording-printers printed)
                             (project "socle:REQ-AAA-2")
                             "/nonexistent")))
        (is (th/printed? printed :normalln "Can't read /nonexistent"))))))

(defn- app-pinning
  "An application with the socle as submodule, pinned on `sha`."
  [sha]
  (let [dir (th/git-repo)]
    (spit
     (str (fs/path dir ".gitmodules"))
     "[submodule \"socle\"]\n\tpath = socle\n\turl = git@github.com:hephaistox/auto-socle.git\n")
    (th/git dir "update-index" "--add" "--cacheinfo" (str "160000," sha ",socle"))
    (th/git dir "add" ".gitmodules")
    (th/git dir "commit" "-q" "-m" "socle")
    dir))

(deftest check-submodule-test
  (let [socle (socle-repo)
        pinned (first (th/git socle "rev-parse" "HEAD"))
        app (app-pinning pinned)]
    (is (= pinned (sut/submodule-pin app)))
    (is (nil? (sut/submodule-pin (project ""))) "No submodule, no pin")
    (testing "REQ-MNT-014 a submodule on the main of the socle is told so"
      (let [printed (atom [])]
        (is (nil? (sut/check (th/recording-printers printed) app socle)))
        (is (th/printed? printed :normalln "on the main of the socle"))))
    (testing
      "REQ-MNT-014 a submodule behind the main of the socle is told with the commits it lacks, without failing"
      (spit (str (fs/path socle "socle_web.sysreq")) "  REQ-BBB-1 \"Une autre\" : ubiquitous\n")
      (th/git socle "add" ".")
      (th/git socle "commit" "-q" "-m" "REQ-BBB-1 ajoutée")
      (let [printed (atom [])]
        (is (nil? (sut/check (th/recording-printers printed) app socle)))
        (is (th/printed? printed :normalln "1 commit(s) behind the main of the socle"))
        (is (th/printed? printed :normalln "REQ-BBB-1 ajoutée"))))))
