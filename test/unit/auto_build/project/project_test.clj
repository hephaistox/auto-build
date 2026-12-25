(ns auto-build.project.project-test
  "Configuration files and git repositories of a project."
  (:require
   [auto-build.os.edn-utils    :as edn-utils]
   [auto-build.project.cfg-mgt :as cfg-mgt]
   [auto-build.project.deps    :as deps]
   [auto-build.test-helpers    :as th]
   [babashka.fs                :as fs]
   [clojure.edn                :as edn]
   [clojure.string             :as str]
   [clojure.test               :refer [deftest is testing]]))

(defn- project
  "A temporary project with a `bb.edn` and a `deps.edn` holding `bb` and `deps-edn`."
  [bb deps-edn]
  (let [dir (th/temp-dir)]
    (spit (str (fs/path dir "bb.edn")) (pr-str bb))
    (spit (str (fs/path dir "deps.edn")) (pr-str deps-edn))
    dir))

(def sha "51070f5793bd5c3526a1d5812ac9ded1bfceafeb")

(defn- modified-time [dir file] (fs/last-modified-time (fs/path dir file)))

(deftest update-edn-test
  (let [printers (th/recording-printers (atom []))]
    (testing "REQ-PRJ-004 A deps.edn is rewritten only when its content changes"
      (let [dir (project {:deps {}} {:deps {'com.github.hephaistox/auto-core {:git/sha sha}}})
            before (modified-time dir "deps.edn")]
        (Thread/sleep 20)
        (is (nil? (deps/update-deps-edn printers
                                        dir
                                        [:deps 'com.github.hephaistox/auto-core :git/sha]
                                        sha)))
        (is (= before (modified-time dir "deps.edn")))
        (deps/update-deps-edn printers dir [:deps 'com.github.hephaistox/auto-core :git/sha] "new")
        (is (= "new"
               (get-in (edn/read-string (slurp (str (fs/path dir "deps.edn"))))
                       [:deps 'com.github.hephaistox/auto-core :git/sha])))))
    (testing "REQ-PRJ-012 A bb.edn is rewritten only when its content changes"
      (let [dir (project {:deps {'com.github.hephaistox/auto-build {:git/sha sha}}} {})
            before (modified-time dir "bb.edn")]
        (Thread/sleep 20)
        (is
         (nil?
          (deps/update-bb-edn printers dir [:deps 'com.github.hephaistox/auto-build :git/sha] sha)))
        (is (= before (modified-time dir "bb.edn")))
        (deps/update-bb-edn printers dir [:deps 'com.github.hephaistox/auto-build :git/sha] "new")
        (is (= "new"
               (get-in (edn/read-string (slurp (str (fs/path dir "bb.edn"))))
                       [:deps 'com.github.hephaistox/auto-build :git/sha])))))))

(def ^:private commented
  "{;; why it is here
 :deps {;; the exclusion is wanted
        com.sun.mail/jakarta.mail ^{:antq/exclude [\"2.x\"]} {:mvn/version \"1.6.8\"} ; not 2.x
        com.github.hephaistox/auto-core {:git/sha \"old\"}}
 :paths [\"src\"]}
")

(deftest update-edn-keeps-text-test
  (let [printers (th/recording-printers (atom []))
        lib 'com.github.hephaistox/auto-core]
    (doseq [[id file update] [["REQ-PRJ-004" "deps.edn" deps/update-deps-edn]
                              ["REQ-PRJ-012" "bb.edn" deps/update-bb-edn]]]
      (testing
        (str id " " file ": the comments and the metadata stay, a local pin as a published one")
        (doseq [dep [{:git/sha "new"}
                     {:local/root "../auto_core"}
                     {:git/sha "new"
                      :hephaistox/dir "../auto_core"}]]
          (let [dir (project {} {})
                f (str (fs/path dir file))]
            (spit f commented)
            (update printers dir [:deps lib] dep)
            (let [text (slurp f)
                  content (edn/read-string text)]
              (is (= dep (get-in content [:deps lib])) text)
              (doseq [kept [";; why it is here"
                            ";; the exclusion is wanted"
                            "; not 2.x"
                            "^{:antq/exclude [\"2.x\"]}"]]
                (is (str/includes? text kept) text))
              (is (= (assoc-in (edn/read-string commented) [:deps lib] dep) content)))))))))

(deftest edit-text-test
  (testing "REQ-PRJ-004 only what changes is written again"
    (is (= "{:a 1 ; one\n :b {:c 3}}"
           (edn-utils/edit-text "{:a 1 ; one\n :b {:c 2}}"
                                {:a 1
                                 :b {:c 2}}
                                {:a 1
                                 :b {:c 3}}))))
  (testing "REQ-PRJ-004 a text that can't be edited is told, to be written whole"
    (is (nil? (edn-utils/edit-text "#:a{:b 1" {:a/b 1} {:a/b 2})))))

(deftest bb-hephaistox-deps-test
  (testing "REQ-PRJ-011 The hephaistox deps of bb.edn, with their path and whether they are local"
    (is (= [{:dep-alias 'com.github.hephaistox/auto-build
             :dep {:local/root "../auto_build"}
             :path [:deps 'com.github.hephaistox/auto-build]
             :is-local? true}]
           (deps/bb-hephaistox-deps {}
                                    (project {:deps {'com.github.hephaistox/auto-build
                                                     {:local/root "../auto_build"}
                                                     'org.babashka/http-client {:mvn/version "1"}}}
                                             {}))))))

(deftest git-test
  (let [dir (th/git-repo)]
    (spit (str (fs/path dir "new.txt")) "new")
    (testing
      "REQ-PRJ-009 The modified files, the current branch and the last commit sha of a git repo"
      (let [{:keys [git-status actual-branch actual-sha]} (cfg-mgt/git-data dir)]
        (is (= ["?? new.txt"] git-status))
        (is (= "main" actual-branch))
        (is (= (first (th/git dir "rev-parse" "HEAD")) actual-sha))))
    (testing "Not a git repo" (is (nil? (cfg-mgt/git-data (th/temp-dir))))))
  (testing "REQ-PRJ-010 The subdirectories containing a git repo"
    (let [dir (th/temp-dir)]
      (doseq [d ["a" "b" "plain"]] (fs/create-dirs (fs/path dir d)))
      (th/git (str (fs/path dir "a")) "init" "-q")
      (th/git (str (fs/path dir "b")) "init" "-q")
      (is (= ["a" "b"] (cfg-mgt/local-repos dir))))))
