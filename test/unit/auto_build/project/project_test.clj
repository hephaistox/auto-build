(ns auto-build.project.project-test
  "Configuration files and git repositories of a project."
  (:require
   [auto-build.project.cfg-mgt :as cfg-mgt]
   [auto-build.project.deps    :as deps]
   [auto-build.tasks.deps      :as tasks-deps]
   [auto-build.test-helpers    :as th]
   [babashka.fs                :as fs]
   [clojure.edn                :as edn]
   [clojure.test               :refer [deftest is testing]]))

(defn- project
  "A temporary project with a `bb.edn` and a `deps.edn` holding `bb` and `deps-edn`."
  [bb deps-edn]
  (let [dir (th/temp-dir)]
    (spit (str (fs/path dir "bb.edn")) (pr-str bb))
    (spit (str (fs/path dir "deps.edn")) (pr-str deps-edn))
    dir))

(def sha "51070f5793bd5c3526a1d5812ac9ded1bfceafeb")

(deftest local-deps-check-test
  (th/with-no-cli-args
   [tasks-deps/cli-opts]
   (testing
     "REQ-PRJ-001 The deps of bb.edn, deps.edn and of each alias (:deps, :extra-deps) are examined"
     (is (= [["bb.edn"]
             ["deps.edn"]
             ["deps.edn" :aliases :a :deps]
             ["deps.edn" :aliases :b :extra-deps]]
            (map :path
                 (tasks-deps/extract-deps-to-check
                  {}
                  (project {:deps {}}
                           {:deps {}
                            :aliases {:a {:deps {'x/y {:mvn/version "1"}}}
                                      :b {:extra-deps {'x/z {:mvn/version "1"}}}}}))))))
   (testing "Without local dependency, the check passes"
     (is (nil? (tasks-deps/task (th/recording-printers (atom []))
                                (project {:deps {'com.github.hephaistox/auto-build {:git/sha sha}}}
                                         {:deps {}})))))
   (testing
     "REQ-PRJ-002 A local dependency is named with where it is declared, and the check ends with 1"
     (let [printed (atom [])]
       (is (= 1
              (tasks-deps/task (th/recording-printers printed)
                               (project {:deps {}}
                                        {:aliases {:test {:extra-deps {'x/local {:local/root
                                                                                 "../x"}}}}}))))
       (is (th/printed? printed :errorln "`x/local` refers to a local repo"))
       (is (th/printed? printed
                        :subtitle
                        "Local deps are found in [\"deps.edn\" :aliases :test :extra-deps]"))))))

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
