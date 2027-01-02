(ns auto-build.tasks.dev-test
  "Development tasks."
  (:require
   [auto-build.tasks.clean  :as clean]
   [auto-build.tasks.repl   :as repl]
   [auto-build.test-helpers :as th]
   [babashka.fs             :as fs]
   [babashka.process        :as p]
   [clojure.string          :as str]
   [clojure.test            :refer [deftest is testing]]))

(defn- shell-cmds
  "Runs `f` with `babashka.process/shell` recording its command and exiting with `exit`. Returns the commands."
  [exit f]
  (let [cmds (atom [])]
    (with-redefs [p/shell (fn [_opts & cmd] (swap! cmds conj (vec cmd)) {:exit exit})] (f))
    @cmds))

(deftest repl-test
  (testing
    "REQ-DEV-001 A clojure REPL is started with the project aliases and :repl, on a free port"
    (let [printed (atom [])
          res (atom nil)
          mark (str "-J-Dauto-build.repl=" (fs/canonicalize ".")
                    "|" (.pid (java.lang.ProcessHandle/current)))]
      (is (= [["clojure" mark "-M:a:b:repl"]]
             (shell-cmds
              3
              #(reset! res (repl/repl* (th/recording-printers printed) "." [":a" ":b"])))))
      (is (= 3 @res) "Its exit code")
      (is (th/printed? printed :normalln (str "`clojure " mark " -M:a:b:repl`"))
          "The command is printed first")))
  (testing
    "REQ-DEV-018 A REPL of the clone whose command is over is left; one in use, or of another clone, is not"
    (let [arguments (fn [dir pid]
                      ["-cp" "x" (str "-Dauto-build.repl=" (fs/canonicalize dir) "|" pid) "main"])]
      (is (repl/left? "." (arguments "." 12) {:pid 1}))
      (is (not (repl/left? "." (arguments "." 12) {:pid 12})))
      (is (not (repl/left? "."
                           (arguments "." 12)
                           {:pid 13
                            :arguments (arguments "." 12)}))
          "What a REPL starts")
      (is (not (repl/left? "." (arguments "src" 12) {:pid 1})))
      (is (not (repl/left? "." ["-cp" "x"] {:pid 1})))
      (is (not (repl/left? "." nil nil)))))
  (testing "REQ-DEV-018 Only the REPL left in the clone is stopped"
    (let [dir (str (th/temp-dir))
          start
          (fn [pid]
            (p/process
             ["sh" "-c" "sleep 60; true" (str "-Dauto-build.repl=" (fs/canonicalize dir) "|" pid)]))
          mine (start (.pid (java.lang.ProcessHandle/current)))
          left (start 0)]
      (repl/stop-left! (th/recording-printers (atom [])) dir)
      (is (not (p/alive? left)))
      (is (p/alive? mine))
      (p/destroy-tree mine)))
  (testing
    "REQ-DEV-002 With -e, the :repl alias to add is printed instead, and the task ends with 0"
    (with-redefs [repl/cli-opts {:options {:example true}}]
      (let [res (atom nil)
            out (with-out-str
                  (reset! res
                    (repl/repl (th/recording-printers (atom [])) "." {:name "repl"} [":a"] 7001)))]
        (is (= 0 @res))
        (is (every? #(str/includes? out %)
                    [".clojure/deps.edn" "cider-nrepl" "nrepl/nrepl" "refactor-nrepl"]))))))

(deftest clean-test
  (testing "REQ-DEV-006 The files then the directories are removed, missing ones don't fail"
    (let [dir (th/temp-dir)]
      (spit (str (fs/path dir "a.tmp")) "a")
      (fs/create-dirs (fs/path dir ".cpcache" "sub"))
      (is (= :success
             (:status (clean/clean* (th/recording-printers (atom []))
                                    dir
                                    ["a.tmp" "missing.tmp"]
                                    [".cpcache" "missing-dir"]))))
      (is (empty? (fs/list-dir dir))))))

(deftest copy-test
  (let [root (th/temp-dir)
        project (str (fs/path root "landing"))]
    (fs/create-dirs (fs/path root "auto_core" "docs"))
    (fs/create-dirs project)
    (spit (str (fs/path root "auto_core" ".zprintrc")) "zprint")
    (spit (str (fs/path root "auto_core" "docs" "duck.png")) "duck")
    (spit (str (fs/path project "ext_src.edn"))
          (pr-str {'com.github.hephaistox/auto-core {:files [".zprintrc"
                                                             "docs/duck.png"
                                                             ["docs/duck.png" "img/logo.png"]
                                                             "missing.md"
                                                             "tool-versions.env"
                                                             "LICENSE"]}}))
    (spit (str (fs/path root "auto_core" "LICENSE")) "license")
    (spit (str (fs/path root "auto_core" "tool-versions.env")) "# Shared\nBB_VERSION=2\n")
    (spit (str (fs/path project "tool-versions.env"))
          "# Shared\nBB_VERSION=1\n# Of the project\nCHROME_VERSION=3\n")
    (let
      [{:keys [out err exit]}
       (th/run-bb
        project
        "(require '[auto-build.tasks.copy :as c] '[auto-build.echo :refer [level1-header]])
                                    (c/run level1-header \"ext_src.edn\")")]
      (testing
        "REQ-DEV-007 Each listed file is copied from the sibling project to the same path, or to the target"
        (is (= "zprint" (slurp (str (fs/path project ".zprintrc")))))
        (is (= "duck" (slurp (str (fs/path project "docs" "duck.png")))))
        (is (= "duck" (slurp (str (fs/path project "img" "logo.png")))))
        (is (= "# Shared\nBB_VERSION=2\n# Of the project\nCHROME_VERSION=3\n"
               (slurp (str (fs/path project "tool-versions.env"))))
            "an env file keeps the variables only the project sets"))
      (testing
        "REQ-DEV-009 A failing copy names the source and the target, and the next files are copied"
        (is (str/includes? out
                           "Error when copying file `../auto_core/missing.md` into `missing.md`"))
        (is (= "license" (slurp (str (fs/path project "LICENSE")))))
        (is (= 1 exit) "the task fails, whatever the project does of what it returns")
        (is (str/includes? err "1 file(s) not copied: ../auto_core/missing.md")))
      (testing
        "REQ-DEV-007 REQ-DEV-009 A copy of every file succeeds, one from a missing project fails"
        (let
          [copy-of
           (fn [alias]
             (spit (str (fs/path project "ext_src.edn")) (pr-str {alias {:files ["LICENSE"]}}))
             (:exit
              (th/run-bb
               project
               "(require '[auto-build.tasks.copy :as c] '[auto-build.echo :refer [level1-header]])
                           (c/run level1-header \"ext_src.edn\")")))]
          (is (= 0 (copy-of 'com.github.hephaistox/auto-core)))
          (is (= 1 (copy-of 'com.github.hephaistox/auto-web)))))))
  (testing "REQ-DEV-008 A missing or invalid copy file is reported, nothing is copied"
    (let [dir (th/temp-dir)]
      (spit (str (fs/path dir "invalid.edn")) "{:a")
      (doseq
        [[f msg] [["missing.edn" "File `missing.edn` not found"]
                  ["invalid.edn" "File `invalid.edn` is not a valid edn"]]
         :let
         [{:keys [out exit]}
          (th/run-bb
           dir
           (str
            "(require '[auto-build.tasks.copy :as c] '[auto-build.echo :refer [level1-header]])
                       (c/run level1-header \""
            f
            "\")"))]]
        (is (str/includes? out msg))
        (is (= 1 exit))))))
