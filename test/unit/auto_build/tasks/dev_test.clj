(ns auto-build.tasks.dev-test
  "Development and delivery tasks."
  (:require
   [auto-build.os.cmd               :as build-cmd]
   [auto-build.tasks.clean          :as clean]
   [auto-build.tasks.delivery       :as delivery]
   [auto-build.tasks.frontend       :as frontend]
   [auto-build.tasks.heph-info      :as heph-info]
   [auto-build.tasks.repl           :as repl]
   [auto-build.tasks.repl-fe        :as repl-fe]
   [auto-build.tasks.uberjar        :as uberjar]
   [auto-build.tasks.web.css        :as css]
   [auto-build.tasks.web.dev-repl   :as dev-repl]
   [auto-build.tasks.web.prod-build :as prod-build]
   [auto-build.test-helpers         :as th]
   [babashka.fs                     :as fs]
   [babashka.process                :as p]
   [clojure.string                  :as str]
   [clojure.test                    :refer [deftest is testing]]))

(defn- shell-cmds
  "Runs `f` with `babashka.process/shell` recording its command and exiting with `exit`. Returns the commands."
  [exit f]
  (let [cmds (atom [])]
    (with-redefs [p/shell (fn [_opts & cmd] (swap! cmds conj (vec cmd)) {:exit exit})] (f))
    @cmds))

(deftest repl-test
  (testing "REQ-DEV-001 A clojure REPL is started with the project aliases and :repl, on its port"
    (let [printed (atom [])
          res (atom nil)]
      (is (= [["clojure" "-M:a:b:repl" "--port" 7001]]
             (shell-cmds 3
                         #(reset! res
                            (repl/repl* (th/recording-printers printed) "." [":a" ":b"] 7001)))))
      (is (= 3 @res) "Its exit code")
      (is (th/printed? printed :normalln "`clojure -M:a:b:repl --port 7001`")
          "The command is printed first")))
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

(defn- executed-cmds
  "Runs `f` with the steps recording their command instead of running it. Returns the commands."
  [f]
  (let [cmds (atom [])
        record (fn [res _ _ _ cmd & _] (swap! cmds conj (vec cmd)) (assoc res :status :success))]
    (with-redefs [build-cmd/execute-if-success record
                  build-cmd/execute-whateverstatus record
                  build-cmd/printing (fn [cmd & _] (swap! cmds conj (vec cmd)) {:status :success})]
      (f))
    @cmds))

(deftest watch-test
  (th/with-no-cli-args
   [frontend/cli-opts]
   (testing "REQ-DEV-003 The front REPL watches the project builds with shadow-cljs"
     (is (= [["npx" "shadow-cljs" "watch" "app" "test"]]
            (shell-cmds 0
                        #(repl-fe/repl-fe* (th/recording-printers (atom [])) "." ["app" "test"])))))
   (testing "REQ-DEV-004 The web front watch runs shadow-cljs on the named application"
     (is (= [["npx" "shadow-cljs" "watch" "app"]]
            (executed-cmds
             #(dev-repl/cljs-repl-watch* (th/recording-printers (atom [])) "." "app")))))
   (testing "REQ-DEV-005 The css watch runs Tailwind CSS from the source file to the target one"
     (is (= [["npx" "@tailwindcss/cli" "-i" "main.css" "-o" "out.css" "--watch"]]
            (executed-cmds
             #(css/css-repl-watch* (th/recording-printers (atom [])) "." "main.css" "out.css")))))
   (testing "REQ-DEV-012 The ClojureScript watch of an application ends with 1 when it fails"
     (is (= [["npx" "shadow-cljs" "watch" "app"]]
            (executed-cmds #(frontend/repl-cljs (th/recording-printers (atom [])) "." "app"))))
     (with-redefs [build-cmd/execute-if-success (fn [res & _] (assoc res :status :cmd-failed))]
       (is (= 1 (frontend/repl-cljs (th/recording-printers (atom [])) "." "app")))))))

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
      [{:keys [out]}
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
        (is (= "license" (slurp (str (fs/path project "LICENSE"))))))))
  (testing "REQ-DEV-008 A missing or invalid copy file is reported, nothing is copied"
    (let [dir (th/temp-dir)]
      (spit (str (fs/path dir "invalid.edn")) "{:a")
      (doseq [[f msg] [["missing.edn" "File `missing.edn` not found"]
                       ["invalid.edn" "File `invalid.edn` is not a valid edn"]]]
        (is
         (str/includes?
          (:out
           (th/run-bb
            dir
            (str
             "(require '[auto-build.tasks.copy :as c] '[auto-build.echo :refer [level1-header]])
                                                  (c/run level1-header \""
             f
             "\")")))
          msg))))))

(deftest heph-info-test
  (th/with-no-cli-args
   [heph-info/cli-opts]
   (testing
     "REQ-DEV-011 The versions of java, the clojure CLI, babashka, clj-kondo, zprint and fd, then 0"
     (let [res (atom nil)
           out (with-out-str (reset! res (heph-info/heph-info (th/recording-printers (atom []))
                                                              {:name "heph-info"}
                                                              ".")))]
       (is (= 0 @res))
       (is (every? #(str/includes? out (str %)) [:java :clj-cli :bb :clj-kondo :zprint :fd]))
       (is (str/includes? out "babashka v"))))))

(deftest delivery-test
  (th/with-no-cli-args
   [prod-build/cli-opts]
   (testing
     "REQ-LVR-001 The uberjar: target emptied, built with the project build, committed in a master repo"
     (is (= [["rm" "-fr" "target"] ["clojure" "-T:build" "compile-jar" ":target-dir" "target"]]
            (with-redefs [delivery/local-repo (fn [res & _] res)]
              (executed-cmds #(uberjar/uberjar* (th/recording-printers (atom [])) "." "target"))))))
   (testing
     "REQ-LVR-002 The web uberjar: previous builds removed, npm installed, front released, uberjar built"
     (is (= [["rm" "-fr" "target"]
             ["rm" "-fr" "resources/public/js"]
             ["npm" "install"]
             ["npx" "shadow-cljs" "release" "app"]
             ["clojure" "-T:uberjar" ":target-dir" "target"]]
            (let [dir (th/temp-dir)]
              (spit (str (fs/path dir "shadow-cljs.edn"))
                    (pr-str {:builds {:app {:output-dir "resources/public/js"}}}))
              (executed-cmds
               #(frontend/uberjar* (th/recording-printers (atom [])) dir "app" "target"))))))
   (testing
     "REQ-LVR-003 The uberjar is committed with the hosting remote, and pushed replacing the deployed one"
     (let [target (th/temp-dir)
           hosting (str (fs/path (th/temp-dir) "hosting.git"))
           printers (th/recording-printers (atom []))]
       (th/git "." "init" "-q" "--bare" "-b" "master" hosting)
       (spit (str (fs/path target "app.jar")) "jar")
       (th/git target "init" "-q" "-b" "master")
       (th/git target "config" "user.name" "test")
       (th/git target "config" "user.email" "test@example.invalid")
       (is (= :success
              (:status (-> {:status :success}
                           (delivery/local-repo printers target nil hosting)
                           (delivery/push printers target nil)))))
       (is (= ["app.jar"] (th/git hosting "ls-tree" "--name-only" "master")))))
   (testing
     "REQ-LVR-004 REQ-NFR-007 Without the deployment url variable, it is named, nothing built, and 3"
     (let [printed (atom [])]
       (is (= 3
              (prod-build/build (th/recording-printers printed)
                                "." {:name "prod-build"}
                                ":uberjar" ["app"]
                                "AUTO_BUILD_TEST_UNDEFINED_URL" "target")))
       (is (th/printed? printed :errorln "`AUTO_BUILD_TEST_UNDEFINED_URL`"))
       (is (empty? (th/printed-by printed :subtitle)) "Nothing is built")))
   (testing
     "REQ-LVR-005 The production build: cleaned, fronts released, uberjar built with the aliases, committed"
     (let [repos (atom [])]
       (with-redefs [delivery/local-repo
                     (fn [res _ target _ url] (swap! repos conj [target url]) res)]
         (is (= [["rm" "-fr" "resources/public/js/compiled" "target"]
                 ["npx" "shadow-cljs" "release" "app"]
                 ["rm" "-fr" "target"]
                 ["clojure" "-T:uberjar" :production-dir "'\"target\"'"]]
                (executed-cmds #(prod-build/build* (th/recording-printers (atom []))
                                                   "."
                                                   [":uberjar"]
                                                   ["app"]
                                                   "url"
                                                   "target")))))
       (is (= [["target" "url"]] @repos))))))
