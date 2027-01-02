(ns auto-build.project.chantier-test
  "The chantier mode, on temporary directories; no `clojure` is started."
  (:require
   [auto-build.project.chantier :as sut]
   [auto-build.tasks.repl       :as repl]
   [auto-build.tasks.socle      :as socle]
   [auto-build.test-helpers     :as th]
   [babashka.fs                 :as fs]
   [babashka.process            :as p]
   [clojure.edn                 :as edn]
   [clojure.string              :as str]
   [clojure.test                :refer [deftest is testing use-fixtures]]))

;; `bb la` runs these tests out of any chantier, by the environment: they set theirs themselves
(use-fixtures :each (fn [f] (with-redefs [sut/outside? (constantly false)] (f))))

(def core 'com.github.hephaistox/auto-core)

(def app 'com.github.hephaistox/app)

(defn- write
  [dir file content]
  (let [f (fs/path dir file)]
    (fs/create-dirs (fs/parent f))
    (spit (str f) (if (string? content) content (pr-str content)))))

(defn- root
  "A directory holding the clones `app`, `auto_core`, `auto_build` and `socle`, and the `chantier.edn` `content`, none
  when `nil`."
  [content]
  (let [dir (str (fs/canonicalize (th/temp-dir)))]
    (write dir
           "app/deps.edn"
           {:deps {core {:git/sha "abc"
                         :exclusions '[fipp/fipp]}}})
    (write dir "app/shadow-cljs.edn" {:deps {:aliases [:cljs]}})
    (doseq [d ["app/src/deep" "auto_core" "auto_build" "engine" "site" "socle"]]
      (fs/create-dirs (fs/path dir d)))
    (when content (write dir "chantier.edn" content))
    dir))

(def content
  {:projects {core "auto_core"
              app "app"
              sut/auto-build-lib "auto_build"}
   :socle "socle"})

(defn- in [root & path] (str (apply fs/path root path)))

(defn- quietly
  "`[result err]`: what `f` returns, and what it writes on the error stream."
  [f]
  (let [err (java.io.StringWriter.) res (binding [*err* err] (f))] [res (str err)]))

(defn- override-deps
  [[_ sdeps edn]]
  (is (= "-Sdeps" sdeps))
  (get-in (edn/read-string edn) [:aliases sut/local-alias :override-deps]))

(deftest find-file-test
  (testing "REQ-DEV-011 The chantier is the one of the nearest directory going up"
    (let [dir (root content)]
      (is (= (in dir "chantier.edn") (sut/find-file (in dir "app" "src" "deep"))))
      (write dir "app/chantier.edn" {:socle "../socle"})
      (is (= (in dir "app" "chantier.edn") (sut/find-file (in dir "app" "src" "deep")))))
    (let [one (root content)
          other (root {:socle "socle"})]
      (is (= {:file (in other "chantier.edn")
              :projects {}
              :socle (in other "socle")}
             (sut/chantier (in other "app")))
          "Two clones, two chantiers")
      (is (= (in one "socle") (:socle (sut/chantier (in one "app")))))))
  (testing "REQ-SHP-014 a delivery is out of the chantier"
    (let [dir (root content)]
      (with-redefs [sut/outside? (constantly true)] (is (nil? (sut/find-file (in dir "app")))))))
  (testing "REQ-DEV-011 Without it, the commands are unchanged and the socle is not local"
    (let [dir (in (root nil) "app")
          cmd ["clojure" "-M:test"]
          npx ["npx" "shadow-cljs" "watch" "app"]]
      (is (= [[cmd npx nil] ""]
             (quietly
              #(vector (sut/clojure-cmd dir cmd) (sut/shadow-cmd dir npx) (sut/socle-dir dir))))))))

(deftest invalid-test
  (testing "REQ-DEV-012 A chantier that can't be followed stops the task, naming the file and why"
    (doseq [[content why] [["{:projects" "EOF"]
                           ["" "a map is expected"]
                           [{:project {core "auto_core"}} "unknown :project"]
                           [{:projects [core]} "maps the coordinate"]
                           [{:projects {:auto-core "auto_core"}} "maps the coordinate"]
                           [{:projects {core "missing"}} "there is no directory"]
                           [{:projects {core nil}} "a path is expected"]
                           [{:socle "missing"} "there is no directory"]
                           [{:branch :menu} "is the name of a branch"]
                           [{:branch ""} "is the name of a branch"]
                           [{:branch "-D"} "is the name of a branch"]
                           [{:branch "my menu"} "is the name of a branch"]
                           [{:branch "a..b"} "is the name of a branch"]]]
      (let [dir (root content)
            message (try (sut/clojure-cmd (in dir "app") ["clojure" "-M:test"])
                         "nothing thrown"
                         (catch Exception e (ex-message e)))]
        (is (str/includes? message why))
        (is (str/includes? message (in dir "chantier.edn")))))))

(deftest branch-test
  (testing
    "REQ-DEV-017 The branch of the chantier is told when it is declared, and changes nothing here"
    (let [file (in (root (assoc content :branch "chantier/menu-1.2")) "chantier.edn")]
      (is (= "chantier/menu-1.2" (:branch (sut/read-file file)))))
    (is (not (contains? (sut/read-file (in (root content) "chantier.edn")) :branch)))))

(deftest clojure-cmd-test
  (let [dir (root content)
        app-dir (in dir "app")
        [cmd] (quietly #(sut/clojure-cmd app-dir ["clojure" "-M:test" "-v"]))]
    (testing
      "REQ-DEV-013 The projects are taken from their clone, by the command line only, exclusions kept"
      (is (= {core {:local/root (in dir "auto_core")
                    :exclusions '[fipp/fipp]}}
             (override-deps cmd))
          "neither the project itself, nor auto-build, taken by the bb.edn")
      (is (= ["clojure" "-M:test:chantier/local" "-v"] (concat (take 1 cmd) (drop 3 cmd))))
      (is (= {:deps {core {:git/sha "abc"
                           :exclusions '[fipp/fipp]}}}
             (edn/read-string (slurp (in app-dir "deps.edn"))))))
    (testing
      "REQ-DEV-013 An option without alias takes it too, one that has none to take is refused"
      (is (= "-M:chantier/local"
             (nth (first (quietly #(sut/clojure-cmd app-dir ["clojure" "-M" "-e" "1"]))) 3)))
      (is (thrown? Exception (quietly #(sut/clojure-cmd app-dir ["clojure" "-Spath"])))))
    (testing
      "REQ-DEV-013 Only what the project depends on is taken, directly or through another clone"
      (let [lib #(symbol "com.github.hephaistox" %)
            dir (root {:projects {core "auto_core"
                                  app "app"
                                  (lib "engine") "engine"
                                  (lib "site") "site"}})
            taken (fn [d]
                    (some-> (sut/overrides (in dir d) (sut/read-file (in dir "chantier.edn")))
                            keys
                            set))]
        (is (= #{core} (taken "app")))
        (is (nil? (taken "auto_core")))
        (is (= ["npx" "shadow-cljs" "watch" "a"]
               (sut/shadow-cmd (in dir "auto_core") ["npx" "shadow-cljs" "watch" "a"])))
        (write dir "site/deps.edn" {:aliases {:dev {:extra-deps {(lib "engine") {:git/sha "a"}}}}})
        (write dir "engine/deps.edn" {:deps {core {:git/sha "a"}}})
        (is (= #{core (lib "engine")} (taken "site")))
        (testing "and all of them when it depends on one out of the chantier, which may bring any"
          (write dir "site/deps.edn" {:deps {(lib "web") {:git/sha "a"}}})
          (is (= #{core app (lib "engine")} (taken "site"))))))
    (testing "REQ-DEV-013 A project alone in its chantier has nothing to take"
      (let [dir (root {:projects {core "auto_core"}})]
        (is (= ["clojure" "-M:test"]
               (sut/clojure-cmd (in dir "auto_core") ["clojure" "-M:test"])))))
    (testing "REQ-DEV-013 Split again on its spaces, the command keeps its edn whole"
      (is (= (map str cmd) (p/tokenize (str/join " " (sut/tokenizable cmd))))))))

(deftest repl-in-chantier-test
  (testing "REQ-DEV-013 REQ-DEV-001 The REPL is started on the clones too"
    (let [dir (root content)
          cmds (atom [])]
      (with-redefs [p/shell (fn [_ & cmd] (swap! cmds conj cmd) {:exit 0})]
        (quietly #(repl/repl* (th/recording-printers (atom [])) (in dir "app") [":a"])))
      ;; without the mark of the REPL
      (is (= [core] (keys (override-deps (cons "clojure" (drop 2 (first @cmds)))))))
      (is (= "-M:a:repl:chantier/local" (last (first @cmds)))))))

(deftest shadow-cmd-test
  (testing
    "REQ-DEV-014 shadow-cljs is started by clojure, with the aliases of shadow-cljs.edn and the clones"
    (let [dir (root content)
          [cmd] (quietly #(sut/shadow-cmd (in dir "app") ["npx" "shadow-cljs" "watch" "app"]))]
      (is (= [core] (keys (override-deps cmd))))
      (is (= ["-A:cljs:chantier/local" "-M" "-m" "shadow.cljs.devtools.cli" "watch" "app"]
             (drop 3 cmd))))))

(deftest socle-test
  (let [dir (root content)]
    (testing "REQ-DEV-015 The socle is read in its clone, as it is, and stays there"
      (with-redefs [socle/git-lines
                    (fn [[cmd] d] (is (= ["rev-parse" (in dir "socle")] [cmd d])) ["abc"])]
        (is (= {:dir (in dir "socle")
                :sha "abc"}
               (first (quietly #(socle/clone! socle/socle-url (th/temp-dir) (in dir "app"))))))))
    (testing "REQ-DEV-015 Without the socle in the chantier, it is read on GitHub"
      (let [dir (root {:projects {core "auto_core"}})
            asked (atom [])]
        (with-redefs [socle/git-lines (fn [[cmd] _] (swap! asked conj cmd) ["abc"])]
          (socle/clone! socle/socle-url (th/temp-dir) (in dir "app")))
        (is (= ["clone" "rev-parse"] @asked))))))

(deftest tell-test
  (testing "REQ-DEV-016 What is taken locally is told once, on the error stream"
    (let [dir (root content)
          app-dir (in dir "app")
          [_ err] (quietly #(do (sut/clojure-cmd app-dir ["clojure" "-M:a"])
                                (sut/clojure-cmd app-dir ["clojure" "-M:b"])
                                (sut/socle-dir app-dir)))]
      (is (= [(str "Chantier mode ("
                   (in dir "chantier.edn")
                   "): dependencies in local among auto-core")
              (str "Chantier mode (" (in dir "chantier.edn") "): socle in local")]
             (str/split-lines err))))))
