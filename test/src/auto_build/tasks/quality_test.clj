(ns auto-build.tasks.quality-test
  "Formatting, lint and tests of a project."
  (:require
   [auto-build.code.formatter          :as build-formatter]
   [auto-build.os.cmd                  :as build-cmd]
   [auto-build.project.shadow          :as build-shadow]
   [auto-build.tasks.clj-test          :as clj-test]
   [auto-build.tasks.cljs-browser-test :as cljs-browser-test]
   [auto-build.tasks.cljs-node-test    :as cljs-node-test]
   [auto-build.tasks.formatting        :as formatting]
   [auto-build.tasks.lint              :as lint]
   [auto-build.test-helpers            :as th]
   [babashka.fs                        :as fs]
   [clojure.edn                        :as edn]
   [clojure.string                     :as str]
   [clojure.test                       :refer [deftest is testing]]))

(defn- project
  "A temporary project with the `files`, a map from path to content."
  [files]
  (let [dir (th/temp-dir)]
    (doseq [[path content] files]
      (fs/create-dirs (fs/parent (fs/path dir path)))
      (spit (str (fs/path dir path)) content))
    dir))

(def unformatted "(defn f\n\n\n  []    1)\n")

(deftest format-test
  (testing "REQ-QUA-001 Each clj, cljc, cljs and edn file of the project is formatted with zprint"
    (when (= :success (:status (build-formatter/formatter-setup nil)))
      (let [dir (project {".zprintrc" (slurp ".zprintrc")
                          "src/a.clj" unformatted
                          "src/b.cljc" unformatted
                          "src/c.cljs" unformatted
                          "d.edn" "{:a     1}\n"
                          "e.txt" unformatted})
            res (formatting/format* (th/recording-printers (atom [])) dir)]
        (is (= :success (:status res)))
        (doseq [f ["src/a.clj" "src/b.cljc" "src/c.cljs"]]
          (is (= "(defn f [] 1)\n" (slurp (str (fs/path dir f)))) f))
        (is (= "{:a 1}\n" (slurp (str (fs/path dir "d.edn")))))
        (is (= unformatted (slurp (str (fs/path dir "e.txt")))) "Other files are left as is"))))
  (testing "REQ-QUA-002 REQ-QUA-003 Without a valid zprint configuration, no file is formatted"
    (let [dir (project {"a.clj" unformatted})]
      (with-redefs [build-formatter/formatter-setup (constantly {:status :fail})]
        (is (nil? (formatting/format* (th/recording-printers (atom [])) dir))))
      (is (= unformatted (slurp (str (fs/path dir "a.clj"))))))))

(deftest lint-test
  (testing "REQ-QUA-004 The code directories are linted with clj-kondo, the lint fails on an error"
    (let [dir (project {"src/ok.clj" "(ns ok)\n(defn f [] 1)\n"
                        "bad/ko.clj" "(ns ko)\n(defn f [] (unknown-fn))\n"})
          printers (th/recording-printers (atom []))]
      (is (= :success (:status (lint/lint* printers dir ["src"]))))
      (is (= :cmd-failed (:status (lint/lint* printers dir ["bad"]))))))
  (testing "REQ-QUA-005 Verbose, clj-kondo is asked for its debug information"
    (is (some #{"--debug"} (lint/lint-cmd 1 ["src"])))))

(def test-deps-edn
  (pr-str {:aliases {:runner {}
                     :ok {:main-opts ["-e" "(println :ok)"]}
                     :ko {:main-opts ["-e" "(System/exit 1)"]}}}))

(deftest clj-test-test
  (th/with-no-cli-args
   []
   (testing
     "REQ-QUA-006 The tests of each alias are run one after the other, until the first failing one"
     (let [dir (project {"deps.edn" test-deps-edn})
           printers (th/recording-printers (atom []))]
       (is (= :success
              (:status (clj-test/clj-test* printers {:valid-args ["ok"]} dir "runner" nil))))
       (let [res (clj-test/clj-test* printers {:valid-args ["ko" "ok"]} dir "runner" nil)]
         (is (= :cmd-failed (:status res)))
         (is (= :skipped (:test-ok res))))))
   (testing "REQ-QUA-009 The aliases of deps.edn are the aliases defined for the Clojure tests"
     (let [printed (atom [])
           out (with-out-str (clj-test/clj-test (th/recording-printers printed)
                                                (project {"deps.edn" test-deps-edn})
                                                "runner"
                                                {:name "clj-test"}
                                                ["ok" "undefined"]))]
       (is (str/includes? out "not defined:  undefined"))))
   (testing
     "REQ-CLI-012 A missing or invalid deps.edn stops a test task with 3, naming its absolute directory"
     (doseq [dir [(project {}) (project {"deps.edn" "{:aliases"})]]
       (let [printed (atom [])]
         (is (= 3
                (clj-test/clj-test (th/recording-printers printed)
                                   dir
                                   "runner"
                                   {:name "clj-test"}
                                   ["ok"])))
         (is (th/printed? printed :errorln "`deps.edn` file is invalid in dir"))
         (is (th/printed? printed :errorln (str (fs/file-name dir)))))))
   (testing "REQ-CLI-012 A missing shadow-cljs.edn stops a ClojureScript test task with 3"
     (let [printed (atom [])]
       (is (= 3
              (cljs-node-test/cljs-node-test (th/recording-printers printed)
                                             (project {})
                                             {:name "cljs-node-test"}
                                             ["t"])))
       (is (th/printed? printed :errorln "shadow-cljs.edn` file is invalid"))))))

(def shadow-cljs-edn
  (pr-str {:builds {:t {:target :node-test
                        :output-to "out/t.js"}
                    :b {:target :browser-test}
                    :app {:target :browser}}}))

(deftest cljs-test
  (testing "REQ-QUA-009 The builds of shadow-cljs.edn with the matching target are the ones defined"
    (let [dir (project {"shadow-cljs.edn" shadow-cljs-edn})]
      (is (= ["t"] (keys (build-shadow/builds-of-target {} dir :node-test))))
      (is (= ["b"] (keys (build-shadow/builds-of-target {} dir :browser-test))))))
  (testing
    "REQ-QUA-007 The node-test builds are compiled in release mode, then each is run with node"
    (is (= ["npx" "shadow-cljs" "release" "t:u" "--config-merge" "'{:autorun false}'"]
           (cljs-node-test/release-cmd ["t" "u"])))
    (let [dir (project {"out/t.js" "process.exit(0)"})
          cmds (atom [])]
      (with-redefs [cljs-node-test/release-cmd (fn [aliases] (swap! cmds conj aliases) ["true"])]
        (let [res (cljs-node-test/cljs-node-test* (th/recording-printers (atom []))
                                                  dir
                                                  {:valid-args ["t"]}
                                                  {"t" {:output-to "out/t.js"}}
                                                  nil)]
          (is (= [["t"]] @cmds))
          (is (= :success (:status res)))
          (is (= ["node" "out/t.js"] (get-in res [:run-t :cmd])))))))
  (testing
    "REQ-QUA-011 A failing ClojureScript test under node prints that the build tests failed, and ends with 1"
    (let [dir (project {"out/t.js" "process.exit(1)"})
          printed (atom [])
          printers (th/recording-printers printed)]
      (with-redefs [cljs-node-test/release-cmd (constantly ["true"])]
        (let [res (cljs-node-test/cljs-node-test* printers
                                                  dir
                                                  {:valid-args ["t"]}
                                                  {"t" {:output-to "out/t.js"}}
                                                  nil)]
          (is (th/printed? printed :errorln "cljs tests of `t` have failed"))
          (is (= 1 (build-cmd/status-to-exit-code res printers "cljs-test")))))))
  (testing "REQ-QUA-008 The browser-test builds are watched by shadow-cljs"
    (let [cmds (atom [])]
      (with-redefs [build-cmd/execute-if-success (fn [res _ _ _ cmd & _] (swap! cmds conj cmd) res)]
        (cljs-browser-test/cljs-browser-test* (th/recording-printers (atom []))
                                              "."
                                              {:valid-args ["b" "c"]}
                                              nil))
      (is (= [["npx" "shadow-cljs" "watch" "b:c"]] @cmds)))))

(deftest bp-test
  (testing
    "REQ-QUA-010 Before pushing: format, lint, dependencies check, then all Clojure tests, until the first failure"
    (let [task (str (get-in (edn/read-string (slurp "bb.edn")) [:tasks 'bp :task]))
          steps ["format)" "lint)" "deps-check)" "clj-test)"]]
      (is (every? #(str/includes? task %) steps) task)
      (is (apply < (map #(str/index-of task %) steps)))
      (is (str/includes? task "(or ") "The steps stop at the first non zero exit code")
      (is (str/includes? task "\"all\"") "All Clojure tests are run"))))
