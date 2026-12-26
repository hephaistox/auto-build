(ns auto-build.code.web-test
  "Formatting and lint of what is not Clojure, with the real tools: npm fetches them the first time."
  (:require
   [auto-build.code.web     :as sut]
   [auto-build.os.cmd       :as build-cmd]
   [auto-build.test-helpers :as th]
   [babashka.fs             :as fs]
   [cheshire.core           :as json]
   [clojure.string          :as str]
   [clojure.test            :refer [deftest is testing]]))

(def html
  "<!doctype html>\n<html lang=\"en\">\n  <head>\n    <title>A</title>\n  </head>\n  <body>\n    <p>a</p>\n  </body>\n</html>\n")

(defn- project
  "A temporary project with the `files`, a map from path to content."
  [files]
  (let [dir (th/temp-dir)]
    (doseq [[path content] files]
      (fs/create-dirs (fs/parent (fs/path dir path)))
      (spit (str (fs/path dir path)) content))
    dir))

(defn- run
  "`[status printed]` of the commands `cmds-fn` gives for `web` in `dir`."
  [dir web cmds-fn]
  (let [printed (atom [])]
    [(:status (sut/run {:status :success} (th/recording-printers printed) dir nil web cmds-fn))
     printed]))

(deftest files-test
  (let [dir (project {"src/a.js" ""
                      "src/b c.css" ""
                      "src/vendor/w3.css" ""
                      "src/node_modules/x/x.js" ""
                      "src/p.html" ""
                      "src/data.json" ""
                      "tools/t.mjs" ""
                      ".github/scripts/s.sh" ""
                      "other/o.js" ""})]
    (testing "REQ-QUA-015 REQ-QUA-016 The files of the paths declared, by kind, less those excluded"
      (is (= {:script ["src/a.js" "tools/t.mjs"]
              :style ["src/b c.css"]
              :page ["src/p.html"]
              :shell [".github/scripts/s.sh"]}
             (sut/files dir
                        {:paths ["src" "tools/t.mjs" ".github"]
                         :exclude ["src/vendor/**"]}))))
    (testing "REQ-QUA-015 REQ-QUA-016 A project declaring nothing has its Clojure code only read"
      (is (= {} (sut/files dir nil))))))

(deftest missing-path-test
  (testing "REQ-QUA-017 A path declared that does not exist fails, and is named"
    (let [[status printed] (run (project {"src/a.js" ""}) {:paths ["src" "gone"]} sut/lint-cmds)]
      (is (= :missing-path status))
      (is (th/printed? printed :errorln "gone")))))

(deftest install-test
  (testing "REQ-QUA-018 The tools are fixed by a lock, with the checksum of each package"
    (let [{:strs [packages]} (json/parse-string (slurp
                                                 "src/auto_build/code/web/package-lock.json"))]
      (is (< 10 (count packages)))
      (is (every? #(get % "integrity") (vals (dissoc packages ""))))
      (is (every? #(re-matches #"\d+\.\d+\.\d+" %)
                  (vals (get-in packages ["" "devDependencies"]))))))
  (testing "REQ-QUA-018 Installed once, and not again; a failure leaves nothing behind"
    (let [cache (str (th/temp-dir))
          calls (atom 0)
          install (fn [status]
                    (with-redefs [build-cmd/execute-if-success
                                  (fn [& _] (swap! calls inc) {:status status})]
                      (sut/install! (th/recording-printers (atom [])) cache)))]
      (is (= :cmd-failed (:status (install :cmd-failed))))
      (is (empty? (fs/list-dir cache)))
      (is (= :success (:status (install :success))))
      (is (= :success (:status (install :cmd-failed))))
      (is (= 2 @calls))
      (is (= 1 (count (fs/list-dir cache)))))))

(deftest format-test
  (testing
    "REQ-QUA-015 The JavaScript, the style sheets, the pages and the shell scripts are formatted"
    (let [dir (project {"src/a.js" "const  a = 'x'\nconsole.log(a)\n"
                        "src/it's b.css" "p{color:red}"
                        "src/p.html" (str/replace html "    <p>" "<p>")
                        "src/s.sh" "if true; then\n      echo a\nfi\n"
                        "src/data.json" "{\"a\":   1}"})
          read #(slurp (str (fs/path dir "src" %)))]
      (is (= :success (first (run dir {:paths ["src"]} sut/format-cmds))))
      (is (= "const a = \"x\";\nconsole.log(a);\n" (read "a.js")))
      (is (= "p {\n  color: red;\n}\n" (read "it's b.css")))
      (is (= html (read "p.html")))
      (is (= "if true; then\n  echo a\nfi\n" (read "s.sh")))
      (is (= "{\"a\":   1}" (read "data.json")) "Other files are left as is"))))

(deftest lint-test
  (testing "REQ-QUA-016 Files without a defect pass"
    (let [[status printed] (run (project {"src/a.js" "console.log(1);\n"
                                          "src/b.css" "p {\n  color: red;\n}\n"
                                          "src/p.html" html
                                          "src/s.sh" "#!/bin/sh\necho a\n"})
                                {:paths ["src"]}
                                sut/lint-cmds)]
      (is (= :success status) (pr-str @printed))))
  (testing "REQ-QUA-016 A defect in one kind of file fails, and the others are still read"
    (doseq [[file content] {"a.js" "debugger;\n"
                            "b.css" "p {\n  colour: red;\n}\n"
                            "p.html" (str/replace html "</p>" "</b>")
                            "s.sh" "#!/bin/sh\nrm $1\n"}]
      (let [[status printed]
            (run (project {(str "src/" file) content}) {:paths ["src"]} sut/lint-cmds)]
        (is (= :cmd-failed status) file)
        (is (th/printed? printed :errorln "failed") file)))
    (let [[status printed] (run (project {"src/a.js" "debugger;\n"
                                          "src/s.sh" "#!/bin/sh\nrm $1\n"})
                                {:paths ["src"]}
                                sut/lint-cmds)]
      (is (= :cmd-failed status))
      (is (th/printed? printed :errorln "Lint the JavaScript and the style sheets: failed"))
      (is (th/printed? printed :errorln "Lint the shell scripts: failed")))))

(deftest own-rules-test
  (testing
    "REQ-QUA-019 The rules of the project are taken instead: its biome.json, its .htmlvalidate.json"
    (let [dir (project {"biome.json"
                        "{\"linter\": {\"rules\": {\"suspicious\": {\"noDebugger\": \"off\"}}}}"
                        ".htmlvalidate.json" "{\"rules\": {\"no-inline-style\": \"off\"}}"
                        "src/a.js" "debugger;\n"
                        "src/p.html" (str/replace html "<p>" "<p style=\"color: red\">")})
          [status printed] (run dir {:paths ["src"]} sut/lint-cmds)]
      (is (= :success status) (pr-str @printed)))))
