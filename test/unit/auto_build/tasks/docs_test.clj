(ns auto-build.tasks.docs-test
  (:require
   [auto-build.os.cmd       :as build-cmd]
   [auto-build.os.file      :as build-file]
   [auto-build.tasks.deploy :as build-deploy]
   [auto-build.tasks.docs   :as sut]
   [auto-build.test-helpers :as th]
   [babashka.fs             :as fs]
   [clojure.edn             :as edn]
   [clojure.string          :as str]
   [clojure.test            :refer [deftest is testing]]))

(deftest specy-page-name-test
  (is (= "auto_build-prd.md" (sut/specy-page-name "specs/auto_build.prd"))
      "A single dot, as codox reads the format after the first one"))

(deftest specy-md-cmd-test
  (is (= ["specy" "convert" "--strict" "-t" "md" "-o" "out.md" "specs/a.prd"]
         (sut/specy-md-cmd "specs/a.prd" "out.md"))))

(deftest specy-page-test
  (testing "The front matter is replaced by a title naming the model"
    (is (= "# Spécification : fiche produit (a.prd)\n\n# product a\n"
           (sut/specy-page "fiche produit" "specs/a.prd" "---\nspecy: prd\n---\n# product a\n"))))
  (testing "A markdown with no front matter is kept"
    (is (= "# Spécification : architecture (a.arch)\n\n# system A\n"
           (sut/specy-page "architecture" "specs/a.arch" "# system A\n")))))

(deftest doc-files-arg-test (is (= "'[\"a.md\" \"b.md\"]'" (sut/doc-files-arg ["a.md" "b.md"]))))

(deftest copy-docs-cmd-test
  (testing "The content is copied, not the directory, on Linux as on macOS"
    (let [from (build-file/create-temp-dir "from")
          to (str (build-file/create-temp-dir "to") "0.0.6")]
      (spit (str from "index.html") "doc")
      (fs/create-dirs to)
      (is (= :success (:status (build-cmd/muted (sut/copy-docs-cmd from to) "."))))
      (is (fs/exists? (fs/path to "index.html")))
      (is (= 1 (count (fs/list-dir to)))))))

(defn- specy-project
  "A temporary project with the specy models `models`."
  [models]
  (let [dir (th/temp-dir)]
    (fs/create-dirs (fs/path dir "specs"))
    (doseq [m models] (spit (str (fs/path dir "specs" m)) (str "---\nfront: matter\n---\n" m)))
    dir))

(deftest specy-pages-test
  (testing
    "REQ-DOC-006 Each specy model is converted to markdown, in the prd, sysreq, domain, arch order"
    (let [dir (specy-project ["p.arch" "p.domain" "p.prd" "p.sysreq"])
          out (th/temp-dir)
          converted (atom [])]
      (with-redefs [sut/specy-md-cmd (fn [file md-file]
                                       (swap! converted conj (fs/file-name file))
                                       ["cp" file md-file])]
        (let [res (sut/specy-pages {:status :success} (th/recording-printers (atom [])) dir out)]
          (is (= :success (:status res)))
          (is (= ["p.prd" "p.sysreq" "p.domain" "p.arch"] @converted))
          (is (= ["p-prd.md" "p-sysreq.md" "p-domain.md" "p-arch.md"]
                 (map fs/file-name (:specy-pages res))))
          (is (= "# Spécification : fiche produit (p.prd)\n\np.prd"
                 (slurp (first (:specy-pages res))))
              "The front matter is replaced by a title")))))
  (testing "REQ-DOC-007 A model that can't be converted is named, asking whether specy is installed"
    (let [printed (atom [])]
      (with-redefs [sut/specy-md-cmd (constantly ["false"])]
        (let [res (sut/specy-pages {:status :success}
                                   (th/recording-printers printed)
                                   (specy-project ["p.prd"])
                                   (th/temp-dir))]
          (is (not= :success (:status res)))
          (is (th/printed? printed :errorln "p.prd` to markdown, is `specy` installed?")))))))

(defn- told-docs
  "Publishes the documentation of `v1` for a project whose `deps.edn` is `deps`, git answering `answers`, by its
  subcommand, codox writing the version in its page. Returns `{:status :printed :asked :pages}`, the commands, their
  directory left out, and what the branch holds."
  [deps answers]
  (let [dir (th/temp-dir)
        printed (atom [])
        asked (atom [])
        pages (atom nil)
        arg (fn [cmd k] (str/replace (second (drop-while #(not= k %) cmd)) #"['\"]" ""))]
    (spit (str (fs/path dir "deps.edn")) (pr-str deps))
    (with-redefs [sut/tag "v1"
                  sut/message "Documentation de l'API"]
      (let [res (th/with-told
                 (fn [[tool cmd :as all] in]
                   (swap! asked conj [(if (= dir in) :project :pages) (vec (take 2 all))])
                   (case tool
                     "clojure" (let [out (arg all :output-path)]
                                 (fs/create-dirs out)
                                 (spit (str (fs/path out "index.html"))
                                       (str (arg all ":version") " " cmd))
                                 (doseq [f (some-> (second (drop-while #(not= :doc-files %) all))
                                                   (str/replace "'" "")
                                                   edn/read-string)]
                                   (fs/copy f out))
                                 [])
                     "git" (let [answer (get answers cmd [])]
                             (when (= ["worktree" "add"] (take 2 (rest all)))
                               (reset! pages (last (butlast all)))
                               (fs/create-dirs @pages))
                             (when (and (= "push" cmd) (not= :fail answer))
                               (swap! pages #(into {}
                                                   (map (fn [f] [(str (fs/relativize % f))
                                                                 (slurp (str f))]))
                                                   (remove fs/directory? (fs/glob % "**")))))
                             answer)
                     ;; the copy
                     (do (fs/copy-tree (nth all 2) @pages {:replace-existing true}) [])))
                 #(sut/docs* (th/recording-printers printed) dir "gh-pages" ":doc"))]
        {:status (:status res)
         :printed printed
         :asked @asked
         :pages @pages}))))

(deftest docs-test
  (th/with-no-cli-args
   [sut/cli-opts]
   (testing
     "REQ-DOC-001 Without tag or message, both are asked, the usage printed, and the task ends with 2"
     (let [printed (atom [])]
       (is
        (=
         2
         (sut/docs (th/recording-printers printed) (th/temp-dir) {:name "docs"} "gh-pages" ":doc")))
       (is (th/printed? printed :errorln "Tag is mandatory"))
       (is (th/printed? printed :errorln "Message is mandatory"))))
   (testing "REQ-DOC-012 Out of the chain, nothing is generated, and the workflow to run is told"
     (doseq [[ci? exit generated] [[false 1 0] [true 0 1]]]
       (let [printed (atom [])
             calls (atom 0)]
         (with-redefs [sut/tag "v1"
                       sut/message "m"
                       build-deploy/in-ci? (constantly ci?)
                       sut/docs* (fn [& _] (swap! calls inc) {:status :success})]
           (is (= exit
                  (sut/docs (th/recording-printers printed) "." {:name "docs"} "gh-pages" ":doc"))))
         (is (= generated @calls))
         (is (= (not ci?) (th/printed? printed :errorln "run the Documentation workflow")))))))
  (testing "REQ-DOC-002 A repo with uncommitted changes is not documented"
    (let [{:keys [status asked]} (told-docs {} {"status" [" M README.md"]})]
      (is (not= :success status))
      (is (= [[:project ["git" "status"]]] asked))))
  (testing
    "REQ-DOC-003 REQ-DOC-004 REQ-DOC-005 the documentation of the version takes the place of the former one, in a working copy removed after"
    (let [{:keys [status asked pages]} (told-docs {} {})]
      (is (= :success status))
      (is (= {"index.html" "v1 -X:doc"} pages))
      (is (= [[:project ["git" "status"]]
              [:project ["clojure" "-X:doc"]]
              [:project ["git" "fetch"]]
              [:project ["git" "worktree"]]
              [:pages ["git" "rm"]]
              [:project ["cp" "-fR"]]
              [:pages ["git" "add"]]
              [:pages ["git" "commit"]]
              [:pages ["git" "push"]]
              [:project ["git" "worktree"]]]
             asked))))
  (testing
    "REQ-DOC-011 With the clojurescript alias, its documentation is in `cljs`, and a page leads to it"
    (let [{:keys [pages]} (told-docs {:aliases {:codox-cljs {}}} {})]
      (is (= "v1 -X:doc" (pages "index.html")))
      (is (= "v1 -X:doc:codox-cljs" (pages "cljs/index.html")))
      (is (str/includes? (pages "api-clojurescript.md") "(cljs/index.html)"))))
  (testing "REQ-DOC-005 After a failure too, no working copy is left"
    (let [{:keys [status asked printed]} (told-docs {} {"push" :fail})]
      (is (not= :success status))
      (is (th/printed? printed :errorln "Error during push"))
      (is (= [:project ["git" "worktree"]] (last asked))))))
