(ns ^:long auto-build.tasks.docs-test
  (:require
   [auto-build.os.cmd       :as build-cmd]
   [auto-build.os.file      :as build-file]
   [auto-build.tasks.docs   :as sut]
   [auto-build.test-helpers :as th]
   [babashka.fs             :as fs]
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

(def doc-generator
  "A documentation generator called with `clojure -X:doc`, as codox: it writes the version in `index.html`."
  (str
   "(ns doc (:require [clojure.java.io :as io]))\n"
   "(defn gen [{:keys [version output-path language doc-files]}]\n"
   "  (let [f (io/file output-path \"index.html\")]\n" "    (io/make-parents f)\n"
   "    (spit f (str version (some->> language name (str \" \"))))\n"
   "    (doseq [d doc-files] (io/copy (io/file d) (io/file output-path (.getName (io/file d)))))))\n"))

(def ^:private fake-clojure
  "Does what [[doc-generator]] does, called with the arguments of `clojure`, without starting a JVM: the call by the real
  `clojure` is tested once, in `docs-clojure-test`."
  (str "#!/bin/sh\n"
       "case \"$1\" in -X:doc) l=;; -X:doc:codox-cljs) l=' clojurescript';; *) exit 1;; esac\n"
       "shift\n" "while [ $# -gt 0 ]; do\n"
       "  case \"$1\" in\n" "    :version) v=$(echo \"$2\" | tr -d '\"');;\n"
       "    :output-path) o=$(echo \"$2\" | tr -d '\"');;\n"
       "    :doc-files) d=$(echo \"$2\" | tr -d '[]\"');;\n"
       "  esac\n" "  shift 2\n"
       "done\n" "mkdir -p \"$o\"\n"
       "printf '%s%s' \"$v\" \"$l\" > \"$o/index.html\"\n"
       "for f in $d; do cp \"$f\" \"$o/\"; done\n"))

(defn doc-repo
  "A temporary project with a documentation generator, a `gh-pages` branch and, when `remote?`, a remote. The
  aliases `aliases` are added to its `deps.edn`."
  [remote? & [aliases]]
  (let [dir (th/git-repo remote?)]
    (spit (str (fs/path dir "deps.edn"))
          (pr-str {:paths ["src"]
                   :aliases (merge {:doc {:exec-fn 'doc/gen}} aliases)}))
    (fs/create-dirs (fs/path dir "src"))
    (spit (str (fs/path dir "src" "doc.clj")) doc-generator)
    (spit (str (fs/path dir ".gitignore")) ".cpcache\n")
    (th/git dir "add" ".")
    (th/git dir "commit" "-q" "-m" "doc generator")
    (th/git dir "switch" "-q" "--orphan" "gh-pages")
    (th/git dir "commit" "-q" "--allow-empty" "-m" "pages")
    (when remote?
      (th/git dir "push" "-q" "-u" "origin" "gh-pages")
      (th/git dir "push" "-q" "origin" "main"))
    (th/git dir "switch" "-q" "main")
    dir))

(defn docs*
  "Publishes the documentation of the version `v1`, or `tag`, of `dir`, generated by the command `clojure`. Returns
  `[res printed]`."
  ([dir clojure] (docs* dir clojure "v1"))
  ([dir clojure tag]
   (let [printed (atom [])
         codox-cmd sut/codox-cmd]
     (with-redefs [sut/tag tag
                   sut/message "Documentation de l'API"
                   sut/codox-cmd (fn [& args] (assoc (apply codox-cmd args) 0 clojure))]
       [(sut/docs* (th/recording-printers printed) dir "gh-pages" ":doc") printed]))))

(defn- fake-docs*
  "[[docs*]] without a JVM."
  ([dir] (fake-docs* dir "v1"))
  ([dir tag]
   (let [script (str (fs/path (th/temp-dir) "clojure"))]
     (spit script fake-clojure)
     (fs/set-posix-file-permissions script "rwxr-xr-x")
     (docs* dir script tag))))

(defn- published [dir] (th/git (th/remote-of dir) "ls-tree" "-r" "--name-only" "gh-pages"))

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
   (testing "REQ-DOC-002 A repo with uncommitted changes is not documented"
     (let [dir (doc-repo true)]
       (spit (str (fs/path dir "README.md")) "changed")
       (is (not= :success (:status (first (fake-docs* dir)))))
       (is (= ["pages"] (th/git (th/remote-of dir) "log" "--format=%s" "gh-pages")))))
   (let [dir (doc-repo true)
         remote (th/remote-of dir)]
     (testing
       "REQ-DOC-003 The documentation generated is the one of the version, with the message given"
       (is (= :success (:status (first (fake-docs* dir)))))
       (is (= ["v1"] (th/git remote "show" "gh-pages:index.html")))
       (is (= ["Documentation de l'API"] (th/git remote "log" "-1" "--format=%s" "gh-pages"))))
     (testing "REQ-DOC-005 The current branch does not move, no working copy is left"
       (is (= ["main"] (th/git dir "branch" "--show-current")))
       (is (= 1 (count (th/git dir "worktree" "list")))))
     (testing
       "REQ-DOC-004 The next one takes the place of the former one, the settings of the pages kept"
       (let [pages (str (fs/path (th/temp-dir) "pages"))]
         (th/git dir "fetch" "-q" "origin" "gh-pages")
         (th/git dir "worktree" "add" "-q" "--detach" pages "FETCH_HEAD")
         (fs/create-dirs (fs/path pages "0.0.7"))
         (doseq [f ["0.0.7/index.html" "CNAME" ".nojekyll"]] (spit (str (fs/path pages f)) "x"))
         (fs/delete (fs/path pages "index.html"))
         (fs/create-sym-link (fs/path pages "index.html") "0.0.7")
         (th/git pages "add" "-A")
         (th/git pages "commit" "-q" "-m" "one directory per version")
         (th/git pages "push" "-q" "origin" "HEAD:refs/heads/gh-pages")
         (th/git dir "worktree" "remove" "--force" pages))
       (is (= :success (:status (first (fake-docs* dir "v2")))))
       (is (= [".nojekyll" "CNAME" "index.html"] (published dir)))
       (is (= ["v2"] (th/git remote "show" "gh-pages:index.html")))))
   (testing
     "REQ-DOC-011 Without the clojurescript alias, only the clojure documentation is published"
     (let [dir (doc-repo true)]
       (fake-docs* dir)
       (is (= ["index.html"] (published dir)))))
   (testing
     "REQ-DOC-011 With the clojurescript alias, its documentation is in `cljs`, and a page leads to it"
     (let [dir (doc-repo true {:codox-cljs {:exec-args {:language :clojurescript}}})
           [res _] (fake-docs* dir)
           remote (th/remote-of dir)]
       (is (= :success (:status res)))
       (is (= ["v1"] (th/git remote "show" "gh-pages:index.html")))
       (is (= ["v1 clojurescript"] (th/git remote "show" "gh-pages:cljs/index.html")))
       (is (some #(re-find #"\(cljs/index.html\)" %)
                 (th/git remote "show" "gh-pages:api-clojurescript.md")))))
   (testing "REQ-DOC-005 After a failure too, the branch did not move and no working copy is left"
     (let [dir (doc-repo true)
           _ (spit (str (fs/path (th/remote-of dir) "hooks" "pre-receive")) "#!/bin/sh\nexit 1\n")
           _ (fs/set-posix-file-permissions (fs/path (th/remote-of dir) "hooks" "pre-receive")
                                            "rwxr-xr-x")
           [res printed] (fake-docs* dir)]
       (is (not= :success (:status res)))
       (is (th/printed? printed :errorln "Error during push"))
       (is (= ["main"] (th/git dir "branch" "--show-current")))
       (is (= 1 (count (th/git dir "worktree" "list"))))))))
