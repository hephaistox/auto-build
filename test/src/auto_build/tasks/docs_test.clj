(ns auto-build.tasks.docs-test
  (:require
   [auto-build.os.cmd       :as build-cmd]
   [auto-build.os.file      :as build-file]
   [auto-build.tasks.docs   :as sut]
   [auto-build.test-helpers :as th]
   [babashka.fs             :as fs]
   [clojure.test            :refer [deftest is testing]]))

(deftest specy-page-name-test
  (is (= "auto_build-prd.md" (sut/specy-page-name "specy/auto_build.prd"))
      "A single dot, as codox reads the format after the first one"))

(deftest specy-md-cmd-test
  (is (= ["specy" "convert" "--strict" "-t" "md" "-o" "out.md" "specy/a.prd"]
         (sut/specy-md-cmd "specy/a.prd" "out.md"))))

(deftest specy-page-test
  (testing "The front matter is replaced by a title naming the model"
    (is (= "# Spécification : fiche produit (a.prd)\n\n# product a\n"
           (sut/specy-page "fiche produit" "specy/a.prd" "---\nspecy: prd\n---\n# product a\n"))))
  (testing "A markdown with no front matter is kept"
    (is (= "# Spécification : architecture (a.arch)\n\n# system A\n"
           (sut/specy-page "architecture" "specy/a.arch" "# system A\n")))))

(deftest doc-files-arg-test (is (= "'[\"a.md\" \"b.md\"]'" (sut/doc-files-arg ["a.md" "b.md"]))))

(deftest copy-version-cmd-test
  (testing "The content is copied, not the directory, on Linux as on macOS"
    (let [from (build-file/create-temp-dir "from")
          to (str (build-file/create-temp-dir "to") "0.0.6")]
      (spit (str from "index.html") "doc")
      (fs/create-dirs to)
      (is (= :success (:status (build-cmd/muted (sut/copy-version-cmd from to) "."))))
      (is (fs/exists? (fs/path to "index.html")))
      (is (= 1 (count (fs/list-dir to)))))))

(deftest wiki-pages-test
  (is (= [["specy/a.prd" "Fiche-produit.md"] ["specy/a.arch" "Architecture.md"]]
         (sut/wiki-pages [["specy/a.prd" "fiche produit"] ["specy/a.arch" "architecture"]])))
  (is (= [["specy/a.arch" "Architecture-a.md"] ["specy/b.arch" "Architecture-b.md"]]
         (sut/wiki-pages [["specy/a.arch" "architecture"] ["specy/b.arch" "architecture"]]))
      "The model name tells apart the models sharing a title"))

(def silent-printers
  {:subtitle (constantly nil)
   :normalln (constantly nil)
   :errorln (constantly nil)
   :uri-str str})

(defn- git [dir & args] (build-cmd/muted (into ["git"] args) dir))

(deftest publish-wiki-pages-test
  (let [remote (str (build-file/create-temp-dir "wiki-remote") "wiki.git")
        app-dir (build-file/create-temp-dir "app")
        wiki (str (fs/path app-dir sut/wiki-dir))
        page (str (build-file/create-temp-dir "pages") "Fiche-produit.md")]
    (git "." "init" "--bare" "-b" "master" remote)
    (fs/create-dirs (fs/parent wiki))
    (git "." "clone" remote wiki)
    (git wiki "config" "user.name" "test")
    (git wiki "config" "user.email" "test@example.invalid")
    (git wiki "commit" "--allow-empty" "-m" "init")
    (git wiki "push" "-u" "origin" "master")
    (spit page "# Spécification : fiche produit")
    (testing "REQ-DOC-008 The changed pages are committed and pushed"
      (let [res (sut/publish-wiki-pages {:status :success
                                         :wiki-pages [[page "Fiche-produit.md"]]}
                                        silent-printers
                                        app-dir
                                        "0.0.6")]
        (is (= :success (:status res)))
        (is (= ["Fiche-produit.md"]
               (:out-stream (build-cmd/as-string ["git" "ls-tree" "--name-only" "master"]
                                                 remote))))))
    (testing "REQ-DOC-008 Unchanged pages are not committed again"
      (let [res (sut/publish-wiki-pages {:status :success
                                         :wiki-pages [[page "Fiche-produit.md"]]}
                                        silent-printers
                                        app-dir
                                        "0.0.6")]
        (is (= :success (:status res)))
        (is (nil? (:wiki-commit res)))))
    (testing "REQ-DOC-009 Without wiki clone, `bb init` is suggested and the documentation goes on"
      (let [printed (atom [])]
        (is (= :success
               (:status (sut/publish-wiki-pages {:status :success
                                                 :wiki-pages [[page "Fiche-produit.md"]]}
                                                (th/recording-printers printed)
                                                (th/temp-dir)
                                                "0.0.6"))))
        (is (th/printed? printed :normalln "run `bb init`"))))))

(defn- specy-project
  "A temporary project with the specy models `models`."
  [models]
  (let [dir (th/temp-dir)]
    (fs/create-dirs (fs/path dir "specy"))
    (doseq [m models] (spit (str (fs/path dir "specy" m)) (str "---\nfront: matter\n---\n" m)))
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
  "(ns doc)\n(defn gen [{:keys [version output-path]}] (spit (str output-path \"/index.html\") version))\n")

(defn- doc-repo
  "A temporary project with a documentation generator, a `gh-pages` branch and, when `remote?`, a remote."
  [remote?]
  (let [dir (th/git-repo remote?)]
    (spit (str (fs/path dir "deps.edn"))
          (pr-str {:paths ["src"]
                   :aliases {:doc {:exec-fn 'doc/gen}}}))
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

(defn- docs*
  "Publishes the documentation of version `v1` of `dir`. Returns `[res printed]`."
  [dir]
  (let [printed (atom [])]
    (with-redefs [sut/tag "v1"
                  sut/message "Documentation de l'API"]
      [(sut/docs* (th/recording-printers printed) dir "gh-pages" ":doc") printed])))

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
     (let [dir (doc-repo false)]
       (spit (str (fs/path dir "README.md")) "changed")
       (is (not= :success (:status (first (docs* dir)))))
       (is (= ["pages"] (th/git dir "log" "--format=%s" "gh-pages")))))
   (let [dir (doc-repo true)
         [res _] (docs* dir)
         remote (th/remote-of dir)]
     (testing
       "REQ-DOC-003 The documentation of the version is generated with the documentation alias"
       (is (= :success (:status res)))
       (is (= ["v1"] (th/git remote "show" "gh-pages:v1/index.html"))))
     (testing
       "REQ-DOC-004 It is copied in the version directory of the documentation branch, index.html points to it,
              committed with the message and pushed"
       (is (= ["v1"] (th/git remote "show" "gh-pages:index.html"))
           "index.html is a link to the version")
       (is (= ["Documentation de l'API"] (th/git remote "log" "-1" "--format=%s" "gh-pages"))))
     (testing "REQ-DOC-005 The previous branch is back at the end"
       (is (= ["main"] (th/git dir "branch" "--show-current")))))
   (testing "REQ-DOC-005 The previous branch is back even after a failure"
     (let [dir (doc-repo false)
           [res printed] (docs* dir)]
       (is (not= :success (:status res)))
       (is (th/printed? printed :errorln "Error during push"))
       (is (= ["main"] (th/git dir "branch" "--show-current")))))))
