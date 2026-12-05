(ns auto-build.tasks.docs-test
  (:require
   [auto-build.os.cmd     :as build-cmd]
   [auto-build.os.file    :as build-file]
   [auto-build.tasks.docs :as sut]
   [babashka.fs           :as fs]
   [clojure.test          :refer [deftest is testing]]))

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
    (testing "The changed pages are committed and pushed"
      (let [res (sut/publish-wiki-pages {:status :success
                                         :wiki-pages [[page "Fiche-produit.md"]]}
                                        silent-printers
                                        app-dir
                                        "0.0.6")]
        (is (= :success (:status res)))
        (is (= ["Fiche-produit.md"]
               (:out-stream (build-cmd/as-string ["git" "ls-tree" "--name-only" "master"]
                                                 remote))))))
    (testing "Unchanged pages are not committed again"
      (let [res (sut/publish-wiki-pages {:status :success
                                         :wiki-pages [[page "Fiche-produit.md"]]}
                                        silent-printers
                                        app-dir
                                        "0.0.6")]
        (is (= :success (:status res)))
        (is (nil? (:wiki-commit res)))))
    (testing "Without wiki clone, the documentation goes on"
      (is (= :success
             (:status (sut/publish-wiki-pages {:status :success
                                               :wiki-pages [[page "Fiche-produit.md"]]}
                                              silent-printers
                                              (build-file/create-temp-dir "no-wiki")
                                              "0.0.6")))))))
