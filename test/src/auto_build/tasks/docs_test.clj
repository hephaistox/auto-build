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
