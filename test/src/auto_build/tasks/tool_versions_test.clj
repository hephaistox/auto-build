(ns auto-build.tasks.tool-versions-test
  (:require
   [auto-build.tasks.tool-versions :as sut]
   [auto-build.test-helpers        :as th]
   [babashka.fs                    :as fs]
   [clojure.string                 :as str]
   [clojure.test                   :refer [deftest is testing]]))

(def workflow
  "      - name: Install java
        uses: actions/setup-java@v6
        with:
          distribution: 'temurin'
          # A fixed version
          java-version: '21.0.13'
      - name: Install clojure tools
        uses: DeLaGuardo/setup-clojure@6d46099eae24853c33c0482f2bb54edf4f1a4c74 #v13.7.0
        with:
          cli: 1.12.8.1686
          bb: 1.13.230
          clj-kondo: 2026.12.01
          zprint: 1.3.0
")

(def latest
  {:clojure-cli "1.12.9.1700"
   :babashka "1.13.231"
   :clj-kondo "2026.12.07"
   :zprint "1.3.0"})

(defn- latest-fn
  [tool version]
  (if (= :java tool) (when (= "21" (sut/java-major version)) "21.0.14") (latest tool)))

(deftest occurrences-test
  (is (= [{:tool :clojure-cli
           :version "1.12.8.1686"}
          {:tool :babashka
           :version "1.13.230"}
          {:tool :clj-kondo
           :version "2026.12.01"}
          {:tool :zprint
           :version "1.3.0"}
          {:tool :java
           :version "21.0.13"}]
         (sut/occurrences workflow)))
  (testing "a Java given by its major alone is not a fixed version to follow"
    (is (empty? (sut/occurrences "          java-version: '21'\n"))))
  (is (= [{:tool :clojure-cli
           :version "1.12.8.1686"}]
         (sut/occurrences "CLOJURE_VERSION=1.12.8.1686\n"))))

(deftest replace-versions-test
  (testing "REQ-MNT-012 only the numbers change, the comments and the layout are kept"
    (is (= (-> workflow
               (str/replace "21.0.13" "21.0.14")
               (str/replace "1.12.8.1686" "1.12.9.1700")
               (str/replace "1.13.230" "1.13.231")
               (str/replace "2026.12.01" "2026.12.07"))
           (sut/replace-versions workflow latest-fn))))
  (testing "Java stays in its major version"
    (is (= "java-version: '17.0.9'\n" (sut/replace-versions "java-version: '17.0.9'\n" latest-fn))))
  (testing "a latest version that is unknown leaves the version as it is"
    (is (= workflow (sut/replace-versions workflow (constantly nil))))))

(deftest update-tool-versions-test
  (let [dir (fs/create-temp-dir)
        wf (fs/path dir ".github" "workflows" "ci.yml")
        sh (fs/path dir "clevercloud" "build.sh")
        dep (fs/path dir "node_modules" "x" "install.sh")
        printed (atom [])]
    (doseq [f [wf sh dep]] (fs/create-dirs (fs/parent f)))
    (spit (str wf) workflow)
    (spit (str sh) "CLOJURE_VERSION=1.12.8.1686\n")
    (spit (str dep) "CLOJURE_VERSION=1.12.8.1686\n")
    (is (nil? (sut/update-tool-versions (th/recording-printers printed) (str dir) latest-fn)))
    (is (= (sut/replace-versions workflow latest-fn) (slurp (str wf))))
    (is (= "CLOJURE_VERSION=1.12.9.1700\n" (slurp (str sh))))
    (is (= "CLOJURE_VERSION=1.12.8.1686\n" (slurp (str dep)))
        "the files of dependencies are left alone")
    (is (some #(re-find #"babashka is now .*1\.13\.231.* instead of 1\.13\.230" %)
              (th/printed-by printed :normalln)))
    (testing "a latest version that can't be read is told, and does not fail"
      (reset! printed [])
      (is (nil?
           (sut/update-tool-versions (th/recording-printers printed) (str dir) (constantly nil))))
      (is (= 5 (count (th/printed-by printed :errorln)))))))
