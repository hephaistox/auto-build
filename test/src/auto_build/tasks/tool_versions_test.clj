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

(def fd-step
  "        run: |
          FD_VERSION=10.5.2
          FD_SHA256=7e2d07fa2b8807642aaec67b7e2972a9fbe4db26fcb340a7372392db42b26694
")

(def new-sum (apply str (repeat 64 "a")))

(deftest fd-and-its-checksum-test
  (testing "REQ-MNT-012 fd follows its latest version, and its SHA-256 the one of that version"
    (is (= [{:tool :fd
             :version "10.5.2"}]
           (sut/occurrences fd-step)))
    (is (= (-> fd-step
               (str/replace "10.5.2" "10.6.0")
               (str/replace #"[0-9a-f]{64}" new-sum))
           (sut/replace-checksums (sut/replace-versions fd-step (constantly "10.6.0"))
                                  (fn [tool version]
                                    (when (= [:fd "10.6.0"] [tool version]) new-sum))))))
  (let [dir (fs/create-temp-dir)
        wf (fs/path dir ".github" "workflows" "ci.yml")
        printed (atom [])]
    (fs/create-dirs (fs/parent wf))
    (spit (str wf) fd-step)
    (testing "a new version whose SHA-256 can't be read is left as it is, and told"
      (sut/update-tool-versions (th/recording-printers printed)
                                (str dir)
                                (constantly "10.6.0")
                                (constantly nil))
      (is (= fd-step (slurp (str wf))))
      (is (some #(re-find #"fd" %) (th/printed-by printed :errorln))))
    (testing "else both change together"
      (sut/update-tool-versions (th/recording-printers printed)
                                (str dir)
                                (constantly "10.6.0")
                                (constantly new-sum))
      (is (= (-> fd-step
                 (str/replace "10.5.2" "10.6.0")
                 (str/replace #"[0-9a-f]{64}" new-sum))
             (slurp (str wf)))))))

(deftest tool-versions-env-test
  (testing
    "REQ-MNT-012 the versions read by the workflows from .github/tool-versions.env follow, and only they change"
    (let [dir (fs/create-temp-dir)
          env (fs/path dir ".github" "tool-versions.env")
          text (str "# Versions of the tools\n" "JAVA_VERSION=21.0.13\n"
                    "CLOJURE_CLI_VERSION=1.12.8.1686\n" "BB_VERSION=1.13.230\n"
                    "CLJ_KONDO_VERSION=2026.12.01\n" "ZPRINT_VERSION=1.3.0\n")]
      (fs/create-dirs (fs/parent env))
      (spit (str env) text)
      (is (= [(str (fs/path dir ".github" "tool-versions.env"))] (sut/version-files (str dir))))
      (is (nil? (sut/update-tool-versions (th/recording-printers (atom [])) (str dir) latest-fn)))
      (is (= (-> text
                 (str/replace "21.0.13" "21.0.14")
                 (str/replace "1.12.8.1686" "1.12.9.1700")
                 (str/replace "1.13.230" "1.13.231")
                 (str/replace "2026.12.01" "2026.12.07"))
             (slurp (str env)))))))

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

(deftest cooldown-test
  (testing
    "REQ-MNT-022 a tool version published less than 7 days ago is not adopted yet, an older one is"
    (let [dir (fs/create-temp-dir)
          env (fs/path dir ".github" "tool-versions.env")
          now (java.time.Instant/parse "2026-12-21T00:00:00Z")
          printed (atom [])]
      (fs/create-dirs (fs/parent env))
      (spit (str env) "BB_VERSION=1.13.230\nZPRINT_VERSION=1.2.0\n")
      (sut/update-tool-versions
       (th/recording-printers printed)
       (str dir)
       (fn [tool _]
         ({:babashka "1.13.231"
           :zprint "1.3.0"}
          tool))
       (constantly nil)
       (fn [tool _] (.minus now (java.time.Duration/ofDays (if (= :babashka tool) 3 30))))
       now)
      (is (= "BB_VERSION=1.13.230\nZPRINT_VERSION=1.3.0\n" (slurp (str env))))
      (is (some #(re-find #"babashka .*1\.13\.231.* not adopted yet" %)
                (th/printed-by printed :normalln))))))
