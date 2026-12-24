(ns auto-build.tasks.tool-versions-test
  (:require
   [auto-build.tasks.cooldown      :as cooldown]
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
        wf (fs/path dir "tools" "ci-tools.sh")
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
        env (fs/path dir ".github" "tool-versions.env")
        sh (fs/path dir "clevercloud" "build.sh")
        dep (fs/path dir "node_modules" "x" "install.sh")
        printed (atom [])]
    (doseq [f [wf sh dep]] (fs/create-dirs (fs/parent f)))
    (spit (str wf) workflow)
    (spit (str env) "BB_VERSION=1.13.230\n")
    (spit (str sh) "CLOJURE_VERSION=1.12.8.1686\n")
    (spit (str dep) "CLOJURE_VERSION=1.12.8.1686\n")
    (is (nil? (sut/update-tool-versions (th/recording-printers printed) (str dir) latest-fn)))
    (testing
      "REQ-MNT-012 socle:REQ-MAJ-008 a version written in a workflow is told, the workflow is not changed"
      (is (= workflow (slurp (str wf))))
      (is (th/printed? printed :errorln "babashka, clj-kondo, zprint, Java written in")))
    (is (= "BB_VERSION=1.13.231\n" (slurp (str env))))
    (is (= "CLOJURE_VERSION=1.12.9.1700\n" (slurp (str sh))))
    (is (= "CLOJURE_VERSION=1.12.8.1686\n" (slurp (str dep)))
        "the files of dependencies are left alone")
    (is (some #(re-find #"babashka is now .*1\.13\.231.* instead of 1\.13\.230" %)
              (th/printed-by printed :normalln)))
    (testing "a latest version that can't be read is told, and does not fail"
      (reset! printed [])
      (is (nil?
           (sut/update-tool-versions (th/recording-printers printed) (str dir) (constantly nil))))
      (is
       (= 2 (count (filter #(str/starts-with? % "Can't read") (th/printed-by printed :errorln)))))))
  (testing
    "socle:REQ-MAJ-007 a version too recent waits, unless it fixes a vulnerability of the tool"
    (let [now (java.time.Instant/parse "2026-12-24T00:00:00Z")
          upgraded (fn [fixes?]
                     (let [dir (fs/create-temp-dir)
                           f (fs/path dir "build.sh")]
                       (spit (str f) "BB_VERSION=1.13.230\nZPRINT_VERSION=1.2.0\n")
                       (sut/update-tool-versions (th/recording-printers (atom []))
                                                 (str dir)
                                                 latest-fn
                                                 (constantly nil)
                                                 (constantly now)
                                                 now
                                                 fixes?)
                       (slurp (str f))))]
      (is (= "BB_VERSION=1.13.230\nZPRINT_VERSION=1.2.0\n" (upgraded (constantly false))))
      (is (= "BB_VERSION=1.13.231\nZPRINT_VERSION=1.2.0\n"
             (upgraded (fn [tool version new-version]
                         (= [:babashka "1.13.230" "1.13.231"] [tool version new-version]))))))))

(def browser-tools
  (str "CHROME_VERSION=159.0.8154.59\nCHROME_SHA256="
       (str/join (repeat 64 "b"))
       "\nIMAGEMAGICK_VERSION=7.1.2-37\nIMAGEMAGICK_SHA256="
       (str/join (repeat 64 "c"))
       "\nINTER_VERSION=4.1\nINTER_SHA256="
       (str/join (repeat 64 "d"))
       "\n"))

(deftest clojure-cli-checksum-test
  (testing "REQ-MNT-012 the SHA-256 of the installer of the Clojure CLI follows its version"
    (let [env (str "CLOJURE_CLI_VERSION=1.12.8.1686\nCLOJURE_CLI_SHA256="
                   (str/join (repeat 64 "b"))
                   "\n")]
      (is (= (str "CLOJURE_CLI_VERSION=1.12.9.1700\nCLOJURE_CLI_SHA256=" new-sum "\n")
             (-> env
                 (sut/replace-versions (constantly "1.12.9.1700"))
                 (sut/replace-checksums (fn [tool version]
                                          (when (= [:clojure-cli "1.12.9.1700"] [tool version])
                                            new-sum))))))
      (is (str/ends-with? (sut/clojure-cli-url "1.12.9.1700") "/1.12.9.1700/linux-install.sh")))))

(deftest tools-of-the-browser-tests-test
  (testing
    "REQ-MNT-012 Chrome, ImageMagick and Inter follow in the scripts, each with its own SHA-256"
    (is (= [{:tool :chrome
             :version "159.0.8154.59"}
            {:tool :imagemagick
             :version "7.1.2-37"}
            {:tool :inter
             :version "4.1"}]
           (sut/occurrences browser-tools)))
    (is (= (-> browser-tools
               (str/replace "7.1.2-37" "7.1.2-38")
               (str/replace (str/join (repeat 64 "c")) new-sum))
           (-> browser-tools
               (sut/replace-versions (fn [tool _] (when (= :imagemagick tool) "7.1.2-38")))
               (sut/replace-checksums (fn [tool _] (when (= :imagemagick tool) new-sum)))))))
  (testing "Node.js follows in the file the workflows read, never in a workflow"
    (is (= [{:tool :node
             :version "26.15.0"}]
           (sut/occurrences "NODE_VERSION=26.15.0\n          node-version: '26.15.0'\n")))))

(deftest latest-node-test
  (let [index (str "[{\"version\":\"v27.1.0\",\"date\":\"2026-12-17\",\"npm\":\"12\"},\n"
                   "{\"version\":\"v26.15.1\",\"date\":\"2026-12-16\",\"npm\":\"12\"},\n"
                   "{\"version\":\"v26.15.0\",\"date\":\"2026-12-07\",\"npm\":\"12\"}]")]
    (is (= {:version "26.15.1"
            :date "2026-12-16"}
           (sut/latest-node index "26"))
        "in its major version")
    (is (nil? (sut/latest-node nil "26")) "unreadable")))

(deftest chrome-candidates-test
  (is (= ["159.0.8154.112" "159.0.8154.107"]
         (sut/chrome-candidates
          "159.0.8154.59"
          ["158.0.8127.107" "159.0.8154.59" "159.0.8154.107" "159.0.8154.112" "161.0.8219.4"]
          ["159.0.8154.58" "158.0.8127.107"]))
      "above the version, of a stable build, latest first"))

(deftest shellcheck-and-ubuntu-snapshot-test
  (testing
    "REQ-MNT-012 shellcheck and the date of the Ubuntu archive follow in the file the workflows read"
    (let [env (str "SHELLCHECK_VERSION=0.11.0\nSHELLCHECK_SHA256="
                   (str/join (repeat 64 "e"))
                   "\nUBUNTU_SNAPSHOT=20261208T000000Z\n")]
      (is (= [{:tool :shellcheck
               :version "0.11.0"}
              {:tool :ubuntu-snapshot
               :version "20261208T000000Z"}]
             (sut/occurrences env)))
      (is (= (str "SHELLCHECK_VERSION=0.12.0\nSHELLCHECK_SHA256="
                  new-sum
                  "\nUBUNTU_SNAPSHOT=20261215T000000Z\n")
             (-> env
                 (sut/replace-versions (fn [tool _]
                                         ({:shellcheck "0.12.0"
                                           :ubuntu-snapshot "20261215T000000Z"}
                                          tool)))
                 (sut/replace-checksums (fn [tool _] (when (= :shellcheck tool) new-sum))))))))
  (testing
    "REQ-MNT-022 the archive is taken as it was 7 days ago, never at an earlier date than the fixed one"
    (let [now (java.time.Instant/parse "2026-12-22T15:30:00Z")
          snapshot (sut/latest-ubuntu-snapshot "20261208T000000Z" now)]
      (is (= "20261215T000000Z" snapshot))
      (is (cooldown/old-enough? (sut/snapshot-date snapshot) now))
      (is (= "20261220T000000Z" (sut/latest-ubuntu-snapshot "20261220T000000Z" now))))))

(deftest specy-test
  (let [sha #(str/join (repeat 40 %))
        entry (fn [c date]
                (str "<entry>\n<id>tag:github.com,2008:Grit::Commit/"
                     (sha c)
                     "</id>\n<title>t</title>\n<updated>"
                     date
                     "</updated>\n</entry>"))
        commits (sut/feed-commits (str "<feed><updated>2026-12-20T00:00:00Z</updated>"
                                       (entry "c" "2026-12-20T00:00:00Z")
                                       (entry "b" "2026-12-10T00:00:00Z")
                                       (entry "a" "2026-12-01T00:00:00Z")
                                       "</feed>"))
        now (java.time.Instant/parse "2026-12-23T00:00:00Z")]
    (testing "REQ-MNT-012 the commit of specy follows in the file the workflows read"
      (is (= [{:tool :specy
               :version (sha "a")}]
             (sut/occurrences (str "SPECY_REF=" (sha "a") "\n"))))
      (is (= [(sha "c") (sha "b") (sha "a")] (map :sha commits))))
    (testing "REQ-MNT-022 the latest commit published since 7 days, never one before the fixed one"
      (is (= (sha "b") (sut/latest-commit (sha "a") commits now)))
      (is (= (sha "b") (sut/latest-commit (sha "b") commits now)))
      (is (= (sha "c") (sut/latest-commit (sha "c") commits now)))
      (is (= (sha "b") (sut/latest-commit (sha "9") commits now)) "too old to be in the feed"))
    (is (nil? (sut/latest-commit (sha "a") (sut/feed-commits nil) now)) "unreadable")))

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

(deftest between-test
  (testing
    "REQ-MNT-012 the whole versions above the present one, up to the latest, compared by numbers"
    (is (= ["1.10.0" "1.9.0"]
           (sut/between
            "1.2.0"
            "1.10.0"
            ["1.2.0" "1.9.0" "1.10.0" "1.9.0" "1.10.0-beta1" "2.0.0" "0.9" "1.10.0+1"])))
    (is (= ["7.1.2-38" "7.1.2-9"]
           (sut/between "7.1.2-8" "7.1.2-38" ["7.1.2-9" "7.1.2-38" "7.1.2-39"])))
    (is (empty? (sut/between "1" "2" nil)))))

(deftest choose-version-test
  (let [versions ["1.4" "1.3" "1.2" "1.1"]
        old? #{"1.2" "1.1"}
        choose (fn [fixes?] (sut/choose-version "1.0" versions old? fixes?))]
    (testing "REQ-MNT-022 the latest old enough, not only the very latest looked at"
      (is (= "1.2" (choose (constantly false))))
      (is (= "1.0" (sut/choose-version "1.0" versions (constantly false) (constantly false)))))
    (testing "REQ-MNT-022 the oldest too recent that fixes what the one old enough does not"
      (is (= "1.3" (choose (fn [from to] (and (= "1.2" from) (#{"1.3" "1.4"} to)))))))))

(deftest version-between-adopted-test
  (testing "REQ-MNT-022 the latest too recent, one between is adopted, and the latest told"
    (let [now (java.time.Instant/parse "2026-12-24T00:00:00Z")
          dir (fs/create-temp-dir)
          f (fs/path dir "build.sh")
          printed (atom [])]
      (spit (str f) "BB_VERSION=1.0.0\n")
      (sut/update-tool-versions (th/recording-printers printed)
                                (str dir)
                                (with-meta (constantly "1.2.0")
                                           {:versions (constantly ["1.2.0" "1.1.0"])})
                                (constantly nil)
                                (fn [_ v] (if (= "1.1.0" v) java.time.Instant/EPOCH now))
                                now)
      (is (= "BB_VERSION=1.1.0\n" (slurp (str f))))
      (is (th/printed? printed :normalln "`1.2.0` not adopted yet")))))

(deftest version-sources-test
  (testing "REQ-MNT-022 the date of any version of Node.js"
    (let
      [index
       "[{\"version\":\"v26.2.0\",\"date\":\"2026-12-20\"},{\"version\":\"v26.1.0\",\"date\":\"2026-11-01\"}]"]
      (is (= "2026-11-01" (sut/node-date index "26.1.0")))
      (is (nil? (sut/node-date index "26.1")))))
  (testing "REQ-MNT-012 the versions of Java as they are fixed, without their build"
    (is (= ["21.0.13"]
           (sut/java-versions {"versions" [{"major" 21
                                            "minor" 0
                                            "security" 13
                                            "patch" 1}]})))))

(deftest linked-directory-test
  (testing "REQ-MNT-012 the versions are read and upgraded through a symbolic link to the project"
    (let [dir (th/temp-dir)
          link (str (fs/path (th/temp-dir) "link"))
          f (fs/path dir "build.sh")]
      (spit (str f) "BB_VERSION=1.13.230\n")
      (fs/create-sym-link link dir)
      (is (= 1 (count (sut/version-files link))))
      (sut/update-tool-versions (th/recording-printers (atom [])) link latest-fn)
      (is (= "BB_VERSION=1.13.231\n" (slurp (str f)))))))
