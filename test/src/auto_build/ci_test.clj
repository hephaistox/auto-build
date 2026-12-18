(ns auto-build.ci-test
  "The CI chain of auto-build, whose workflows are copied in every hephaistox project."
  (:require
   [auto-build.tasks.docs]
   [clojure.edn    :as edn]
   [clojure.string :as str]
   [clojure.test   :refer [deftest is testing]]))

(defn- workflow [file] (slurp (str ".github/workflows/" file)))

(defn- includes-all? [s parts] (every? #(str/includes? s %) parts))

(deftest jvm-test
  (testing
    "REQ-NFR-001 In the JVM, babashka/fs and babashka/process are the only additional dependencies"
    (is (= #{'babashka/fs 'babashka/process}
           (set (keys (get-in (edn/read-string (slurp "deps.edn"))
                              [:aliases :for-clj-repl :extra-deps])))))))

(deftest commit-validation-test
  (let [wf (workflow "commit_validation.yml")]
    (testing
      "REQ-NFR-002 Each push on any branch is linted, its format checked and tested, on Ubuntu with Java 21"
      (is (includes-all? wf
                         ["push:"
                          "branches: '**'"
                          "ubuntu-24.04"
                          "java-version: '21."
                          "bb lint"
                          "bb format"
                          "bb gha"])))
    (testing "REQ-NFR-003 The CI fails when its formatting changes a file"
      (is (< (str/index-of wf "bb format") (str/index-of wf "fail-if-not-clean: true"))))))

(deftest dependencies-test
  (let [wf (workflow "dependencies.yml")]
    (testing
      "REQ-MNT-006 Once a week, the dependencies are upgraded, proposed in a pull request and validated"
      (is (includes-all? wf
                         ["cron: '0 5 * * 1'"
                          "bb deps"
                          "create-pull-request"
                          "uses: ./.github/workflows/commit_validation.yml"])))
    (testing "REQ-MNT-008 An upgrade is merged only once validated"
      (is (str/includes? wf "needs: [upgrade, validate]"))
      (is (str/includes? (workflow "dependabot_merge.yml")
                         "github.event.workflow_run.conclusion == 'success'")))
    (testing "REQ-MNT-009 A validated upgrade is merged on main without intervention"
      (is (str/includes? wf "gh pr merge"))
      (is (str/includes? (workflow "dependabot_merge.yml") "gh pr merge")))))

(def ^:private workflows
  ["commit_validation.yml" "dependencies.yml" "dependabot_merge.yml" "deps_check.yml" "docs.yml"])

(deftest docs-test
  (let [wf (workflow "docs.yml")]
    (testing
      "REQ-DOC-010 A pushed tag publishes the documentation of its version, in gh-pages and in the wiki"
      (is (includes-all? wf
                         ["tags: ['[0-9]*']"
                          "contents: write"
                          ".wiki.git\" docs/wiki"
                          "SPECY_REF="
                          "bb docs -t \"$TAG\" -m \"$message\""]))
      (is (< (str/index-of wf "Clone the wiki") (str/index-of wf "bb docs -t"))))
    (testing "REQ-DOC-006 The models are read in specs/, as in every hephaistox project"
      (is (= "specs" auto-build.tasks.docs/specy-dir)))))

(deftest fixed-versions-test
  (doseq [file workflows
          :let [wf (workflow file)]]
    (testing (str "REQ-NFR-008 "
                  file
                  ": each action at a commit, a fixed image, Java at a full version")
      (is (every? #(re-matches #"(?:[\w.-]+/[\w.-]+@[0-9a-f]{40}|\./.*)" %)
                  (map second (re-seq #"uses:\s*(\S+)" wf))))
      (is (not (str/includes? wf "ubuntu-latest")))
      (is (every? #(re-matches #"'\d+\.\d+\.\d+'" %)
                  (map second (re-seq #"java-version:\s*(\S+)" wf))))
      (is (not (str/includes? wf "apt-get install"))
          "no tool at the version the image happens to have"))))

(deftest downloads-tried-again-test
  (testing "REQ-NFR-009 Maven Central through a mirror, Central itself as a fallback"
    (is (= ["https://maven-central.storage-download.googleapis.com/maven2/"
            "https://repo1.maven.org/maven2/"]
           (map :url (vals (sort (:mvn/repos (edn/read-string (slurp "deps.edn")))))))))
  (doseq [[file command] [["commit_validation.yml" "bb gha"]
                          ["dependencies.yml" "bb deps"]
                          ["deps_check.yml" "bb deps-check"]]
          :let [wf (workflow file)]]
    (testing (str "REQ-NFR-009 "
                  file
                  ": the dependencies cached before any bb call, a refusal tried again")
      (is (< (str/index-of wf "actions/cache@")
             (apply min (keep #(str/index-of wf %) ["run: bb" "if bb"]))))
      (is (str/includes? wf (str "for attempt in 1 2 3; do\n            if " command " 2>&1")))
      (is (str/includes? wf "status code: 429")))))

(deftest dependabot-test
  (testing "REQ-MNT-007 Dependabot proposes the fixes of the GitHub actions"
    (is (includes-all? (slurp ".github/dependabot.yml") ["package-ecosystem: github-actions"]))))
