(ns auto-build.ci-test
  "The CI chain of auto-build, whose workflows are copied in every hephaistox project."
  (:require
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
                          "ubuntu-latest"
                          "java-version: '21'"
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

(deftest dependabot-test
  (testing "REQ-MNT-007 Dependabot proposes the fixes of the GitHub actions"
    (is (includes-all? (slurp ".github/dependabot.yml") ["package-ecosystem: github-actions"]))))
