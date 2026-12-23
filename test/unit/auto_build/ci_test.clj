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
    "REQ-NFR-001 In the JVM, the only additional dependencies are libraries built in babashka"
    (is (= #{'babashka/fs 'babashka/process 'cheshire/cheshire 'hiccup/hiccup
             'io.github.nextjournal/markdown}
           (set (keys (get-in (edn/read-string (slurp "deps.edn"))
                              [:aliases :for-clj-repl :extra-deps])))))))

(deftest commit-validation-test
  (let [wf (workflow "commit_validation.yml")]
    (testing
      "REQ-SOC-002 socle:REQ-DPT-001 Each push on any branch is linted, its format checked and tested, on Ubuntu with Java 21"
      (is (includes-all? wf
                         ["push:"
                          "branches: '**'"
                          "ubuntu-24.04"
                          "java-version: ${{ env.JAVA_VERSION }}"
                          "bb lint"
                          "bb format"
                          "bb gha"]))
      (is (re-find #"(?m)^JAVA_VERSION=21\." (slurp ".github/tool-versions.env"))))
    (testing "REQ-SOC-002 socle:REQ-DPT-001 The CI fails when its formatting changes a file"
      (is (< (str/index-of wf "bb format") (str/index-of wf "fail-if-not-clean: true"))))))

(deftest dependencies-test
  (let [wf (workflow "dependencies.yml")]
    (testing
      "REQ-SOC-002 socle:REQ-MAJ-002 Once a week, the dependencies are upgraded, proposed in a pull request and validated"
      (is (includes-all? wf
                         ["cron: '0 5 * * 1'"
                          "bb deps"
                          "create-pull-request"
                          "uses: ./.github/workflows/commit_validation.yml"])))
    (testing "REQ-SOC-002 socle:REQ-MAJ-005 An upgrade is merged only once validated"
      (is (str/includes? wf "needs: [upgrade, validate, deps-check, vulnerabilities]"))
      (let [dependabot (workflow "dependabot_merge.yml")]
        (is (str/includes? dependabot "github.event.workflow_run.conclusion == 'success'"))
        (is (< (str/index-of dependabot "gh pr checks \"$pr\" --watch")
               (str/index-of dependabot "gh pr merge"))
            "every other check of the pull request is waited for")))
    (testing
      "REQ-SOC-002 socle:REQ-MAJ-006 A validated upgrade is merged on main without intervention"
      (is (str/includes? wf "gh pr merge"))
      (is (str/includes? (workflow "dependabot_merge.yml") "gh pr merge")))))

(def ^:private workflows
  ["commit_validation.yml"
   "dependencies.yml"
   "dependabot_merge.yml"
   "deps_check.yml"
   "docs.yml"
   "release.yml"
   "vulnerabilities.yml"])

(deftest docs-test
  (let [wf (workflow "docs.yml")]
    (testing "REQ-DOC-010 A pushed tag publishes the documentation of its version, in gh-pages"
      (is
       (includes-all?
        wf
        ["tags: ['[0-9]*']" "contents: write" "$SPECY_REF" "bb docs -t \"$TAG\" -m \"$message\""])))
    (testing "REQ-DOC-006 The models are read in specs/, as in every hephaistox project"
      (is (= "specs" auto-build.tasks.docs/specy-dir)))))

(deftest fixed-versions-test
  (doseq [file workflows
          :let [wf (workflow file)]]
    (testing (str "REQ-NFR-008 "
                  file
                  ": each action at a commit, a fixed image, Java at a full version")
      (is (every? #(re-matches #"(?:[\w.-]+/[\w.-]+@[0-9a-f]{40}|\./.*)" %)
                  (map second (re-seq #"(?m)^\s*(?:- )?uses:\s*(\S+)" wf))))
      (is (not (str/includes? wf "ubuntu-latest")))
      (is (every? #(= "${{" %) (map second (re-seq #"java-version:\s*(\S+)" wf)))
          "Java read from .github/tool-versions.env")
      (is (not (str/includes? wf "apt-get install"))
          "no tool at the version the image happens to have"))))

(deftest permissions-test
  (doseq [file workflows
          :let [jobs (second (str/split (workflow file) #"(?m)^jobs:\n"))]]
    (testing (str "REQ-SOC-002 "
                  file
                  ": each job declares the rights it needs, none is left to the default token")
      (doseq [job (rest (str/split (str "\n" jobs) #"\n(?=  [\w-]+:(?:\n|$))"))]
        (is (re-find #"(?m)^    permissions:$" job) (first (str/split-lines job))))
      (is (not (str/includes? jobs "write-all"))))))

(deftest tool-versions-env-test
  (let [env (slurp ".github/tool-versions.env")]
    (testing
      "REQ-MNT-012 socle:REQ-MAJ-008 the versions of the tools are out of the workflows, which read them"
      (is (re-find #"(?m)^JAVA_VERSION=\d+\.\d+\.\d+$" env) "Java at a full version")
      (is (includes-all? env
                         ["CLOJURE_CLI_VERSION="
                          "BB_VERSION="
                          "CLJ_KONDO_VERSION="
                          "ZPRINT_VERSION="
                          "FD_VERSION="
                          "FD_SHA256="
                          "SPECY_REF="]))
      (doseq [file workflows
              :let [wf (workflow file)]]
        (is (not (re-find #"(?m)^\s*(cli|bb|clj-kondo|zprint|java-version):\s*['\"]?\d" wf)) file)
        (is (not (re-find #"(FD_VERSION|SPECY_REF)=[0-9a-f]" wf)) file)
        (when (re-find #"java-version:|setup-clojure" wf)
          (is (< (str/index-of wf "tool-versions.env >> \"$GITHUB_ENV\"")
                 (str/index-of wf "Install java"))
              file))))))

(deftest downloads-tried-again-test
  (testing "REQ-NFR-009 Maven Central through a mirror, Central itself as a fallback"
    (is (= ["https://maven-central.storage-download.googleapis.com/maven2/"
            "https://repo1.maven.org/maven2/"]
           (map :url (vals (sort (:mvn/repos (edn/read-string (slurp "deps.edn")))))))))
  (doseq [[file command] [["commit_validation.yml" "bb gha"]
                          ["dependencies.yml" "bb deps"]
                          ["deps_check.yml" "bb deps-check"]
                          ["vulnerabilities.yml" "bb vulns"]
                          ["release.yml" "bb deps-used"]
                          ["docs.yml" "bb docs"]]
          :let [wf (workflow file)]]
    (testing (str "REQ-NFR-009 "
                  file
                  ": the dependencies cached before any bb call, a refusal tried again")
      (is (< (str/index-of wf "actions/cache@")
             (apply min (keep #(str/index-of wf %) ["run: bb" "if bb"]))))
      (is (re-find (re-pattern
                    (str
                     "for attempt in 1 2 3; do\n(?:            (?:#|git) [^\n]*\n)*            if "
                     command
                     "[^\n]* 2>&1"))
                   wf))
      (is (str/includes? wf "(HTTP|status code:) (429|5[0-9][0-9])")))))

(deftest vulnerabilities-test
  (let [wf (workflow "vulnerabilities.yml")]
    (testing
      "REQ-MNT-021 every push and every morning, the dependencies are checked; a failure on the integration branch proposes a fix at once"
      (is (includes-all?
           wf
           ["branches: '**'"
            "cron: '0 4 * * *'"
            "bb vulns"
            "-q .defaultBranchRef.name"
            "gh workflow run dependencies.yml --ref \"$branch\" -f security=true"])))))

(deftest release-test
  (let [wf (workflow "release.yml")]
    (testing
      "REQ-PUB-010 a version is published by the Release workflow, delivered content checked before"
      (is (includes-all? wf
                         ["workflow_dispatch:"
                          "uses: ./.github/workflows/vulnerabilities.yml"
                          "bb deps-used"
                          "bb deploy -t \"$TAG\" -m \"$MESSAGE\""
                          "uses: ./.github/workflows/docs.yml"]))
      (is (< (str/index-of wf "if bb deps-used") (str/index-of wf "bb deploy -t"))))))

(deftest cooldown-workflows-test
  (testing "REQ-MNT-022 Dependabot and the weekly upgrade wait 7 days, a security fix does not"
    (is (includes-all? (slurp ".github/dependabot.yml") ["cooldown:" "default-days: 7"]))
    (is (includes-all? (workflow "dependencies.yml") ["security:" "--security"]))))

(deftest dependabot-test
  (testing "REQ-SOC-002 socle:REQ-MAJ-003 Dependabot proposes the fixes of the GitHub actions"
    (is (includes-all? (slurp ".github/dependabot.yml") ["package-ecosystem: github-actions"]))))

(deftest weekly-upgrade-checked-test
  (testing
    "REQ-SOC-002 the upgrade proposed is validated and its dependencies checked on its branch before it is merged"
    (let [wf (workflow "dependencies.yml")]
      (is (includes-all? wf
                         ["uses: ./.github/workflows/commit_validation.yml"
                          "uses: ./.github/workflows/deps_check.yml"
                          "uses: ./.github/workflows/vulnerabilities.yml"
                          "needs: [upgrade, validate, deps-check, vulnerabilities]"])))
    (is (includes-all? (workflow "vulnerabilities.yml")
                       ["workflow_call:" "ref: ${{ inputs.ref }}" "failure() && inputs.ref == ''"])
        "a vulnerable upgrade does not start the upgrade again")
    (is (includes-all?
         (workflow "deps_check.yml")
         ["workflow_call:" "workflow_dispatch:" "ref: ${{ inputs.ref }}" "inputs.ref == ''"]))))

(deftest merge-validated-on-main-test
  (testing
    "REQ-SOC-002 a merge by a workflow, which triggers no workflow, starts the checks of the integration branch by hand"
    (doseq [wf ["dependencies.yml" "dependabot_merge.yml"]]
      (is (includes-all? (workflow wf)
                         ["actions: write"
                          "-q .defaultBranchRef.name"
                          "for w in commit_validation deps_check vulnerabilities audit"
                          "gh workflow run \"$w.yml\" --ref \"$branch\""])
          wf))
    (is (str/includes? (workflow "commit_validation.yml") "workflow_dispatch:"))))

(deftest socle-issue-test
  (let [wf (workflow "deps_check.yml")]
    (testing
      "REQ-MNT-020 Once a week and on main, one issue lists the requirements of the socle to classify, closed when none is left"
      (is (includes-all? wf
                         ["cron: '0 6 * * 1'"
                          "issues: write"
                          "bb socle --markdown"
                          "gh issue edit"
                          "gh issue create"
                          "gh issue close"
                          "github.ref_name == github.event.repository.default_branch"])))))
