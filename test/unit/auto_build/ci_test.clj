(ns auto-build.ci-test
  "The CI chain of auto-build, whose workflows are copied in every hephaistox project."
  (:require
   [auto-build.tasks.bb-test :as build-bb-test]
   [auto-build.tasks.docs]
   [auto-build.test-helpers  :as th]
   [babashka.fs              :as fs]
   [babashka.process         :as p]
   [clojure.edn              :as edn]
   [clojure.string           :as str]
   [clojure.test             :refer [deftest is testing]]))

(defn- workflow [file] (slurp (str ".github/workflows/" file)))

(defn- includes-all? [s parts] (every? #(str/includes? s %) parts))

(deftest babashka-test
  (testing "REQ-NFR-001 Each namespace of auto-build loads under babashka, tested or not"
    (doseq [n (keys (build-bb-test/sources "." ["src"]))] (is (nil? (require n)) n))))

(deftest long-tests-test
  (testing
    "REQ-QUA-014 the long tests are run on main and once a week, by their own workflow, that nothing waits for"
    (is (includes-all? (workflow "long_tests.yml")
                       ["  push:\n    branches: [main, la]\n"
                        "github.ref_name == github.event.repository.default_branch"
                        "cron: '0 7 * * 1'"
                        "bb test-long"]))
    (is (not (includes-all? (workflow "commit_validation.yml") ["test-long"]))))
  (testing "REQ-QUA-014 the browser and Node.js are installed for a project that has them only"
    (is (includes-all? (workflow "long_tests.yml")
                       ["if: hashFiles('package-lock.json') != ''"
                        "if: env.CHROME_VERSION != ''"
                        "echo \"$CHROME_SHA256  $RUNNER_TEMP/chrome.zip\" | sha256sum -c"])))
  (testing "REQ-MNT-031 the chain can read whether the commit is validated already"
    (is (includes-all? (workflow "commit_validation.yml")
                       ["actions: read" "GH_TOKEN: ${{ github.token }}" "fetch-depth: 0"]))))

(deftest commit-validation-test
  (let [wf (workflow "commit_validation.yml")]
    (testing
      "REQ-SOC-002 socle:REQ-DPT-001 Each push on any branch is tested, on Ubuntu with Java 21"
      (is (includes-all? wf
                         ["push:"
                          "branches: ['**', '!gh-pages']"
                          "ubuntu-24.04"
                          "java-version: ${{ env.JAVA_VERSION }}"
                          "bb gha"]))
      (is (re-find #"(?m)^JAVA_VERSION=21\." (slurp ".github/tool-versions.env"))))
    (testing
      "REQ-QUA-013 the workflow runs bb gha only, so every check runs the same on the computer"
      (is (= #{"prepare" "gha"}
             (set (map second (re-seq #"(?<![\w`])bb ([a-z][\w-]*)(?= 2>&1| &&)" wf)))))
      (let [tasks (:tasks (edn/read-string (slurp "bb.edn")))
            gha (pr-str (get tasks 'gha))]
        (is (includes-all? gha ["bb lint" "bb bb-test" "bb deps-used" "bb resources"]))
        (is (= '(do (shell "bb format") (shell "bb lint") (shell "bb test"))
               (get-in tasks ['bp :task])))))
    (testing "REQ-MNT-031 a commit already validated on its branch is not validated again on main"
      (is (includes-all? wf ["id: commit" "commit_validation.yml/runs?head_sha=$GITHUB_SHA"]))
      (is (= (- (count (re-seq #"(?m)^      - " wf)) 2)
             (count (re-seq #"if: steps.commit.outputs.accepted != 'true'" wf)))))
    (testing "REQ-SOC-002 a new push stops the validation of the former one, never a publication"
      (is (str/includes? wf "cancel-in-progress: true"))
      (doseq [f ["release.yml" "docs.yml"]]
        (is (str/includes? (workflow f) "cancel-in-progress: false") f)))))

(deftest whatever-the-files-test
  (doseq [f (.listFiles (java.io.File. ".github/workflows"))]
    (is (not (re-find #"(?m)^\s*paths(-ignore)?:" (slurp f))) (str f))))

(deftest dependencies-test
  (let [wf (workflow "dependencies.yml")
        dependabot (workflow "dependabot_merge.yml")
        script (slurp ".github/scripts/integrate.sh")]
    (testing
      "REQ-SOC-002 socle:REQ-MAJ-002 Once a week, the dependencies are upgraded and proposed in a pull request"
      (is (includes-all? wf ["cron: '0 5 * * 1'" "bb deps" "create-pull-request"])))
    (testing
      "REQ-SOC-002 socle:REQ-MAJ-005 An upgrade is integrated only once every check of the project succeeded on it"
      (is (str/includes? wf ".github/scripts/integrate.sh \"$PR\""))
      (is (str/includes? dependabot ".github/scripts/integrate.sh \"$pr\""))
      (is (str/includes? dependabot "github.event.workflow_run.conclusion == 'success'"))
      (is (includes-all? script
                         ["for w in commit_validation deps_check vulnerabilities audit links"
                          "gh workflow run \"$w.yml\" --ref \"$branch\""]))
      (is (< (str/index-of script "stays open\"; exit 1") (str/index-of script "gh api -X PATCH"))))
    (testing
      "REQ-SOC-002 socle:REQ-MAJ-006 The integration branch moves to the commit validated, never rebased nor forced"
      (is (includes-all? script ["-q .defaultBranchRef.name" "force=false"]))
      (doseq [s [wf dependabot script]] (is (not (str/includes? s "gh pr merge")))))
    (testing
      "REQ-SOC-002 the branch having moved meanwhile, the upgrade is rebased and validated again"
      (is (str/includes? script "gh pr update-branch \"$pr\" --rebase")))
    (testing
      "REQ-SOC-002 a check that GitHub holds, for a pull request opened by a workflow, is no result: it is started by hand"
      (is (str/includes? script "select(.conclusion != \"action_required\")")))
    (testing
      "REQ-SOC-002 REQ-QUA-014 what follows a commit, documentation or long tests, is started by hand, never a deployment"
      (is (str/includes? script "for w in documentation docs long_tests"))
      (is (not (str/includes? script "deploy"))))))

(def ^:private workflows
  ["commit_validation.yml"
   "dependencies.yml"
   "dependabot_merge.yml"
   "deps_check.yml"
   "docs.yml"
   "long_tests.yml"
   "release.yml"
   "vulnerabilities.yml"])

(deftest docs-test
  (let [wf (workflow "docs.yml")]
    (testing
      "REQ-DOC-010 A commit of main, once validated, has its documentation published, a tag none"
      (is (includes-all? wf
                         ["workflows: [Commit validation]"
                          "types: [completed]"
                          "branches: [main]"
                          "github.event.workflow_run.conclusion == 'success'"
                          "ref: ${{ github.event.workflow_run.head_sha || 'main' }}"
                          "contents: write"
                          "$SPECY_REF"
                          "bb docs -t \"$version\" -m"]))
      (is (not (str/includes? wf "tags:"))))
    (testing "REQ-DOC-010 Nothing waits for it: it is no part of the validation"
      (is (not (str/includes? (workflow "commit_validation.yml") "docs.yml"))))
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
                          "SHELLCHECK_VERSION="
                          "SHELLCHECK_SHA256="
                          "NODE_VERSION="
                          "SPECY_REF="]))
      (doseq [file workflows
              :let [wf (workflow file)]]
        (is (not (re-find #"(?m)^\s*(cli|bb|clj-kondo|zprint|java-version):\s*['\"]?\d" wf)) file)
        (is (not (re-find #"(FD_VERSION|SHELLCHECK_VERSION|SPECY_REF)=[0-9a-f]" wf)) file)
        (when (re-find #"java-version:|setup-clojure" wf)
          (is (< (str/index-of wf "tool-versions.env >> \"$GITHUB_ENV\"")
                 (str/index-of wf "Install java"))
              file))))))

(deftest downloads-tried-again-test
  (testing "REQ-NFR-009 Maven Central through a mirror, Central itself as a fallback"
    (is (= ["https://maven-central.storage-download.googleapis.com/maven2/"
            "https://repo1.maven.org/maven2/"]
           (map :url (vals (sort (:mvn/repos (edn/read-string (slurp "deps.edn"))))))))
    (is (= (:mvn/repos (edn/read-string (slurp "deps.edn")))
           (:mvn/repos (edn/read-string (slurp "bb.edn"))))
        "the tasks too"))
  (doseq [[file command] [["commit_validation.yml" "bb gha"]
                          ["dependencies.yml" "bb deps"]
                          ["deps_check.yml" "bb deps-check"]
                          ["vulnerabilities.yml" "bb vulns"]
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

(deftest advisories-tried-again-test
  (doseq [file ["vulnerabilities.yml" "dependencies.yml"]
          :let [retried (->> (workflow file)
                             (re-find #"grep -qE '([^']+)'")
                             second
                             re-pattern)
                source (slurp "src/auto_build/tasks/vulns.clj")]]
    (testing "REQ-NFR-009 a source of advisories that does not answer is asked again"
      (doseq [text ["A source of advisories did not answer" "npm audit did not answer"]]
        (is (str/includes? source (str "(ex-info \"" text "\"")) [file text])
        (is (re-find retried (str "Message:  clojure.lang.ExceptionInfo: " text " {:status 503}"))
            [file text])))
    (testing "REQ-NFR-009 a vulnerability is not"
      (is (not (re-find retried "org.clojure/clojure 1.11.1 GHSA-vr64-r9qj-h27f HIGH")) file))))

(deftest vulnerabilities-test
  (let [wf (workflow "vulnerabilities.yml")]
    (testing
      "REQ-MNT-021 every push and every morning, the dependencies are checked; a failure on the integration branch proposes a fix at once"
      (is (includes-all? wf
                         ["branches: '**'"
                          "cron: '0 4 * * *'"
                          "bb vulns"
                          "-q .defaultBranchRef.name"
                          "gh workflow run dependencies.yml --ref \"$branch\" -f security=true"])))
    (testing
      "REQ-MNT-027 the fix of a tool or a step is proposed every morning, not at each push, and the chain does not fail"
      (is (includes-all?
           wf
           ["(success() && github.event_name == 'schedule' && steps.vulns.outputs.fix == 'true')"
            "github.event_name == 'schedule' && steps.vulns.outputs.steps == 'true'"
            "gh workflow run deps_check.yml --ref \"$branch\""])))
    (testing
      "REQ-MNT-027 the publication of a demonstrator calls it with these permissions, one more would keep it from starting"
      (is
       (str/includes?
        wf
        "  vulnerabilities:\n    permissions:\n      contents: read\n      actions: write\n    ")))
    (testing "REQ-MNT-027 one issue gives the steps to fix, closed when none is left"
      (is (includes-all? (workflow "deps_check.yml")
                         ["Étapes tierces de la chaîne à corriger"
                          "bb -m auto-build.tasks.vulns >"
                          "gh issue close \"$number\" --comment \"Aucune étape"])))))

(defn- run-with-gh
  "Runs the bash `script`, `gh` being the bash `answers`, with the variables `env`. Returns what it did."
  [script answers env & args]
  (let [dir (th/temp-dir)]
    (doseq [[f content] {"gh" answers
                         "sleep" "exit 0"}
            :let [f (str (fs/path dir f))]]
      (spit f (str "#!/usr/bin/env bash\n" content "\n"))
      (fs/set-posix-file-permissions f "rwxr-xr-x"))
    (spit (str (fs/path dir "script")) script)
    (apply p/shell
           {:out :string
            :err :out
            :continue true
            :extra-env (merge {"PATH" (str dir ":" (System/getenv "PATH"))
                               "GITHUB_REPOSITORY" "o/r"}
                              env)}
           "bash"
           (str (fs/path dir "script"))
           args)))

(defn- accepted?
  "Does the step « Commit already checked » of the workflow `file` accept a commit, `gh` being `answers`?"
  [file answers env]
  (let [output (str (fs/path (th/temp-dir) "output"))
        script (-> (second (re-find #"(?s)id: commit\n.*?run: \|\n(.*?)\n      - " (workflow file)))
                   (str/replace #"(?m)^ {10}" ""))]
    (run-with-gh script
                 answers
                 (merge {"GITHUB_OUTPUT" output
                         "GITHUB_SHA" "abc"
                         "DEFAULT" "la"}
                        env))
    (= "accepted=true\n" (slurp output))))

(deftest commit-already-checked-test
  (let [checked "case $1 in api) echo 1 ;; *) echo 0 ;; esac"
        on (fn [event branch]
             {"GITHUB_EVENT_NAME" event
              "GITHUB_REF_NAME" branch})]
    (doseq [file ["deps_check.yml" "vulnerabilities.yml"]]
      (testing (str "REQ-MNT-031 a commit already checked is not checked again on arrival, " file)
        (is (accepted? file checked (on "push" "la")))
        (is (accepted? file checked (on "push" "main"))))
      (testing (str "REQ-MNT-031 any other run checks it, " file)
        (is (not (accepted? file "echo 0" (on "push" "la"))) "never checked")
        (is (not (accepted? file "exit 1" (on "push" "la"))) "GitHub does not answer")
        (is (not (accepted? file checked (on "push" "ship/a"))))
        (is (not (accepted? file checked (on "schedule" "la"))))
        (is (not (accepted? file checked (on "workflow_dispatch" "la")))))
      (testing (str "REQ-MNT-031 no step of the check runs on an accepted commit, " file)
        (let [steps (rest (str/split (workflow file) #"(?m)^      - name: "))]
          (is (< 6 (count steps)))
          (is (= ["Checkout" "Commit already checked"]
                 (map #(first (str/split-lines %)) (take 2 steps))))
          (doseq [step (drop 2 steps)]
            (is (or (str/includes? step "steps.commit.outputs.accepted != 'true'")
                    ;; after a failure, or on schedule: never on an accepted commit
                    (str/starts-with? step "Propose a fixed version"))
                step)))))
    (testing "REQ-MNT-020 REQ-MNT-031 an issue still open is read again, to be closed"
      (is (not (accepted? "deps_check.yml" "echo 1" (on "push" "la")))))))

(deftest integrate-script-test
  (let [script (slurp ".github/scripts/integrate.sh")
        ;; one check, already green; `behind` tells how far the branch moved, and the move is refused
        answers (fn [behind]
                  (str "case \"$*\" in\n"
                       "  'repo view'*) echo main ;;\n"
                       "  'pr view'*) echo deps/x ;;\n"
                       "  'pr update-branch'*) echo rebased ;;\n"
                       "  *contents*commit_validation*) ;;\n"
                       "  *contents*) exit 1 ;;\n"
                       "  *git/ref/*) echo abc ;;\n"
                       "  *runs*) echo success ;;\n"
                       "  *compare*) echo "
                       behind
                       " ;;\n"
                       "  *PATCH*) echo 'Resource not accessible' >&2; exit 1 ;;\n"
                       "esac"))]
    (testing
      "REQ-SOC-002 a refusal of GitHub ends at once, with its answer, the branch not having moved"
      (let [{:keys [exit out]} (run-with-gh script (answers 0) {} "27")]
        (is (= 1 exit))
        (is (str/includes? out "Resource not accessible") out)
        (is (not (str/includes? out "moved")) out)))
    (testing "REQ-SOC-002 the branch having moved, the pull request is rebased and validated again"
      (let [{:keys [exit out]} (run-with-gh script (answers 2) {} "27")]
        (is (= 1 exit))
        (is (= 3 (count (re-seq #"rebased\n" out))) out)
        (is (str/includes? out "main moves too often") out)))))

;; The rule of main requires two checks; `lint` ended as told
(defn- required-answers
  [lint rule]
  (str "case \"$*\" in\n"
       "  'repo view'*) echo main ;;\n"
       "  'pr view'*) echo deps/x ;;\n"
       "  *rules/branches/main*) "
       rule
       " ;;\n"
       "  *check-runs*) if [ \"$CHECK\" = lint ]; then echo '"
       lint
       " http://lint'; else echo 'success http://tests'; fi ;;\n"
       "  *POST*statuses*) echo \"status $*\" >&2 ;;\n" "  *contents*commit_validation*) ;;\n"
       "  *contents*) exit 1 ;;\n" "  *git/ref/*) echo abc ;;\n"
       "  *runs*) echo success ;;\n" "  *compare*) echo 0 ;;\n"
       "  *PATCH*) echo 'branch moved' >&2 ;;\n" "esac"))

(deftest integrate-required-checks-test
  (let [script (slurp ".github/scripts/integrate.sh")
        rule "printf 'clojure (tests)\\nlint\\n'"
        run (fn [lint rule] (run-with-gh script (required-answers lint rule) {} "27"))
        statuses #(map second (re-seq #"context=(.*?) -f target_url" %))]
    (testing
      "REQ-SOC-002 socle:REQ-DPT-009 the checks the rule requires are written on the commit, before the branch moves"
      (let [{:keys [exit out]} (run "success" rule)]
        (is (= 0 exit) out)
        (is (= ["clojure (tests)" "lint"] (statuses out)) out)
        (is (includes-all? out
                           ["repos/o/r/statuses/abc -f state=success" "target_url=http://lint"]))
        (is (str/includes? out "main is on abc") out)))
    (testing "REQ-SOC-002 socle:REQ-DPT-009 a check that did not succeed is never written as such"
      (doseq [lint ["failure" "null" "skipped"]
              :let [{:keys [out]} (run lint rule)]]
        (is (= ["clojure (tests)"] (statuses out)) out)
        (is (str/includes? out "lint, required on main, has not succeeded on abc") out)))
    (testing
      "REQ-SOC-002 without a rule, or when it can't be read, nothing is written and the branch moves"
      (doseq [rule ["true" "echo '{\"status\":\"403\"}'; exit 1"]
              :let [{:keys [exit out]} (run "success" rule)]]
        (is (= 0 exit) out)
        (is (empty? (statuses out)) out))))
  (testing "REQ-SOC-002 both workflows that integrate have the right to write a status"
    (doseq [f ["dependencies.yml" "dependabot_merge.yml"]]
      (is (includes-all? (workflow f) ["      statuses: write\n" "      checks: read\n"]) f))))

(deftest deps-check-every-branch-test
  (testing "REQ-MNT-011 the check runs at each push, whatever the branch"
    (is (str/includes? (workflow "deps_check.yml") "    branches: ['**', '!gh-pages']\n"))))

(deftest release-test
  (let [wf (workflow "release.yml")]
    (testing
      "REQ-PUB-010 a version is published by the Release workflow, on the commit that was tried"
      (is (includes-all? wf
                         ["workflow_dispatch:"
                          "ref: ${{ inputs.commit }}"
                          "bb deploy -t \"$TAG\" -m \"$MESSAGE\""])))
    (testing "REQ-PUB-010 nothing is tested again: the commit was on its way to main"
      (is (not-any? #(str/includes? wf %) ["vulnerabilities.yml" "bb deps-used"])))
    (testing "REQ-DOC-010 the documentation is online since the commit reached main"
      (is (not (str/includes? wf "docs.yml"))))
    (testing
      "REQ-PUB-014 the private consumers are read with a token of their own, that pushes nothing"
      (is (includes-all? wf ["GH_TOKEN: ${{ secrets.CONSUMERS_TOKEN || github.token }}"]))
      (is (= 1 (count (re-seq #"secrets\." wf))))
      (is (not (re-find #"(?m)^\s+token:" wf))))))

(deftest cooldown-workflows-test
  (testing "REQ-MNT-022 Dependabot and the weekly upgrade wait 7 days, a security fix does not"
    (is (includes-all? (slurp ".github/dependabot.yml") ["cooldown:" "default-days: 7"]))
    (is (includes-all? (workflow "dependencies.yml") ["security:" "--security"]))))

(deftest dependabot-test
  (testing "REQ-SOC-002 socle:REQ-MAJ-003 Dependabot proposes the fixes of the GitHub actions"
    (is (includes-all? (slurp ".github/dependabot.yml") ["package-ecosystem: github-actions"]))))

(deftest weekly-upgrade-checked-test
  (testing "REQ-SOC-002 the checks can be started by hand on the branch of an upgrade"
    (doseq [f ["commit_validation.yml" "deps_check.yml" "vulnerabilities.yml"]]
      (is (str/includes? (workflow f) "workflow_dispatch:") f)))
  (testing "REQ-SOC-002 a vulnerable upgrade does not start the upgrade again"
    (is (str/includes? (workflow "vulnerabilities.yml")
                       "github.ref_name == github.event.repository.default_branch)"))))

(deftest npm-at-the-fixed-version-test
  (testing
    "REQ-NFR-008 socle:REQ-CHD-012 npm is the one of the fixed Node.js, not the one of the runner"
    (doseq [[file command] {"vulnerabilities.yml" "if bb vulns"
                            "dependencies.yml" "if bb deps"
                            "docs.yml" "npm ci"}
            :let [wf (workflow file)
                  node (str/index-of wf "node-version: ${{ env.NODE_VERSION }}")]]
      (is (and node (< node (str/index-of wf command))) file))))

(deftest cache-test
  (testing "REQ-SOC-002 each workflow has its own cache"
    (doseq [file workflows
            :let [wf (workflow file)]
            :when (str/includes? wf "actions/cache@")]
      (is (str/includes? wf "key: cljdeps-${{ github.workflow }}-") file)))
  (testing "REQ-NFR-009 the validation takes the cache saved every morning on main when it has none"
    (is (includes-all?
         (workflow "commit_validation.yml")
         ["            cljdeps-${{ github.workflow }}-\n            cljdeps-Vulnerabilities-\n"]))
    (is (includes-all? (workflow "vulnerabilities.yml") ["name: Vulnerabilities\n" "schedule:"]))))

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
