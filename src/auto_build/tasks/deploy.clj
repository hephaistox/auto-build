(ns auto-build.tasks.deploy
  (:require
   [auto-build.os.cli-opts      :as build-cli-opts]
   [auto-build.os.cmd           :as    build-cmd
                                :refer [analyze-if-success analyze-res execute-if-success]]
   [auto-build.os.exit-codes    :as build-exit-codes]
   [auto-build.tasks.repo-state :as repo-state]
   [babashka.process            :as p]
   [clojure.edn                 :as edn]
   [clojure.string              :as str]
   [clojure.walk                :as walk]))

;; ********************************************************************************
;; *** Task setup
;; ********************************************************************************

(def cli-opts
  (-> []
      (concat build-cli-opts/help-options
              build-cli-opts/verbose-options
              [["-t" "--tag TAG" "Tag name, e.g. 1.3.2"]
               ["-m" "--message MESSAGE" "Message for tag"]])
      build-cli-opts/parse-cli-args))

(def verbose (get-in cli-opts [:options :verbose]))

(def tag (get-in cli-opts [:options :tag]))

(def message (get-in cli-opts [:options :message]))

(def validation-workflow
  "The workflow whose last run on the target branch validates a version."
  "commit_validation.yml")

(defn gh-run-list-cmd
  "Lists the last run of the validation workflow for `commit`, the one to tag, whatever the branch it ran on: a commit
  validated on a branch reaches main unchanged, and is not validated again there."
  [commit]
  ["gh" "run" "list" "--commit" commit "--workflow" validation-workflow "--limit" "1"])

(defn head-commit
  "The commit `app-dir` is on, `nil` when it can't be read."
  [app-dir]
  (let [{:keys [exit out]} (p/shell {:dir app-dir
                                     :out :string
                                     :err :string
                                     :continue true}
                                    "git rev-parse HEAD")]
    (when (zero? exit) (str/trim out))))

(defn last-run-status
  "Status of the run described by `line`, a tab separated line of `gh run list`, `:no-run` when there is none."
  [line]
  (if (str/blank? line)
    {:status :no-run}
    (cond-> {:run-id (->> (str/split line #"\t")
                          (drop 6)
                          first)}
      (re-find #"^completed\tsuccess" line) (assoc :status :success)
      (re-find #"^completed\t(?!success)" line) (assoc :status :run-failed)
      (not (re-find #"^completed\t" line)) (assoc :status :wip))))


;; ********************************************************************************
;; *** Versions: published by the chain, candidate first
;; ********************************************************************************

(defn in-ci?
  "Is the task run by the chain (GitHub Actions)? A version is published by it only (socle:REQ-CHD-001)."
  []
  (= "true" (System/getenv "GITHUB_ACTIONS")))

(defn candidate?
  "Is `tag` the one of a version candidate, `<version>-rc.<n>`?"
  [tag]
  (some? (re-matches #".+-rc\.\d+" (str tag))))

(defn candidate-of
  "The tag among `tags`, those of the commit to publish, of a version candidate of `version`; `nil` when none."
  [version tags]
  (some
   #(when (re-matches (re-pattern (str (java.util.regex.Pattern/quote version) "-rc\\.\\d+")) %) %)
   tags))

(defn pinned-shas
  "The `:git/sha` that `edn`, the content of a `bb.edn` or a `deps.edn`, pins for the dependency `coordinate`."
  [edn coordinate]
  (let [found (atom #{})]
    (walk/postwalk (fn [x]
                     (when (map? x)
                       (when-let [sha (get-in x [coordinate :git/sha])] (swap! found conj sha)))
                     x)
                   edn)
    @found))

(defn- gh-out
  "The trimmed output of the `gh` command `args`, `nil` when it fails."
  [& args]
  (let [{:keys [exit out]} (apply p/shell
                                  {:out :string
                                   :err :string
                                   :continue true}
                                  "gh"
                                  args)]
    (when (zero? exit) (str/trim out))))

(defn consumer-branch
  "The repository and the branch read of the internal consumer `consumer`: `owner/name`, on main, or
  `owner/name@branch`."
  [consumer]
  (let [[repo branch] (str/split consumer #"@" 2)] [repo (or (not-empty branch) "main")]))

(defn repositories
  "The default branch of each repository of `owner` that is not archived and that the GitHub CLI can read, by its full
  name; `nil` when they can't be."
  [owner]
  (some->> (gh-out "api"
                   "--paginate" (str "orgs/" owner "/repos?per_page=100")
                   "-q" ".[] | select(.archived | not) | .full_name + \"\\t\" + .default_branch")
           str/split-lines
           (keep #(re-matches #"(\S+)\t(\S+)" %))
           (into {} (map (comp vec rest)))))

(defn deps-files
  "The `bb.edn` and `deps.edn` files of the `branch` of `repo`, those of its sub-projects included."
  [repo branch]
  (some->> (gh-out "api" (str "repos/" repo "/git/trees/" branch "?recursive=1")
                   "-q" ".tree[] | select(.type == \"blob\") | .path")
           str/split-lines
           (filter #(re-find #"(^|/)(bb|deps)\.edn$" %))))

(defn- repo-pins
  "The shas the `branch` of `repo` pins for `coordinate`."
  [repo branch coordinate]
  (reduce (fn [pins f]
            (into pins
                  (some-> (gh-out "api" (str "repos/" repo "/contents/" f "?ref=" branch)
                                  "-H" "Accept: application/vnd.github.raw")
                          (->> (edn/read-string {:default (fn [_ v] v)}))
                          (pinned-shas coordinate))))
          #{}
          (deps-files repo branch)))

(defn declaration-gaps
  "What is wrong in the declaration of the internal consumers of a library (socle:REQ-BIB-016): `consumers`, those a
  final version waits for, `owner/name` integrated on main or `owner/name@branch`, and `not-awaited`, the others, each
  with the reason why. `default-branches` gives the integration branch of each repository that can be read, `using` the
  repositories pinning the library."
  [{:keys [consumers not-awaited]} default-branches using]
  (let [declared (concat consumers (keys not-awaited))
        names (map (comp first consumer-branch) declared)]
    (concat (for [c declared
                  :when (not (re-matches #"[\w.-]+/[\w.-]+(@[\w./-]+)?" (str c)))]
              (str c " is not written owner/name nor owner/name@branch"))
            (for [[c reason] not-awaited
                  :when (str/blank? reason)]
              (str c " is not waited for, without a reason"))
            (for [[repo n] (frequencies names) :when (< 1 n)] (str repo " is declared twice"))
            (for [c consumers
                  :when (not (contains? default-branches (first (consumer-branch c))))]
              (str c " can't be read: a final version would wait for it forever"))
            (for [c declared
                  :let [[repo branch] (consumer-branch c)
                        default-branch (get default-branches repo)]
                  :when (and default-branch (not= default-branch branch))]
              (str c " is integrated on " default-branch ": declare " repo "@" default-branch))
            (for [repo (sort (remove (set names) using))]
              (str repo " pins it without being declared")))))

(defn read-declaration-gaps
  "The [[declaration-gaps]] of the `release` of the library `app-dir`, read on GitHub: every repository of its owner is a
  possible consumer."
  [app-dir
   {:keys [coordinate]
    :as release}]
  (when coordinate
    (let [self (or (not-empty (System/getenv "GITHUB_REPOSITORY"))
                   (first (repo-state/out-lines app-dir
                                                "gh"
                                                "repo" "view"
                                                "--json" "nameWithOwner"
                                                "-q" ".nameWithOwner")))
          owner (some-> self
                        (str/split #"/")
                        first)
          branches (when owner (repositories owner))]
      (if (empty? branches)
        ["the repositories that may use it can't be read on GitHub"]
        (declaration-gaps release
                          branches
                          (->> (dissoc branches self)
                               (pmap (fn [[repo branch]]
                                       (when (seq (repo-pins repo branch (symbol coordinate)))
                                         repo)))
                               (remove nil?)
                               doall))))))

(defn consumer-state
  "The state of the integration branch of the internal `consumer` (`consumer-branch`): the shas its `bb.edn` and
  `deps.edn` files pin for `coordinate`, and the status of the validation of its last commit."
  [consumer coordinate]
  (let [[repo branch] (consumer-branch consumer)
        head (gh-out "api" (str "repos/" repo "/commits/" branch) "-q" ".sha")]
    {:repo repo
     :branch branch
     :pins (repo-pins repo branch coordinate)
     :validation (if head
                   (:status (last-run-status
                             (first (str/split-lines
                                     (or (apply gh-out "-R" repo (rest (gh-run-list-cmd head)))
                                         "")))))
                   :no-run)}))

(defn consumer-refusals
  "Why the commit `sha` can't become a final version, given the `states` of the internal consumers: each must pin it
  on its integration branch, validated (socle:REQ-BIB-009)."
  [states sha]
  (for [{:keys [repo branch pins validation]} states
        :let [branch (or branch "main")
              why (cond
                    (not (contains? pins sha)) (str "does not pin it on its " branch)
                    (not= :success validation) (str "has not validated its " branch))]
        :when why]
    (str repo " " why)))

(defn version-refusals
  "Why `tag` can't be published on the commit `sha`, whose tags are `tags-at-head`: out of the chain, a candidate that
  something blocks in the repository (`repo-findings`, a function, called for a candidate only), a final version not issued
  from a candidate, whose internal consumers are not well declared (`declaration`, a function, called for a final version
  only), or that they have not proven (`consumer-states`, likewise) (socle:REQ-CHD-001, socle:REQ-BIB-008,
  socle:REQ-BIB-009, socle:REQ-BIB-016, socle:REQ-CHD-015)."
  [tag
   sha
   tags-at-head
   ci?
   {:keys [repo-findings consumer-states declaration]
    :or {declaration (constantly nil)}}]
  (concat
   (when-not ci? ["a version is published by the chain only: run the Release workflow"])
   (if (candidate? tag)
     (for [[kind detail] (repo-findings)] (str "blocked in the repository, " kind ": " detail))
     (if (candidate-of tag tags-at-head)
       (concat (map #(str "consumers, " %) (declaration)) (consumer-refusals (consumer-states) sha))
       [(str "the commit is not the one of a published candidate "
             tag
             "-rc.<n>: publish a candidate first")]))))

;; ********************************************************************************
;; *** Task code
;; ********************************************************************************

(defn- deploy*
  [{:keys [uri-str normalln]
    :as printers}
   target-branch-name
   app-dir]
  (-> {:status :success}
      (analyze-res printers
                   app-dir
                   verbose
                   ["git" "branch" "--show-current"]
                   "Get current branch" "Couldn't check that branch is main"
                   :git-branch (fn [{:keys [out-stream]}]
                                 (let [branch-name (first out-stream)]
                                   {:branch-name branch-name
                                    :status (if (= target-branch-name branch-name)
                                              :success
                                              (do (normalln "Expect branch" (uri-str
                                                                             target-branch-name)
                                                            "found" (uri-str branch-name))
                                                  :wrong-branch))})))
      (analyze-if-success printers
                          app-dir
                          verbose
                          ["git" "status" "-s"]
                          "Is git status clean?" "Status should be clean"
                          :git-status (fn [{:keys [status out-stream]}]
                                        {:status (if (and (= status :success)
                                                          (->> out-stream
                                                               first
                                                               seq))
                                                   :dirty-state
                                                   :success)}))
      (analyze-if-success
       printers
       app-dir
       verbose
       ["git" "status"]
       "Is branch pushed?"
       (str "Branch " (uri-str target-branch-name) " seems to be async with remote branch")
       :git-status (fn [{:keys [status out-stream]}]
                     {:status (if (and (= status :success)
                                       (->> out-stream
                                            (filter
                                             #(str/includes? % "Your branch is up to date with"))
                                            first
                                            empty?))
                                :not-pushed
                                :success)}))
      (analyze-if-success printers
                          app-dir
                          verbose
                          (gh-run-list-cmd (head-commit app-dir))
                          "Last validation of the commit on github runners"
                          (str "The commit to tag on "
                               (uri-str target-branch-name)
                               " is not validated on github runners.")
                          :gh-run-list (fn [{:keys [out-stream]}]
                                         (last-run-status (first out-stream))))
      (analyze-if-success
       printers
       app-dir
       verbose
       ["git" "tag" "-a" tag "-m" (build-cmd/quote-arg message)]
       (str "Create tag " (uri-str tag) " locally")
       (str
        "Version "
        (uri-str tag)
        " exists already: a published version never changes, publish the fix under a new number")
       :create-tag
       nil)
      (execute-if-success
       printers
       app-dir
       verbose
       ["git" "push" "origin" (str "refs/tags/" tag)]
       (str "Push tag " (uri-str tag))
       (str "Fail to push tag " (uri-str tag) " - a version published already never changes")
       :tag-push)))

(defn deploy
  "Task tagging a version: on `target-branch-name`, clean, pushed and validated by the last run of
  `commit_validation.yml`, creates the annotated tag given with `--tag` and `--message`, then pushes it. A published
  version never changes: an existing tag fails the task. Run by the chain only; a version candidate
  (`<version>-rc.<n>`) once nothing blocks it in the repository on GitHub
  (`auto-build.tasks.repo-state/candidate-findings`), its branches being the target one and the `kept` ones (gh-pages by default); a final version on the commit of one of its candidates, once each internal consumer of
  `consumers` (`owner/name`, or `owner/name@branch`) pins it, under `coordinate`, on its validated integration branch, all being declared, those not waited for in
  `not-awaited` with the reason why (`declaration-gaps`).
  Returns an exit code."
  ([printers app-dir target-branch-name current-task]
   (deploy printers app-dir target-branch-name current-task {}))
  ([{:keys [errorln title uri-str]
     :as printers}
    app-dir
    target-branch-name
    current-task
    {:keys [consumers coordinate kept]
     :or {kept ["gh-pages"]}
     :as release}]
   (if-let [exit-code (build-cli-opts/enter cli-opts current-task)]
     exit-code
     (let [title-msg (str "Deploy version " (uri-str tag))]
       (title title-msg)
       (if (every? some? [tag message])
         (let [sha (head-commit app-dir)
               tags-at-head (some-> (p/shell {:dir (str app-dir)
                                              :out :string
                                              :continue true}
                                             "git tag --points-at HEAD")
                                    :out
                                    str/split-lines)
               refusals (version-refusals
                         tag
                         sha
                         tags-at-head
                         (in-ci?)
                         {:repo-findings #(repo-state/candidate-findings
                                           (repo-state/remote-facts app-dir target-branch-name)
                                           (cons target-branch-name kept))
                          :declaration #(read-declaration-gaps app-dir release)
                          :consumer-states
                          #(map (fn [repo] (consumer-state repo (symbol coordinate))) consumers)})]
           (if (seq refusals)
             (do (doseq [r refusals] (errorln "Not published:" r)) build-exit-codes/general-errors)
             (-> (deploy* printers target-branch-name app-dir)
                 (build-cmd/status-to-exit-code printers title-msg))))
         (do (when-not tag (errorln "Tag is mandatory"))
             (when-not message (errorln "Message is mandatory"))
             (build-cli-opts/print-help-message cli-opts current-task)
             build-exit-codes/misuse))))))
