(ns auto-build.tasks.repo-state
  "The state of a repository, read with git and the GitHub CLI: what is left in progress locally, on `origin` and on
  GitHub. Read by `auto-build.tasks.tidy`, for a work to be over, and by `auto-build.tasks.deploy`, for a version
  to be published."
  (:require
   [auto-build.os.git :as git]
   [babashka.fs       :as fs]
   [babashka.process  :as p]
   [cheshire.core     :as json]
   [clojure.string    :as str])
  (:import (java.time Duration Instant)))

(def ok-conclusions
  "A run that ended so is not a failure: a job left out by its condition is skipped."
  #{"success" "skipped" "neutral"})

(defn last-runs
  "The last run of each workflow among `runs` (`gh run list --json workflowName,status,conclusion,createdAt`), by name."
  [runs]
  (->> runs
       (group-by #(get % "workflowName"))
       (map (fn [[wf rs]] [wf (last (sort-by #(get % "createdAt") rs))]))
       (into (sorted-map))))

(defn green?
  "Did the last run of a workflow, completed, end without failure?"
  [{:strs [status conclusion]}]
  (and (= "completed" status) (contains? ok-conclusions conclusion)))

(def release-workflow "The workflow publishing a version, by its name." "Release")

(def vulnerabilities-workflow
  "The workflow looking for published vulnerabilities, by its name. One published just before a version is as one
  published just after: the commit is in use already, and the daily check tells it."
  "Vulnerabilities")

(def chain-branches
  "The branches of `origin` a workflow writes, no work in progress: the published documentation, and the measures of
  the audit of a site."
  #{"gh-pages" "measures"})

(def blocking-label
  "The label of an issue or a pull request that keeps a version from being published."
  "bloquant")

(def waiting-label
  "The label of an issue waiting for someone or something out of the project: it does not keep a work from being over."
  "en attente")

(defn- labelled?
  "Does the issue or the pull request, as `gh` gives it with `--json labels`, have the `label`?"
  [label {:strs [labels]}]
  (boolean (some #(= label (get % "name")) labels)))

(defn blocking?
  "Does the issue or the pull request, as `gh` gives it with `--json labels`, have the `blocking-label`?"
  [issue]
  (labelled? blocking-label issue))

(defn waiting?
  "Does the issue have the `waiting-label`, and not the `blocking-label`, which prevails?"
  [issue]
  (and (labelled? waiting-label issue) (not (blocking? issue))))

(defn waiting-issues
  "The issues of `facts` waiting, each told by one line with the day of its last activity, the oldest first."
  [{:keys [issues]}]
  (for [{:strs [number title updatedAt]} (sort-by #(get % "updatedAt") (filter waiting? issues))]
    (str "#"
         number
         " "
         title
         (when updatedAt (str ", last activity on " (first (str/split updatedAt #"T")))))))

(defn findings
  "What is left in progress, as `[kind detail]` pairs, given the `facts` of the repository: `:status` (lines of
  `git status --porcelain`), `:stashes`, `:unpushed` (commits), `:local-branches`, `:remote-branches`, `:issues`, those
  waiting left out (`waiting?`), and `:prs` (`{\"number\" \"title\"}`), `:runs` of the integration branch. The branches of the project are `kept`,
  and on `origin` those of `chain-branches`."
  [{:keys [status stashes unpushed local-branches remote-branches issues prs runs]} kept]
  (let [kept (set kept)]
    (concat
     (for [l status]
       [(if (str/starts-with? l "??") "untracked file" "uncommitted change") (str/trim (subs l 2))])
     (for [s stashes] ["stash" s])
     (for [c unpushed] ["unpushed commit" c])
     (for [b local-branches :when (not (kept b))] ["local branch" b])
     (for [b remote-branches :when (not (or (kept b) (chain-branches b)))] ["remote branch" b])
     (for [{:strs [number title]} (remove waiting? issues)]
       ["open issue" (str "#" number " " title)])
     (for [{:strs [number title]} prs] ["open pull request" (str "#" number " " title)])
     (for [[wf
            {:strs [status conclusion]
             :as run}]
           (last-runs runs)
           :when (not (green? run))]
       ["workflow not green" (str wf " " (if (= "completed" status) conclusion status))]))))

(defn out-lines
  "The non blank lines printed by `cmd` run in `app-dir`, `nil` when it fails."
  [app-dir & cmd]
  (let [{:keys [exit out]} (apply p/shell
                                  {:dir (str app-dir)
                                   :out :string
                                   :err :string
                                   :continue true}
                                  cmd)]
    (when (zero? exit) (remove str/blank? (str/split-lines out)))))

(defn- gh-json
  [app-dir & cmd]
  (some-> (apply out-lines app-dir "gh" cmd)
          seq
          str/join
          json/parse-string))

(defn- integration-runs
  "The runs on the branch `integration`, and those of its last commit on any branch: validated on a branch, it reaches
  `integration` unchanged and is not validated again there."
  [app-dir integration]
  (let [runs (fn [& selection]
               (apply gh-json
                      app-dir
                      "run"
                      "list" "--limit"
                      "100" "--json"
                      "databaseId,workflowName,status,conclusion,createdAt,updatedAt,headBranch"
                      selection))
        head (some-> (git/out-lines app-dir "ls-remote" "origin" (str "refs/heads/" integration))
                     first
                     (str/split #"\t")
                     first)
        on-branch (runs "--branch" integration)]
    (when on-branch (distinct (concat on-branch (when head (runs "--commit" head)))))))

(defn remote-facts
  "The facts of the repository `app-dir` read on `origin` and GitHub, its runs taken on `integration`. A fact that
  can't be read is `nil`, not empty."
  [app-dir integration]
  {:remote-branches (some->> (git/out-lines app-dir "ls-remote" "--heads" "origin")
                             (map #(str/replace % #"^.*\trefs/heads/" "")))
   :issues (gh-json app-dir
                    "issue" "list"
                    "--state" "open"
                    "--limit" "1000"
                    "--json" "number,title,labels,updatedAt")
   :labels (gh-json app-dir "label" "list" "--limit" "1000" "--json" "name")
   :prs
   (gh-json app-dir "pr" "list" "--state" "open" "--limit" "1000" "--json" "number,title,labels")
   :runs (integration-runs app-dir integration)})

(defn facts
  "The facts of the repository `app-dir` that `findings` reads, its runs taken on `integration`. Fetches `origin`
  first, so the commits not pushed are known."
  [app-dir integration]
  (git/out-lines app-dir "fetch" "-q" "--prune" "origin")
  (merge {:status (git/out-lines app-dir "status" "--porcelain")
          :stashes (git/out-lines app-dir "stash" "list")
          :unpushed (git/out-lines app-dir "log" "--branches" "--not" "--remotes" "--oneline")
          :local-branches
          (git/out-lines app-dir "for-each-ref" "--format=%(refname:short)" "refs/heads")}
         (remote-facts app-dir integration)))

(defn without-release
  "The `facts` without the runs of the workflow publishing a version."
  [facts]
  (update facts :runs (partial remove #(= release-workflow (get % "workflowName")))))

(defn version-findings
  "What keeps the repository of `remote-facts` from giving a version, as `findings` tells it, the runs
  publishing a version and those looking for vulnerabilities left out, and only the issues and the pull requests with the
  `blocking-label` told: a version is a precise commit, a work in progress changes nothing in it, see [[version-notices]].
  The label missing from the repository is told: nothing could keep a version back. A fact that can't be read is told too:
  it is not known to be clean."
  [{:keys [labels]
    :as remote-facts}]
  (concat
   (for [[k label]
         [[:issues "issues"] [:labels "labels"] [:prs "pull requests"] [:runs "workflow runs"]]
         :when (nil? (get remote-facts k))]
     ["not readable on GitHub" label])
   (when (and labels (not-any? #(= blocking-label (get % "name")) labels))
     [["missing label" blocking-label]])
   (findings (-> remote-facts
                 without-release
                 (update :runs
                         (partial remove #(= vulnerabilities-workflow (get % "workflowName"))))
                 (dissoc :remote-branches)
                 (update :issues (partial filter blocking?))
                 (update :prs (partial filter blocking?)))
             [])))

(defn version-notices
  "The work in progress in the repository of `remote-facts`, told without keeping a version back, as `[kind detail]` pairs:
  the remote branches but the `kept` ones, the one integrated on included, and the open pull requests without the
  `blocking-label`. The branches that can't be read are told so."
  [{:keys [remote-branches prs]} kept]
  (concat (if (nil? remote-branches)
            [["not readable on GitHub" "branches"]]
            (for [b (remove (set kept) remote-branches)] ["remote branch" b]))
          (findings {:prs (remove blocking? prs)} kept)))

(defn followers
  "The workflows that GitHub starts once another one is over, `workflow_run`, read in the `texts` of their files:
  `{name #{the names of those they follow}}`."
  [texts]
  (let [plain #(str/replace (str/trim %) #"^['\"]|['\"]$" "")]
    (into {}
          (for
            [text texts
             :let
             [name (second (re-find #"(?m)^name:[ \t]*(.+)$" text))
              ;; on one line, `[A, B]`, or one by line, `- A`
              [_ inline by-line]
              (re-find
               #"(?m)^\s+workflow_run:\s*\n\s+workflows:[ \t]*(?:\[([^\]]*)\]|((?:\s*\n\s+- .+)+))"
               text)
              followed (cond
                         inline (str/split inline #",")
                         by-line (map second (re-seq #"(?m)^\s+- (.+)$" by-line)))]
             :when (and name (seq followed))]
            [(plain name) (into #{} (map plain) followed)]))))

(defn read-followers
  "The [[followers]] of the workflows of `app-dir`."
  [app-dir]
  (followers (map (comp slurp str) (fs/glob app-dir ".github/workflows/*.{yml,yaml}"))))

(def start-delay
  "How long GitHub is given to start a workflow following another one: past it, it is not to come."
  (Duration/ofMinutes 2))

(defn to-start
  "The workflows of `followers` about to start on `integration` at `now`, an instant: one they follow has just ended there
  among the `runs`, and they did not start since. Nothing runs then, though all is not over."
  [followers runs integration now]
  (let [instant #(some-> %
                         Instant/parse)
        runs (filter #(= integration (get % "headBranch")) runs)
        last-of (last-runs runs)]
    (for [[follower followed] (sort-by key followers)
          :let [ended (->> (vals (select-keys last-of followed))
                           (filter #(= "completed" (get % "status")))
                           (keep #(instant (get % "updatedAt")))
                           sort
                           last)
                started (instant (get-in last-of [follower "createdAt"]))]
          :when (and ended
                     (or (nil? started) (.isBefore ^Instant started ended))
                     (.isBefore ^Instant now (.plus ^Instant ended ^Duration start-delay)))]
      follower)))

(defn version-progress
  "What a version of the repository of `remote-facts` waits for, `:running`, the names of the workflows not over or about
  to start, and what refuses it, `:refused`, the other [[version-findings]]. A workflow that failed refuses it at once."
  [{:keys [runs]
    :as remote-facts}
   followers
   integration
   now]
  (let [pending? #(not= "completed" (get % "status"))
        counted #(contains? #{release-workflow vulnerabilities-workflow} %)
        running (for [[wf run] (last-runs runs) :when (and (pending? run) (not (counted wf)))] wf)]
    {:running (distinct (concat running (remove counted (to-start followers runs integration now))))
     :refused (version-findings
               (update remote-facts
                       :runs
                       #(when %
                          (remove (comp (set running) (fn [r] (get r "workflowName"))) %))))}))
