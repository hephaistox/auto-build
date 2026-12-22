(ns auto-build.tasks.tidy
  "Tells whether a work is over in the repository (socle:REQ-DPT-005): nothing uncommitted, untracked, stashed or
  unpushed, no branch but those of the project, neither local nor on `origin`, no open issue nor pull request, and
  the last run of each workflow on the integration branch succeeded. Read with git and the GitHub CLI.

  A release refused only because internal consumers do not pin the commit yet is told apart: the project itself is
  clean, its consumers are to update."
  (:require
   [auto-build.os.exit-codes :as build-exit-codes]
   [auto-build.tasks.deploy  :as build-deploy]
   [babashka.process         :as p]
   [cheshire.core            :as json]
   [clojure.string           :as str]))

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

(defn- green?
  [{:strs [status conclusion]}]
  (and (= "completed" status) (contains? ok-conclusions conclusion)))

(def release-workflow "The workflow publishing a version, by its name." "Release")

(defn refused-for-consumers?
  "Does `log`, the one of the failed steps of a release, tell it was refused only because of internal consumers
  (`auto-build.tasks.deploy/candidate-refusals`)?"
  [log]
  (let [refusals (map second (re-seq #"Not published: (.*)" (str log)))]
    (and (some? (seq refusals))
         (every? #(re-find #"^\S+ (does not pin it on its|has not validated its) " %) refusals))))

(defn findings
  "What is left in progress, as `[kind detail]` pairs, given the `facts` of the repository: `:status` (lines of
  `git status --porcelain`), `:stashes`, `:unpushed` (commits), `:local-branches`, `:remote-branches`, `:issues` and
  `:prs` (`{\"number\" \"title\"}`), `:runs` of the integration branch. The branches of the project are `kept`."
  [{:keys [status stashes unpushed local-branches remote-branches issues prs runs]} kept]
  (let [kept (set kept)]
    (concat (for [l status]
              [(if (str/starts-with? l "??") "untracked file" "uncommitted change")
               (str/trim (subs l 2))])
            (for [s stashes] ["stash" s])
            (for [c unpushed] ["unpushed commit" c])
            (for [b local-branches :when (not (kept b))] ["local branch" b])
            (for [b remote-branches :when (not (kept b))] ["remote branch" b])
            (for [{:strs [number title]} issues] ["open issue" (str "#" number " " title)])
            (for [{:strs [number title]} prs] ["open pull request" (str "#" number " " title)])
            (for [[wf
                   {:strs [status conclusion]
                    :as run}]
                  (last-runs runs)
                  :when (not (green? run))]
              ["workflow not green" (str wf " " (if (= "completed" status) conclusion status))]))))

(defn- out-lines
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

(defn facts
  "The facts of the repository `app-dir` that `findings` reads, its runs taken on `integration`. Fetches `origin`
  first, so the commits not pushed are known."
  [app-dir integration]
  (out-lines app-dir "git" "fetch" "-q" "--prune" "origin")
  {:status (out-lines app-dir "git" "status" "--porcelain")
   :stashes (out-lines app-dir "git" "stash" "list")
   :unpushed (out-lines app-dir "git" "log" "--branches" "--not" "--remotes" "--oneline")
   :local-branches (out-lines app-dir "git" "for-each-ref" "--format=%(refname:short)" "refs/heads")
   :remote-branches (map #(str/replace % #"^.*\trefs/heads/" "")
                         (out-lines app-dir "git" "ls-remote" "--heads" "origin"))
   :issues (gh-json app-dir "issue" "list" "--state" "open" "--json" "number,title")
   :prs (gh-json app-dir "pr" "list" "--state" "open" "--json" "number,title")
   :runs (gh-json app-dir
                  "run" "list"
                  "--branch" integration
                  "--limit" "100"
                  "--json" "databaseId,workflowName,status,conclusion,createdAt")})

(defn- consumers-pending
  "When the last release among `runs` was refused only because of the internal `consumers`, what they still miss to
  prove the last commit of `integration`: `{:sha :refusals}`, no refusal when a release can be run again. `nil` when
  the release is green, or failed for another reason."
  [app-dir integration runs {:keys [consumers coordinate]}]
  (let [{:strs [databaseId status]
         :as run}
        (get (last-runs runs) release-workflow)]
    (when (and (seq consumers)
               (= "completed" status)
               (not (green? run))
               (refused-for-consumers?
                (str/join "\n"
                          (out-lines app-dir "gh" "run" "view" (str databaseId) "--log-failed"))))
      (when-let [sha (first (out-lines app-dir "git" "rev-parse" (str "origin/" integration)))]
        {:sha sha
         :refusals (build-deploy/candidate-refusals
                    (mapv #(build-deploy/consumer-state % (symbol coordinate)) consumers)
                    sha)}))))

(defn report
  "The lines to print, as `[level text detail]` with `level` `:ok` or `:error`, given the `found` findings of the
  project and the `pending` consumers (`consumers-pending`): the state of the project first, then the one of its
  consumers."
  [found
   {:keys [sha refusals]
    :as pending}]
  (let [commit (some-> sha
                       (subs 0 7))]
    (concat
     (if (empty? found)
       [[:ok
         "Project ok: nothing left in progress, committed, pushed, merged, no open question, the chain green"
         (when pending "but its last release")]]
       (for [[kind detail] found] [:error (str kind ":") detail]))
     (cond
       (nil? pending) nil
       (seq refusals)
       (cons [:error "Consumers not up to date:" (str "the release waits for them to pin " commit)]
             (for [r refusals] [:error "  -" r]))
       :else [[:error
               "Release to run again:"
               (str "refused when consumers were not up to date, they now all pin " commit)]]))))

(defn tidy
  "Checks the repository `app-dir` is clean: its integration branch is `integration`, its branches are `integration`
  and `kept` ones. With the internal `:consumers` and the `:coordinate` of the project, those of
  `auto-build.tasks.deploy/deploy`, a release waiting for its consumers is told apart from what is left in the
  project; the work is not over yet, so it fails too. Returns an exit code."
  ([printers app-dir integration kept] (tidy printers app-dir integration kept {}))
  ([{:keys [title normalln errorln]} app-dir integration kept release]
   (title "Repository clean, the work over")
   (let [{:keys [runs]
          :as fs}
         (facts app-dir integration)
         pending (consumers-pending app-dir integration runs release)
         found (findings (cond-> fs
                           pending (update :runs
                                           (partial remove
                                                    #(= release-workflow (get % "workflowName")))))
                         (cons integration kept))]
     (doseq [[level text detail] (report found pending)]
       (apply (if (= :ok level) normalln errorln) (remove nil? [text detail])))
     (if (or (seq found) pending) build-exit-codes/general-errors build-exit-codes/ok))))
