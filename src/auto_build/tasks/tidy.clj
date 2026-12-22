(ns auto-build.tasks.tidy
  "Tells whether a work is over in the repository (socle:REQ-DPT-005): nothing uncommitted, untracked, stashed or
  unpushed, no branch but those of the project, neither local nor on `origin`, no open issue nor pull request, and
  the last run of each workflow on the integration branch succeeded. Read with git and the GitHub CLI."
  (:require
   [auto-build.os.exit-codes :as build-exit-codes]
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
            (for [[wf {:strs [status conclusion]}] (last-runs runs)
                  :when (not (and (= "completed" status) (ok-conclusions conclusion)))]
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
                  "--json" "workflowName,status,conclusion,createdAt")})

(defn tidy
  "Checks the repository `app-dir` is clean: its integration branch is `integration`, its branches are `integration`
  and `kept` ones. Returns an exit code."
  [{:keys [title normalln errorln]} app-dir integration kept]
  (title "Repository clean, the work over")
  (let [found (findings (facts app-dir integration) (cons integration kept))]
    (if (empty? found)
      (do (normalln
           "Nothing left in progress: committed, pushed, merged, no open question, the chain green")
          build-exit-codes/ok)
      (do (doseq [[kind detail] found] (errorln (str kind ":") detail))
          build-exit-codes/general-errors))))
