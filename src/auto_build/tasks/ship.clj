(ns auto-build.tasks.ship
  "The path of a commit, from the developer's computer to `main` and beyond, the same commands in every project:

  - `claude-ship`: runs the fast tests, gathers the work commits in one, pushes it, waits for the checks of GitHub,
    then moves the integration branch to that very commit; for a static site, it stops before and starts it on the computer;
  - `claude-release`: publishes a version by the workflow « Release »;
  - `claude-promote`: moves an application or a static site to production.

  `claude-propagate`, which pins a library in its consumers, is in the monorepo, the only one knowing them all.

  A project gives its `path`, in its `bb.edn`:

  - `:kind`: `:tool` (reaching main is delivering), `:library` (the same, then a version if asked), `:site` (tried on the
    computer, then main, which puts online), `:application` (a pull request, then la, then main);
  - `:checks`: the workflows a commit must pass, by their name, « Commit validation » by default;
  - `:deploy`: the workflow putting online, by its name, for a site or an application.

  Every commit passes every check, whatever the files it changes."
  (:require
   [auto-build.os.cli-opts       :as build-cli-opts]
   [auto-build.os.exit-codes     :as build-exit-codes]
   [auto-build.tasks.deploy      :as build-deploy]
   [auto-build.tasks.maintenance :as maintenance]
   [auto-build.tasks.secrets     :as secrets]
   [babashka.fs                  :as fs]
   [babashka.process             :as p]
   [cheshire.core                :as json]
   [clojure.string               :as str]))

(def validation "The workflow validating a commit, by its name." "Commit validation")

(def ok-conclusions
  "How a check that does not hold a commit back ends."
  #{"success" "skipped" "neutral"})

(defn integration
  "The branch the work of a project of this `kind` goes to."
  [kind]
  (if (= :application kind) "la" "main"))

;; ********************************************************************************
;; *** Shell
;; ********************************************************************************

(defn sh
  "Runs `args` in `dir`, returns `{:ok? :out :err}`; a first map among `args` gives options of the process."
  [dir & args]
  (let [[opts args] (if (map? (first args)) [(first args) (rest args)] [nil args])
        {:keys [exit out err]} (apply p/shell
                                      (merge opts
                                             {:dir (str dir)
                                              :out :string
                                              :err :string
                                              :continue true})
                                      args)]
    {:ok? (zero? exit)
     :out (str/trim out)
     :err (str/trim err)}))

(defn- stop!
  "Ends the command, telling `texts`."
  [& texts]
  (throw (ex-info (str/join " " texts) {::stop true})))

(defn- git [dir & args] (apply sh dir "git" args))

(defn- git!
  [dir & args]
  (let [{:keys [ok? out err]} (apply git dir args)]
    (when-not ok? (stop! "git" (str/join " " args) "failed:" err))
    out))

(defn- gh!
  [dir & args]
  (let [{:keys [ok? out err]} (apply sh dir "gh" args)]
    (when-not ok? (stop! "gh" (str/join " " args) "failed:" err))
    out))

(defn- lines [s] (remove str/blank? (str/split-lines (str s))))

(defn- ancestor? [dir a b] (:ok? (git dir "merge-base" "--is-ancestor" a b)))

(def pause-ms "How long to wait between two readings of GitHub." 15000)

;; ********************************************************************************
;; *** The commit
;; ********************************************************************************

(defn message-with-authors
  "`message`, with the co-authors of the gathered commits, whose messages are `former`."
  [message former]
  (let [authors (->> former
                     (mapcat #(re-seq #"(?im)^co-authored-by: .*$" %))
                     (map str/trim)
                     distinct
                     (remove #(str/includes? message %)))]
    (cond-> message
      (seq authors) (str "\n\n" (str/join "\n" authors)))))

(defn branch-name
  "The name of the branch proposing the commit of this `message`, for a work done on the integration branch itself."
  [message]
  (let [ascii (-> (first (str/split-lines message))
                  (java.text.Normalizer/normalize java.text.Normalizer$Form/NFD)
                  (str/replace #"\p{M}" "")
                  str/lower-case
                  (str/replace #"[^a-z0-9]+" "-"))]
    (str "ship/"
         (-> (subs ascii 0 (min 50 (count ascii)))
             (str/replace #"^-|-$" "")))))

(defn rebase!
  "Puts the work of `dir` on top of `base`, when it moved."
  [dir base]
  (when-not (ancestor? dir base "HEAD")
    (when-not (:ok? (git dir "rebase" "-q" base))
      (git dir "rebase" "--abort")
      (stop! "The work does not rebase on" base "without conflict: rebase it, then run it again"))))

(defn gather!
  "Gathers the commits of `dir` since `base`, and what the formatting changed, in one commit of this `message`; with
  `keep?`, the commits stay as they are, the formatting being added to the last one."
  [dir base message keep?]
  (let [dirty? (seq (lines (git! dir "status" "--porcelain")))
        shas (lines (git! dir "rev-list" (str base "..HEAD")))]
    (when dirty? (git! dir "add" "-A"))
    (cond
      (empty? shas) nil
      keep? (when dirty? (git! dir "commit" "-q" "--amend" "--no-edit"))
      :else (let [former (map #(git! dir "log" "-1" "--format=%B" %) shas)]
              (git! dir "reset" "-q" "--soft" base)
              (git! dir "commit" "-q" "-m" (message-with-authors message former))))
    (git! dir "rev-parse" "HEAD")))

;; ********************************************************************************
;; *** The checks of GitHub
;; ********************************************************************************

(defn checks-state
  "What the `runs` of a commit (`gh run list --json workflowName,status,conclusion,url,createdAt`) say of the workflows
  `checks`, the last run of each: `{:failed :pending :missing}`, the first a list of runs, the others of names. A run
  for a pull request knows where the commit goes: those the push of its branch started do not count beside it."
  [checks runs]
  (let [for-pr (set (keep #(when (= "pull_request" (:event %)) (:workflowName %)) runs))
        last-runs (->> runs
                       (remove #(and (= "push" (:event %)) (for-pr (:workflowName %))))
                       (sort-by :createdAt)
                       (map (juxt :workflowName identity))
                       (into {}))]
    (reduce (fn [acc check]
              (let [{:keys [status conclusion]
                     :as run}
                    (get last-runs check)]
                (cond
                  (nil? run) (update acc :missing conj check)
                  (not= "completed" status) (update acc :pending conj check)
                  (not (ok-conclusions conclusion)) (update acc :failed conj run)
                  :else acc)))
            {:failed []
             :pending []
             :missing []}
            checks)))

(defn runs-of
  "The runs of the commit `sha` on GitHub; those of `branch` only, when it is given: the same commit pushed on a work
  branch was not checked as going to the integration one."
  [dir sha branch]
  (cond->> (json/parse-string
            (gh! dir
                 "run" "list"
                 "--commit" sha
                 "--limit" "100"
                 "--json"
                 "databaseId,workflowName,status,conclusion,url,createdAt,event,headBranch")
            true)
    branch (filter #(= branch (:headBranch %)))))

(defn wait-checks!
  "Waits until the workflows `checks` succeeded on `sha`, at most an hour. One that fails ends the command at once.
  One not started after a minute is told to `on-missing`, which starts it or gives it up, returning the checks still
  to wait for. With a `branch`, only its runs count."
  [{:keys [normalln]} dir {:keys [sha branch]} checks on-missing]
  (normalln "Waiting for GitHub on" (subs sha 0 7) (str "- " (str/join ", " checks)))
  (loop [n 0
         checks checks]
    (let [{:keys [failed pending missing]} (checks-state checks (runs-of dir sha branch))]
      (cond
        (seq failed) (stop! "GitHub refuses" (subs sha 0 7)
                            "-" (str/join ", " (map #(str (:workflowName %) " " (:url %)) failed)))
        (and (empty? pending) (empty? missing)) (normalln "Every check succeeded")
        (< 240 n) (stop! "Not over after an hour:" (str/join ", " (concat pending missing)))
        :else (let [checks (if (and (= 4 n) (seq missing)) (on-missing checks missing) checks)]
                (Thread/sleep pause-ms)
                (recur (inc n) checks))))))

(defn dispatch!
  "Starts the `workflow`, a file, on `ref` with the `inputs`, and follows its run until its end."
  [{:keys [normalln]} dir workflow ref inputs]
  (let [ids #(set (map :databaseId
                       (json/parse-string (gh! dir
                                               "run" "list"
                                               "--workflow" workflow
                                               "--event" "workflow_dispatch"
                                               "--limit" "20"
                                               "--json" "databaseId")
                                          true)))
        before (ids)]
    (apply gh!
           dir
           "workflow"
           "run"
           workflow
           "--ref"
           ref
           (mapcat (fn [[k v]] ["-f" (str (name k) "=" v)]) inputs))
    (let [id (loop [n 0]
               (or (first (remove before (ids)))
                   (if (< 20 n)
                     (stop! workflow "did not start")
                     (do (Thread/sleep (quot pause-ms 3)) (recur (inc n))))))
          url (gh! dir "run" "view" (str id) "--json" "url" "-q" ".url")]
      (normalln "Following" url)
      (when-not (:ok? (sh dir "gh" "run" "watch" (str id) "--exit-status" "--interval" "15"))
        (stop! workflow "failed:" url))
      (normalln workflow "succeeded"))))

(defn- workflow-file
  "The file of the workflow named `workflow-name` in `dir`."
  [dir workflow-name]
  (some #(when (re-find (re-pattern (str "(?m)^name: ['\"]?"
                                         (java.util.regex.Pattern/quote workflow-name)
                                         "['\"]?\\s*$"))
                        (slurp (str %)))
           (str (fs/file-name %)))
        (fs/glob dir ".github/workflows/*.yml")))

(defn- on-missing
  "What to do of the checks not started on the `branch` of `dir`, by a push of a workflow for instance: they are
  started by hand."
  [{:keys [normalln]} dir branch]
  (fn [checks missing]
    (doseq [m missing]
      (let [file (or (workflow-file dir m) (stop! "No workflow named" m))]
        (normalln "Not started by the push, started by hand:" m)
        (gh! dir "workflow" "run" file "--ref" branch)))
    checks))

;; ********************************************************************************
;; *** The path
;; ********************************************************************************

(defn refuse-secrets!
  "Ends the command, nothing pushed, when a commit of `dir` from `base`, already on GitHub, to `sha` holds a secret. The
  file is told, never the secret."
  [dir base sha]
  (when-let [found (seq (secrets/in-diff (git! dir
                                               "log"
                                               "-p" "--no-color"
                                               "--no-ext-diff" "--unified=0"
                                               "--format=" (str base ".." sha))))]
    (stop! "A secret would be pushed, nothing is:"
           (str/join ", " (map #(str (:kind %) " in " (:file %)) found))
           (str "- take it out of the commits; on a line that only looks like one, write "
                secrets/not-a-secret))))

(defn- open-pr?
  "Has the `branch` an open pull request to `target`?"
  [dir branch target]
  (not (str/blank? (gh! dir
                        "pr" "list"
                        "--head" branch
                        "--base" target
                        "--state" "open"
                        "--json" "url"
                        "-q" ".[].url"))))

(defn open-proposal!
  "Pushes `sha` on `branch`, with a pull request to `target` when `pr?`. Another project can pin this commit at once:
  `target` moves to it without changing it. A secret in it ends the command, nothing pushed."
  [{:keys [normalln]} dir sha {:keys [branch target pr? body]}]
  (refuse-secrets! dir (str "origin/" target) sha)
  (git! dir "push" "-q" "--force-with-lease" "origin" (str sha ":refs/heads/" branch))
  (when (and pr? (not (open-pr? dir branch target)))
    (normalln "Pull request"
              (gh! dir
                   "pr" "create"
                   "--head" branch
                   "--base" target
                   "--title" (git! dir "log" "-1" "--format=%s" sha)
                   "--body" (or body (git! dir "log" "-1" "--format=%b" sha))))))

(defn close-proposal!
  "Waits for the `checks` of `sha` on `branch`, then moves `target` to that very commit. Returns `false`, `target`
  untouched, when it moved meanwhile; a push refused for another reason ends the command with the answer of GitHub, and so
  does a dependency pinned on a commit not on its main yet: its delivery may still fail."
  [{:keys [normalln]
    :as printers}
   dir
   sha
   {:keys [branch target checks]}]
  (wait-checks! printers
                dir
                {:sha sha
                 :branch branch}
                checks
                (on-missing printers dir branch))
  (when-let [pins (seq (maintenance/pins-in-delivery printers dir))]
    (stop! target
           "is not moved, these dependencies are not on their main yet:"
           (str/join ", " pins)
           "- once they are, run it again"))
  (let [follows? #(do (git! dir "fetch" "-q" "origin") (ancestor? dir (str "origin/" target) sha))
        push (when (follows?) (git dir "push" "-q" "origin" (str sha ":refs/heads/" target)))]
    (cond
      (:ok? push) (do (normalln target "moved to" (subs sha 0 7))
                      (git dir "push" "-q" "origin" "--delete" branch)
                      (git dir "fetch" "-q" "--prune" "origin")
                      true)
      ;; refused, and it did not move: validating again would end the same way
      (and push (follows?))
      (stop! "GitHub refuses to move" target "to" (str (subs sha 0 7) ", validated:") (:err push))
      :else (do (normalln target "moved meanwhile: the work must be rebased and validated again")
                false))))

(defn propose!
  "[[open-proposal!]], then [[close-proposal!]]."
  [printers dir sha proposal]
  (open-proposal! printers dir sha proposal)
  (close-proposal! printers dir sha proposal))

(defn- validate!
  "[[open-proposal!]], then waits for its checks: `target` does not move."
  [printers
   dir
   sha
   {:keys [branch checks]
    :as proposal}]
  (open-proposal! printers dir sha proposal)
  (wait-checks! printers
                dir
                {:sha sha
                 :branch branch}
                checks
                (on-missing printers dir branch))
  true)

(defn proposal-branch
  "The branch proposing the work of the branch `current` to `target`: named from the `message` for a work done on
  `target` itself, else `ship/<current>`, which tells the checks where it goes; `current` itself when it is such a branch
  or has a pull request already, `pr?`."
  [current target message pr?]
  (cond
    (= current target) (branch-name message)
    (or pr? (str/starts-with? current "ship/")) current
    :else (str "ship/" current)))

(defn- drop-pushed-work!
  "Deletes the remote branch of the work `current`, delivered under another name, when all its commits are `shas`, those
  gathered."
  [dir current shas]
  (let [remote (git dir "rev-parse" "--verify" "-q" (str "origin/" current))]
    (when (and (:ok? remote) (contains? (set shas) (:out remote)))
      (git dir "push" "-q" "origin" "--delete" current)
      (git dir "fetch" "-q" "--prune" "origin"))))

(defn- back-on-target!
  "Brings the local `target` to the commit delivered, and leaves the feature branch `current`."
  [{:keys [normalln]} dir current target]
  (when-not (= current target)
    (if (and (:ok? (git dir "switch" "-q" target))
             (:ok? (git dir "merge" "-q" "--ff-only" (str "origin/" target))))
      (git dir "branch" "-q" "-D" current)
      (normalln "The local"
                target
                "is not moved: it is in use elsewhere, or has its own commits"))))

(defn next-candidate
  "The tag of the next candidate of `version`, given the `tags` of the repository."
  [version tags]
  (let [n (->> tags
               (keep #(second (re-matches (re-pattern (str (java.util.regex.Pattern/quote version)
                                                           "-rc\\.(\\d+)"))
                                          %)))
               (map parse-long)
               (reduce max 0))]
    (str version "-rc." (inc n))))

(defn release!
  "Publishes `tag` by the workflow « Release » and follows it."
  [printers dir tag message]
  (dispatch! printers
             dir
             "release.yml"
             "main"
             {:tag tag
              :message message}))

(defn- run-bb
  "Runs the task `args` of the project `dir`, its output shown; does it succeed?"
  [dir & args]
  (zero? (:exit (apply p/shell
                       {:dir (str dir)
                        :continue true}
                       "bb"
                       args))))

(defn- resume-deploy!
  "Runs again the last run of the workflow `deploy` on `sha`, already on main, when it failed, and follows it. Returns
  `true` when it did."
  [{:keys [normalln]
    :as printers}
   dir
   sha
   deploy]
  (when-let [{:keys [databaseId url]} (first (:failed (checks-state [deploy]
                                                                    (runs-of dir sha nil))))]
    (normalln "The deployment had failed, it is run again:" url)
    (gh! dir "run" "rerun" (str databaseId))
    (Thread/sleep pause-ms)
    (wait-checks! printers dir {:sha sha} [deploy] (fn [checks _] checks))
    true))

(defn- proposed-on
  "The remote branch of `dir` proposing the commit `sha`, `nil` when there is none."
  [dir sha]
  (->> (git! dir
             "for-each-ref"
             "--points-at" sha
             "--format=%(refname:lstrip=3)" "refs/remotes/origin/ship/")
       lines
       first))

(defn promote!
  "Moves the project of this `path` to production: for a site, `main` moves to the commit tried on the
  computer, validated on its branch, then its deployment is followed; for an application, the workflow `:deploy` is started, which checks la, moves main and tries production. A
  commit already on main whose deployment failed is deployed again."
  [{:keys [normalln]
    :as printers}
   dir
   {:keys [kind checks deploy]}]
  (git! dir "fetch" "-q" "origin")
  (case kind
    :application (let [sha (git! dir "rev-parse" "origin/la")]
                   (if (= sha (git! dir "rev-parse" "origin/main"))
                     (when-not (resume-deploy! printers dir sha deploy)
                       (normalln "main is already on" (subs sha 0 7)))
                     (do
                       (wait-checks! printers dir {:sha sha} checks (on-missing printers dir "la"))
                       (dispatch! printers dir (workflow-file dir deploy) "la" {}))))
    :site (let [sha (git! dir "rev-parse" "HEAD")
                current (git! dir "branch" "--show-current")
                on-main? (= sha (git! dir "rev-parse" "origin/main"))]
            (when-not (and on-main? (resume-deploy! printers dir sha deploy))
              (when-not on-main?
                (let [branch
                      (or (proposed-on dir sha)
                          (stop! "This commit is not validated: deliver it with `bb claude-ship`"))]
                  (when-not (close-proposal! printers
                                             dir
                                             sha
                                             {:branch branch
                                              :target "main"
                                              :checks checks})
                    (stop! "Run `bb claude-ship` again: the site is to be tried on the new main")))
                (back-on-target! printers dir current "main"))
              (wait-checks! printers dir {:sha sha} [deploy] (on-missing printers dir "main"))))
    (stop! "Nothing to promote: reaching main is delivering")))

(defn- monorepo-of
  "The directory of the monorepo `dir` is in, `nil` when it is in none."
  [dir]
  (let [parent (fs/parent (fs/canonicalize dir))]
    (when (fs/exists? (fs/path parent "resources" "propagate.edn")) (str parent))))

(defn consumer-dir
  "The directory of the repository `repo`, `owner/name`, in the `monorepo`; `nil` when it is not there."
  [monorepo repo]
  (when-let [project (when monorepo (last (str/split repo #"/")))]
    (->> [project (str/replace project "-" "_")]
         (map #(str (fs/path monorepo %)))
         (some #(when (and (fs/directory? %)
                           (re-find (re-pattern
                                     (str "[:/]" (java.util.regex.Pattern/quote repo) "(\\.git)?$"))
                                    (:out (git % "remote" "get-url" "origin"))))
                  %)))))

(defn- promote-consumers!
  "Moves to production, one after the other, the applications `repos`, which tried the candidate."
  [{:keys [subtitle]} monorepo repos]
  (let [dirs (mapv (juxt identity #(consumer-dir monorepo %)) repos)]
    (when-let [absent (seq (keep (fn [[repo dir]] (when-not dir repo)) dirs))]
      (stop! "Not in the monorepo:"
             (str/join ", " absent)
             "- run `bb claude-promote` there, then the same command again"))
    (doseq [[repo dir] dirs]
      (subtitle "To production:" repo)
      (when-not (run-bb dir "claude-promote")
        (stop! "The production of" repo "failed: once repaired, run the same command again")))))

(defn- library-version!
  "The end of the path of a library: a candidate, its propagation, then, `agreed?`, the production of the applications
  using it and the final version. The agreement counts only for a candidate tried everywhere already: given before, it
  would be on trials nobody has seen."
  [{:keys [normalln]
    :as printers}
   dir
   {:keys [release]}
   version
   message
   agreed?]
  (let [tags (do (git! dir "fetch" "-q" "--tags" "origin") (lines (git! dir "tag" "-l")))
        sha (git! dir "rev-parse" "origin/main")
        candidate (build-deploy/candidate-of version (lines (git! dir "tag" "--points-at" sha)))
        monorepo (monorepo-of dir)
        progress #(build-deploy/read-trial-progress release sha)]
    (when (some #{version} tags) (stop! "The version" version "exists already"))
    (when-not candidate (release! printers dir (next-candidate version tags) message))
    (let [{:keys [untried to-promote]} (progress)]
      (if (and agreed? candidate (empty? untried))
        (do (promote-consumers! printers monorepo to-promote)
            (let [refusals (build-deploy/consumer-refusals
                            (mapv #(build-deploy/consumer-state % (symbol (:coordinate release)))
                                  (:consumers release))
                            sha)]
              (when (seq refusals) (stop! "Not final yet:" (str/join "; " refusals))))
            (release! printers dir version message))
        (do
          (when (seq untried)
            (when-not monorepo
              (stop!
               "Not in the monorepo: run there `bb claude-propagate`, then the same command again"))
            (when-not (run-bb monorepo
                              "claude-propagate"
                              (str (fs/file-name (fs/canonicalize dir))))
              (stop! "The propagation failed: once repaired, run the same command again")))
          (let [{:keys [untried to-promote]} (if (seq untried) (progress) {:to-promote to-promote})]
            (when (seq untried) (stop! "Not tried everywhere yet:" (str/join "; " untried)))
            (normalln
             "The candidate is tried everywhere. Your agreement is needed to go on, once your other trials are over:")
            (normalln (str "`bb claude-ship " version " --agreed -m \"…\"`")
                      (if (seq to-promote)
                        (str "puts in production " (str/join ", " to-promote) ", then publishes")
                        "publishes")
                      "the final version")))))))

(defn- warn-socle!
  "Tells the gaps towards `target` and the requirements of the socle not treated, before GitHub refuses the commit.
  `checked` is what [[sh]] returned of `bb deps-check`."
  [{:keys [normalln errorln]} checked]
  (let [{:keys [ok? out err]} checked]
    (when-not ok? (errorln "`bb deps-check` fails, GitHub may refuse the commit:"))
    (doseq [l (concat (lines out) (when-not ok? (lines err)))
            :when (or (not ok?)
                      (re-find #"Gap:|To classify:|Changed since read:|No longer applies:" l))]
      (normalln l))))

(defn ship!
  "Delivers the work of `dir` along its `path`, see [[ship]]."
  [{:keys [normalln subtitle]
    :as printers}
   dir
   {:keys [kind checks]
    :as path}
   {:keys [message version keep? agreed?]}]
  (let [target (integration kind)
        base (str "origin/" target)
        current (git! dir "branch" "--show-current")
        ;; every commit the work had, before it is rebased and gathered
        work (atom #{})]
    (when (str/blank? current) (stop! "Not on a branch"))
    (when (seq (lines (git! dir "status" "--porcelain")))
      (stop! "Some changes are not committed: commit them, or put them aside, then run it again"))
    (git! dir "fetch" "-q" "origin")
    (if (= (git! dir "rev-parse" "HEAD") (git! dir "rev-parse" base))
      (normalln "No commit to deliver," target
                "is already on" (subs (git! dir "rev-parse" base) 0 7))
      (loop [n 0]
        (swap! work into (lines (git! dir "rev-list" (str base "..HEAD"))))
        (rebase! dir base)
        (when (empty? (lines (git! dir "rev-list" (str base "..HEAD"))))
          (stop! "No commit to deliver: the work is behind" base))
        (subtitle "Fast tests: bb bp")
        (let [;; it only warns: read during the tests, not to wait for it
              checked (future (sh dir {:extra-env {"GITHUB_BASE_REF" target}} "bb" "deps-check"))]
          (when-not (zero? (:exit (p/shell {:dir (str dir)
                                            :continue true}
                                           "bb bp")))
            (stop! "`bb bp` fails, nothing is pushed"))
          (warn-socle! printers @checked))
        (let [sha (gather! dir base message keep?)]
          (subtitle "Commit" (subs sha 0 7) "-" (git! dir "log" "-1" "--format=%s"))
          (let [branch (proposal-branch current
                                        target
                                        (or message (git! dir "log" "-1" "--format=%s"))
                                        (and (not= current target) (open-pr? dir current target)))]
            (if ((if (= :site kind) validate! propose!)
                 printers
                 dir
                 sha
                 {:branch branch
                  :target target
                  :checks checks
                  :pr? (= :application kind)})
              (when (= branch (str "ship/" current)) (drop-pushed-work! dir current @work))
              (if (< n 3) (recur (inc n)) (stop! target "moves too often")))))))
    ;; the commit of a site waits on its branch: `main` puts online, only `promote!` moves it
    (when-not (= :site kind) (back-on-target! printers dir current target))
    (case kind
      :site (if (= (git! dir "rev-parse" "HEAD") (git! dir "rev-parse" base))
              (normalln "If its deployment failed, `bb claude-promote` runs it again")
              (do (normalln "Validated, not online yet: try it here, then, once agreed,"
                            "`bb claude-promote`")
                  (subtitle "On this computer: bb try")
                  (run-bb dir "try")))
      :library (when version (library-version! printers dir path version message agreed?))
      :application (normalln "la has it: try it there, then, once agreed, `bb claude-promote`")
      nil)))

;; ********************************************************************************
;; *** Tasks
;; ********************************************************************************

(defn- with-defaults [path] (update path :checks #(or % [validation])))

(defn- run-task
  [{:keys [title errorln]} title-msg f]
  (title title-msg)
  (try (f)
       build-exit-codes/ok
       (catch clojure.lang.ExceptionInfo e
         (if (::stop (ex-data e))
           (do (errorln (ex-message e)) build-exit-codes/general-errors)
           (throw e)))))

(def ^:private message-opt [["-m" "--message MESSAGE" "Message of the commit, or of the version"]])

(defn- misuse
  [{:keys [errorln normalln]} usage & texts]
  (apply errorln texts)
  (normalln "Usage:" usage)
  build-exit-codes/misuse)

(def ^:private version-re #"\d+\.\d+\.\d+")

(defn ship
  "Task `bb claude-ship [version] -m <message>`: delivers the commits of `app-dir` along its `path` (see the
  namespace). Stops at the first check that fails; run again, it goes on. Launching it is the agreement for all it
  does; a static site is started on the computer, not put online; for a library with a version, it stops before the production of the applications and the final version, both
  done by a second agreement (`--agreed`). Returns an exit code."
  [{:keys [normalln]
    :as printers}
   app-dir
   path]
  (let [{:keys [options arguments errors summary]}
        (build-cli-opts/parse-cli-args
         (concat
          build-cli-opts/help-options
          message-opt
          [["-k" "--keep" "Keep the commits as they are, one per feature already"]
           ["-a"
            "--agreed"
            "Second agreement: applications to production, then the final version of a library"]]))
        usage "bb claude-ship [<version>] -m \"<message>\" [--keep]"
        {:keys [help message keep agreed]} options
        version (first arguments)]
    (cond
      help (do (normalln "Usage:" usage) (normalln summary) build-exit-codes/ok)
      errors (misuse printers usage (str/join ", " errors))
      (and (nil? message) (or version (not keep))) (misuse printers usage "Message is mandatory")
      (or (next arguments)
          (and version (or (not= :library (:kind path)) (not (re-matches version-re version)))))
      (misuse printers usage "Only a library has a version, as 1.2.3:" (str/join " " arguments))
      :else (run-task printers
                      "Delivery of the work"
                      #(ship! printers
                              app-dir
                              (with-defaults path)
                              {:message message
                               :version version
                               :keep? keep
                               :agreed? agreed})))))

(defn release
  "Task `bb claude-release <version> -m <message>`: publishes a candidate, `1.2.3-rc.1`, or the final version, by the
  workflow « Release », which refuses it while something holds it back. Returns an exit code."
  [{:keys [normalln]
    :as printers}
   app-dir]
  (let [{:keys [options arguments errors summary]}
        (build-cli-opts/parse-cli-args (concat build-cli-opts/help-options message-opt))
        usage "bb claude-release <version> -m \"<message>\""
        [version & more] arguments]
    (cond
      (:help options) (do (normalln "Usage:" usage) (normalln summary) build-exit-codes/ok)
      errors (misuse printers usage (str/join ", " errors))
      (or more (not (re-matches #"\d+\.\d+\.\d+(-rc\.\d+)?" (str version))))
      (misuse printers usage "A version is 1.2.3-rc.1 or 1.2.3")
      (nil? (:message options)) (misuse printers usage "Message is mandatory")
      :else (run-task printers
                      (str "Version " version)
                      #(release! printers app-dir version (:message options))))))

(defn promote
  "Task `bb claude-promote`: moves an application, or a static site, to production, see [[promote!]]. Returns an exit
  code."
  [printers app-dir path]
  (let [cli-opts (build-cli-opts/parse-cli-args build-cli-opts/help-options)]
    (or (build-cli-opts/enter cli-opts (build-cli-opts/current-task))
        (run-task printers "To production" #(promote! printers app-dir (with-defaults path))))))
