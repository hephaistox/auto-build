(ns auto-build.tasks.ship
  "The path of a commit, from the developer's computer to `main` and beyond, the same commands in every project:

  - `la`: runs the fast tests, gathers the work commits in one, pushes it, waits for the checks of GitHub,
    then moves the integration branch to that very commit; a static site is then started on the computer;
  - `prod`: moves an application or a static site to production; with a version, tags a commit of `main` of a
    library, by the workflow « Release », or of a tool.

  `bb la --pins-only` gives a project the last commits of its dependencies, and nothing else, see [[follow!]]: that is what
  `bb propagate` runs in each consumer of a library, in the monorepo, the only one knowing them all.

  A project gives its `path`, in its `bb.edn`:

  - `:kind`: `:tool` and `:library` (a commit of main is a release candidate, then a version if asked), `:application` (a pull
    request, then la, then main) and `:site`, the same path, but its trial environment is the computer;
  - `:checks`: the workflows a commit must pass, by their name, « Commit validation » by default;
  - `:deploy`: the workflow putting online, by its name, for a site or an application;
  - `:la`: how to ask the trial environment of an application what it runs, `{:version [path key] :health path}`: `path`
    answers a json whose `key` is the commit, whole or its first characters, and the health path 200 when it is good.
    Its address is the variable `LA_URL` of the repository on GitHub, or `:url`. With it, `bb la` waits for that
    environment, and `bb prod` switches it off, with the Clever login of the computer: no token is on GitHub;
  - `:release`: the consumers of a library, `{:coordinate :consumers :not-awaited}`, see `auto-build.tasks.deploy`.

  Every commit passes every check, whatever the files it changes."
  (:require
   [auto-build.os.cli-opts          :as build-cli-opts]
   [auto-build.os.exit-codes        :as build-exit-codes]
   [auto-build.project.cfg-mgt      :refer [extract-project project-dir]]
   [auto-build.project.chantier     :as chantier]
   [auto-build.tasks.copy           :as build-copy]
   [auto-build.tasks.deploy         :as build-deploy]
   [auto-build.tasks.issues         :as issues]
   [auto-build.tasks.maintenance    :as maintenance]
   [auto-build.tasks.repo-state     :as repo-state]
   [auto-build.tasks.secrets        :as secrets]
   [auto-build.tasks.spec-agreement :as spec-agreement]
   [babashka.fs                     :as fs]
   [babashka.process                :as p]
   [cheshire.core                   :as json]
   [clojure.edn                     :as edn]
   [clojure.string                  :as str]))

(def validation "The workflow validating a commit, by its name." "Commit validation")

(def ok-conclusions
  "How a check that does not hold a commit back ends."
  #{"success" "skipped" "neutral"})

(def ^:private promoted?
  "The kinds of project tried on `la`, then moved to `main`, which is production: a static site is an application whose
  trial environment is the computer."
  #{:application :site})

(defn integration
  "The branch a project of this `kind` integrates to: `la` when production is on `main`."
  [kind]
  (if (promoted? kind) "la" "main"))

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

(defn quota-reset
  "When the quota of GitHub is given back, in epoch seconds, from the headers of an `answer` of its API; `nil` when some of
  it is left, or it is not told. `gh api rate_limit` does not do: it was seen telling a full quota while all was refused."
  [answer]
  (let [header #(some-> (re-find (re-pattern (str "(?im)^" % ":\\s*(\\d+)")) (str answer))
                        second
                        parse-long)]
    (when (= 0 (header "x-ratelimit-remaining")) (header "x-ratelimit-reset"))))

(defn- quota-wait-s
  "How many seconds to wait for the quota of GitHub: its requests and its GraphQL questions have one each. A minute when
  no time is told: GitHub also slows down who asks too fast."
  [dir now-s]
  (let [resets (keep #(quota-reset (:out (apply sh dir "gh" "api" "-i" %)))
                     [["user"] ["graphql" "-f" "query={viewer{login}}"]])]
    (if (seq resets)
      ;; a bit later: the clocks may differ
      (max 5 (+ 5 (- (apply max resets) now-s)))
      60)))

(defn wait-s! "Waits `n` seconds." [n] (Thread/sleep (* 1000 n)))

(defn gh
  "[[sh]] for `gh` and its `args`. When GitHub refuses because its quota is used up, a delivery under way does not fail: it
  tells until when, waits, and asks again, 3 times at most. What was refused was not done."
  [dir & args]
  (loop [n 0]
    (let [{:keys [ok? out err]
           :as answer}
          (apply sh dir "gh" args)]
      (if (or ok? (= 3 n) (not (re-find #"(?i)rate limit" (str out "\n" err))))
        answer
        (let [now-s (quot (System/currentTimeMillis) 1000)
              s (quota-wait-s dir now-s)]
          (println (str "    The quota of GitHub is used up, waiting until "
                        (.format (java.time.format.DateTimeFormatter/ofPattern "HH:mm:ss")
                                 (.atZone (java.time.Instant/ofEpochSecond (+ now-s s))
                                          (java.time.ZoneId/systemDefault)))))
          (flush)
          (wait-s! s)
          (recur (inc n)))))))

(defn issues-work
  "What the commits of `range` in `dir` say of issues, see [[issues/work]]."
  [dir range]
  (issues/work (partial sh dir "git") range))

(defn update-issues!
  "Shows on GitHub where the `issues` are, see [[issues/update!]]."
  [printers dir issues]
  (issues/update! printers (partial gh dir) issues))

(defn- gh!
  [dir & args]
  (let [{:keys [ok? out err]} (apply gh dir args)]
    (when-not ok? (stop! "gh" (str/join " " args) "failed:" err))
    out))

(defn- lines [s] (remove str/blank? (str/split-lines (str s))))

(defn- ancestor? [dir a b] (:ok? (git dir "merge-base" "--is-ancestor" a b)))

(def pause-ms "How long to wait between two readings of GitHub." 15000)

;; ********************************************************************************
;; *** The commit
;; ********************************************************************************

(def ^:private trailer-re #"(?im)^(?:co-authored-by|imposed): .*$")

(defn- with-trailers
  "`message` with the lines `trailers` it lacks, in its last paragraph when it holds some already: git reads them only
  there."
  [message trailers]
  (let [message (str/trimr message)
        missing (remove (set (map str/trim (str/split-lines message))) (distinct trailers))
        last-paragraph (last (str/split message #"\n\s*\n"))
        trailers? (every? #(re-matches trailer-re %) (str/split-lines last-paragraph))]
    (cond-> message
      (seq missing) (str (if trailers? "\n" "\n\n") (str/join "\n" missing)))))

(defn- with-removals
  "`message` with the lines `removals` it lacks, in a paragraph of their own: among the trailers, git would not read these."
  [message removals]
  (let [message (str/trimr message)
        missing (remove (set (spec-agreement/removals message)) (distinct removals))
        paragraphs (str/split message #"\n\s*\n")
        trailers? (every? #(re-matches trailer-re %) (str/split-lines (last paragraphs)))
        [body trailers] (if trailers? (split-at (dec (count paragraphs)) paragraphs) [paragraphs])]
    (if (empty? missing)
      message
      (str/join "\n\n" (concat body [(str/join "\n" missing)] trailers)))))

(defn message-with-authors
  "`message`, with the co-authors of the gathered commits, whose messages are `former`, the line imposing one of them, and
  the agreements on what they remove from the specs."
  [message former]
  (-> message
      (with-removals (mapcat spec-agreement/removals former))
      (with-trailers (map str/trim (mapcat #(re-seq trailer-re %) former)))))

(defn message-imposed
  "`message`, telling its commit is imposed to the projects depending on this one: their `bb deps-check` refuses to go
  without it (`auto-build.tasks.maintenance/lateness`)."
  [message]
  (with-trailers message ["Imposed: yes"]))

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
  `keep?`, the commits stay as they are, the formatting being added to the last one. With `impose?`, the last
  commit is imposed, see [[message-imposed]]."
  [dir base message keep? impose?]
  (let [dirty? (seq (lines (git! dir "status" "--porcelain")))
        shas (lines (git! dir "rev-list" (str base "..HEAD")))]
    (when dirty? (git! dir "add" "-A"))
    (cond
      (empty? shas) nil
      keep? (when dirty? (git! dir "commit" "-q" "--amend" "--no-edit"))
      :else (let [former (map #(git! dir "log" "-1" "--format=%B" %) shas)]
              (git! dir "reset" "-q" "--soft" base)
              (git! dir "commit" "-q" "-m" (message-with-authors message former))))
    (when (and impose? (seq shas))
      (let [former (git! dir "log" "-1" "--format=%B")
            imposed (message-imposed former)]
        (when (not= former imposed) (git! dir "commit" "-q" "--amend" "-m" imposed))))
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
                 "databaseId,attempt,workflowName,status,conclusion,url,createdAt,event,headBranch")
            true)
    branch (filter #(= branch (:headBranch %)))))

(def ^:private attempt-of
  "What tells a run from the same one, run again."
  (juxt :databaseId :attempt))

(defn- rerun-failed!
  "Runs again on GitHub the `failed` runs, that failed before the command: their cause may be gone. Returns their
  attempts, `:outdated` for [[wait-checks!]]."
  [{:keys [normalln]} dir failed]
  (doseq [{:keys [workflowName databaseId url]} failed]
    (normalln "Failed before this command, run again:" workflowName url)
    (gh! dir "run" "rerun" (str databaseId) "--failed"))
  (set (map attempt-of failed)))

(defn wait-checks!
  "Waits until the workflows `checks` succeeded on `sha`, at most an hour. One that fails ends the command at once.
  One not started after a minute is told to `on-missing`, which starts it or gives it up, returning the checks still
  to wait for. With a `branch`, only its runs count. The attempts `outdated` were run again: GitHub may still tell their
  former result, it does not count."
  [{:keys [normalln]} dir {:keys [sha branch outdated]} checks on-missing]
  (normalln "Waiting for GitHub on" (subs sha 0 7) (str "- " (str/join ", " checks)))
  (loop [n 0
         checks checks]
    (let [{:keys [failed pending missing]} (checks-state checks
                                                         (map #(cond-> %
                                                                 (contains? outdated (attempt-of %))
                                                                 (assoc :status "queued"))
                                                              (runs-of dir sha branch)))]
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
      (when-not (:ok? (gh dir "run" "watch" (str id) "--exit-status" "--interval" "15"))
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

(defn- open-again!
  "[[open-proposal!]], then runs again the checks of `sha` that had failed on its branch before: pushing a commit GitHub
  has already starts nothing. `sha` is written in the file `tell-pushed`, if any. Returns the `proposal` to wait for."
  [printers
   dir
   sha
   {:keys [branch checks tell-pushed]
    :as proposal}]
  ;; read before the push: a check failing during the command is never run again
  (let [{:keys [failed]} (checks-state checks (runs-of dir sha branch))]
    (open-proposal! printers dir sha proposal)
    (when tell-pushed (spit tell-pushed sha))
    (assoc proposal :outdated (rerun-failed! printers dir failed))))

(defn- pins-in-delivery
  "The dependencies of `dir` still on their delivery branch: those it pins, and those of `pushed`, `{dep-alias sha}`, it
  only takes files from."
  [printers dir pushed]
  (distinct
   (concat (maintenance/pins-in-delivery printers dir)
           (for [[dep-alias sha] pushed
                 :when (= :in-delivery
                          (maintenance/delivery-state (maintenance/dep-url dep-alias nil) sha dir))]
             dep-alias))))

(defn- wait-pins!
  "Waits until no dependency of `dir` is still on its delivery branch, see [[pins-in-delivery]], at most an hour; one that
  left it without reaching its main ends the command. Whoever delivers them together ends it when one of them fails."
  [{:keys [normalln]
    :as printers}
   dir
   pushed]
  (loop [n 0]
    (when-let [pins (seq (pins-in-delivery printers dir pushed))]
      (when (zero? n)
        (normalln "Waiting for its dependencies to be on their main:" (str/join ", " pins)))
      (when (< n 240) (Thread/sleep pause-ms) (recur (inc n)))))
  (when-let [pins (seq (maintenance/pins-off-main printers dir))]
    (when-not (= pins (seq (maintenance/pins-in-delivery printers dir)))
      (stop!
       "These dependencies were made again on a main that moved, their commit is not the one pinned:"
       (str/join ", " pins)
       "- run it again"))))

(defn close-proposal!
  "Waits for the `checks` of `sha` on `branch`, then moves `target` to that very commit. Returns `false`, `target`
  untouched, when it moved meanwhile; a push refused for another reason ends the command with the answer of GitHub, and so
  does a dependency pinned on a commit not on its main yet: its delivery may still fail. With `await?`, it is waited for
  first, and so are those of `pushed`. `outdated`, see [[wait-checks!]]."
  [{:keys [normalln]
    :as printers}
   dir
   sha
   {:keys [branch target checks outdated await? pushed]}]
  (wait-checks! printers
                dir
                {:sha sha
                 :branch branch
                 :outdated outdated}
                checks
                (on-missing printers dir branch))
  (when await? (wait-pins! printers dir pushed))
  (when-let [pins (seq (pins-in-delivery printers dir pushed))]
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
  "[[open-again!]], then [[close-proposal!]]."
  [printers dir sha proposal]
  (close-proposal! printers dir sha (open-again! printers dir sha proposal)))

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

(defn- drop-stale-proposals!
  "Deletes on GitHub the branches `ship/` whose last commit is on `target`, just delivered, or among `shas`, those the work
  had before it was gathered: a delivery that failed leaves its own, named from another commit. One that moved meanwhile
  is kept."
  [{:keys [normalln]} dir target shas]
  (git dir "fetch" "-q" "--prune" "origin")
  (doseq [l (lines (:out (git dir
                              "for-each-ref"
                              "--format=%(objectname) %(refname:lstrip=3)"
                              "refs/remotes/origin/ship/")))
          :let [[sha branch] (str/split l #" " 2)]
          :when (or (contains? (set shas) sha) (ancestor? dir sha (str "origin/" target)))]
    (when (:ok? (git dir
                     "push"
                     "-q" (str "--force-with-lease=refs/heads/" branch ":" sha)
                     "origin" (str ":refs/heads/" branch)))
      (normalln "Branch of a former delivery deleted, its work is on" (str target ":") branch))))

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

(defn run-bb
  "Runs the task `args` of the project `dir`, its output shown; does it succeed? Out of any chantier: what is delivered is
  tried on the versions it pins."
  [dir & args]
  (zero? (:exit (apply p/shell
                       {:dir (str dir)
                        :extra-env chantier/outside
                        :continue true}
                       "bb"
                       args))))

(defn- has-task?
  [dir task]
  (let [f (fs/path dir "bb.edn")]
    (and (fs/exists? f)
         (contains? (:tasks (edn/read-string {:default (fn [_ v] v)} (slurp (str f)))) task))))

(defn- local-task
  "The task starting the project `dir` on the computer: `local`, or `try` in a project that has not renamed it yet."
  [dir]
  (if (has-task? dir 'local) "local" "try"))

(defn pins-message
  "The message of the commit moving the pins `before` to `after`, both `{lib sha}`."
  [before after]
  (let [moved (for [[lib sha] (sort after)
                    :when (not= sha (before lib))]
                (str (name lib) " " (subs sha 0 7)))]
    (if (seq moved) (str "Épinglages : " (str/join ", " moved)) "Fichiers partagés recopiés")))

(defn- commit-pins!
  "Pins the hephaistox dependencies of `dir` on the last commit of their main, the ones of the `bb.edn` just below it
  included, but not those of another repository; those of `pushed`, `{dep-alias sha}`, take that commit instead. Then
  `(copy! pins)` copies the files it shares with them, `pins` being `{dep-alias sha}`, false when it fails. What changed,
  if any, is committed."
  [{:keys [subtitle]
    :as printers}
   dir
   pushed
   copy!]
  (subtitle "Last versions of the hephaistox dependencies")
  (let [dirs (distinct (cons (str dir)
                             (->> (fs/glob dir "*/bb.edn")
                                  (map (comp str fs/parent))
                                  ;; the clones of the monorepo are other repositories
                                  (remove #(fs/exists? (fs/path % ".git")))
                                  sort)))
        pins (fn []
               (into {}
                     (for [d dirs
                           {:keys [dep-alias dep]} (maintenance/hephaistox-pins printers d)]
                       [dep-alias (:git/sha dep)])))
        before (pins)]
    (when (some some? (mapv #(maintenance/update-pins printers % pushed) dirs))
      (stop! "The last versions can't be read, nothing is pushed: put aside what changed"))
    (when-not (copy! (pins))
      (stop! "The shared files can't be copied, nothing is pushed: put aside what changed"))
    (when (seq (lines (git! dir "status" "--porcelain")))
      (git! dir "add" "-A")
      (git! dir "commit" "-q" "-m" (pins-message before (pins))))))

(defn- put-commit!
  "Puts in `to` the files of the commit `sha` of the dependency `dep-alias`: read in the clone beside the project `dir` when
  it has that commit, which may not be pushed yet, else on its repository."
  [dir dep-alias sha to]
  (let [beside (fs/path dir
                        ".."
                        (-> dep-alias
                            str
                            extract-project
                            project-dir))
        archive (str to ".tar")
        from (if (and (fs/exists? (fs/path beside ".git"))
                      (:ok? (git beside "cat-file" "-e" (str sha "^{commit}"))))
               beside
               (let [fetched (str to ".git")]
                 (git! dir "init" "-q" "--bare" fetched)
                 (git! fetched "fetch" "-q" "--depth" "1" (maintenance/dep-url dep-alias nil) sha)
                 fetched))]
    (fs/create-dirs to)
    (git! from "archive" "-o" archive sha)
    (when-not (:ok? (sh to "tar" "-xf" archive)) (stop! "The files of" dep-alias "can't be read"))))

(defn- copy-shared!
  "Copies in `w`, the project `dir` or a copy of it, the files its `ext_src.edn` lists, from the commits `shas` gives,
  `{dep-alias sha}`, or from the last one of main for the others. Nothing is read from the files beside it: a chantier may not
  have these projects, or have them on other commits. Did it succeed?"
  [printers dir w shas]
  (let [f (fs/path w "ext_src.edn")]
    (or (not (fs/exists? f))
        (let [content (edn/read-string (slurp (str f)))
              from (fs/create-temp-dir {:prefix "shared"})]
          (try (doseq [dep-alias (keys content)
                       :let [sha (or (get shas dep-alias)
                                     (maintenance/latest-sha (maintenance/dep-url dep-alias nil)
                                                             dir)
                                     (stop! "The last commit of" dep-alias "can't be read"))]]
                 (put-commit! dir
                              dep-alias
                              sha
                              (str (fs/path from
                                            (-> dep-alias
                                                str
                                                extract-project
                                                project-dir)))))
               (empty? (build-copy/copy-files! printers (str w "/") content (str from)))
               (finally (fs/delete-tree from)))))))

(defn take-pins!
  "Puts the work of `dir` on `base`, then its pins and its shared files are moved in a commit, see [[commit-pins!]]. The
  external dependencies do not move: that is `bb deps`."
  [printers dir base pushed]
  (rebase! dir base)
  (commit-pins! printers dir pushed #(copy-shared! printers dir dir (merge pushed %))))

;; ********************************************************************************
;; *** The last versions only, from what is published
;; ********************************************************************************

(defn- add-copy!
  "Adds the working copy `w` of `dir` at the head of `target` on its remote; with a `branch`, at that branch, local or else
  remote, put on top of it. `target` itself, named as the `branch`, is taken as it is here, its commits not delivered
  included."
  [dir w target branch]
  (let [base (str "origin/" target)
        ref (when branch
              (or (some #(when (:ok? (git dir "rev-parse" "--verify" "-q" (str % "^{commit}"))) %)
                        [(str "refs/heads/" branch) (str "refs/remotes/origin/" branch)])
                  (stop! "No branch" branch)))
        late? (and (= branch target) (ancestor? dir ref base))]
    (when (and (= branch target) (not late?) (not (ancestor? dir base ref)))
      (stop! "The local" target "has diverged from" base))
    (git! dir "worktree" "add" "-q" "--detach" w (if (and ref (not late?)) ref base))
    (rebase! w base)))

(defn- install-npm!
  "Installs in `w` the npm packages its tests need, when it locks some: a new copy has none."
  [w]
  (or (not (fs/exists? (fs/path w "package-lock.json")))
      (zero? (:exit (p/shell {:dir w
                              :continue true}
                             "npm" "ci"
                             "--no-audit" "--no-fund")))))

(def pins-branch "The branch proposing the last versions alone." "ship/pins")

(defn- try-site!
  "Starts the static site in `dir` on the computer, its trial environment: `la` has its commit already."
  [{:keys [normalln subtitle]} dir]
  (let [task (local-task dir)]
    (subtitle "On this computer: bb" task)
    (when-not (run-bb dir task)
      (stop! "la has it, but it could not be tried here: try it by"
             (str "`bb " task "`,")
             "then, once agreed, `bb prod`")))
  (normalln "la has it, not online yet: once tried and agreed, `bb prod`"))

(defn- refuse-unagreed!
  "Stops when the work of `dir` changes specs without an agreement on them, its commits being gathered under `message`."
  [printers dir message]
  (when-not (= build-exit-codes/ok (spec-agreement/check printers dir message))
    (stop! "Its specs are not agreed, nothing is pushed")))

(defn follow!
  "Gives the project `dir` the last commit of its hephaistox dependencies, or the ones of `pushed`, and nothing else,
  along its `path`. All is done in a temporary copy of the branch it integrates to, as published: neither its files nor its
  branches are touched, a work in progress is not delivered. One commit holds the pins and the shared files; it is pushed
  on [[pins-branch]] without a test here, those of GitHub being awaited, unless `check?`, then the integration branch
  moves to it. A static site is then started on the computer from that copy, the clone not having this commit. With `branch`, the commits of that branch go with it, see [[add-copy!]]. With `dry-run?`, the commits are
  shown, nothing is pushed. The commit is written in the file `tell-pushed`, but when there is nothing to deliver. The
  copy is removed at the end, but kept after a failure."
  [{:keys [normalln subtitle]
    :as printers}
   dir
   {:keys [kind checks]}
   {:keys [branch pushed check? dry-run? tell-pushed]}]
  (let [target (integration kind)
        base (str "origin/" target)
        dir (str (fs/canonicalize dir))
        tmp (str (fs/create-temp-dir {:prefix "pins"}))
        w (str (fs/path tmp (fs/file-name dir)))
        remove-copy! (fn [] (git dir "worktree" "remove" "--force" w) (fs/delete-tree tmp))
        ;; whoever delivers several projects stops this one when one it depends on fails
        on-stop (Thread. ^Runnable remove-copy!)]
    (.addShutdownHook (Runtime/getRuntime) on-stop)
    (try (git! dir "fetch" "-q" "origin")
         (add-copy! dir w target branch)
         (commit-pins! printers w pushed #(copy-shared! printers dir w (merge pushed %)))
         (let [sha (git! w "rev-parse" "HEAD")]
           (cond
             (= sha (git! w "rev-parse" base)) (normalln "Already up to date")
             dry-run? (do (normalln (git! w "log" "--stat" "--format=%h %s" (str base "..HEAD")))
                          (when tell-pushed (spit tell-pushed sha))
                          (normalln "Nothing is pushed"))
             (and check? (not (and (install-npm! w) (run-bb w "gha"))))
             (stop! "Its tests fail, nothing is pushed")
             :else (let [_ (refuse-unagreed! printers w nil)
                         proposal {:branch pins-branch
                                   :target target
                                   :checks checks
                                   :pr? (promoted? kind)
                                   :await? (boolean (seq pushed))
                                   :pushed pushed
                                   :tell-pushed tell-pushed}]
                     (subtitle "Commit" (subs sha 0 7) "-" (git! w "log" "-1" "--format=%s"))
                     (when-not (propose! printers w sha proposal)
                       ;; made again, it would not be the commit the next projects pin
                       (stop! target "moved meanwhile, run it again"))
                     (drop-stale-proposals! printers dir target [])
                     (when (= :site kind)
                       (when-not (install-npm! w)
                         (stop!
                          "la has it, but its npm packages can't be installed here to try it"))
                       (try-site! printers w)))))
         (remove-copy!)
         (catch clojure.lang.ExceptionInfo e
           (if (fs/exists? w) (normalln "Its copy is kept in" w) (remove-copy!))
           (throw e))
         (finally (.removeShutdownHook (Runtime/getRuntime) on-stop)))))

;; ********************************************************************************
;; *** The trial environment of an application
;; ********************************************************************************

(defn- la-address
  "The address of the trial environment `la`, without a last slash."
  [dir {:keys [url]}]
  (let [address (or url (gh! dir "variable" "get" "LA_URL"))]
    (when (str/blank? address) (stop! "The variable LA_URL of the repository is not set on GitHub"))
    (str/replace address #"/+$" "")))

(defn- http-get
  "`{:code :body}` of `url`, the code \"000\" when nothing answers."
  [dir url]
  (let [[_ body code] (re-matches #"(?s)(.*)\n(\d{3})"
                                  (:out (sh dir "curl" "-s" "-m" "20" "-w" "\n%{http_code}" url)))]
    {:code (or code "000")
     :body body}))

(defn- la-runs?
  "Does the environment `la`, at `address`, run the commit `sha`?"
  [dir address {[path k] :version} sha]
  (let [commit (try (get (json/parse-string (:body (http-get dir (str address path))) true) k)
                    ;; off, it answers a page
                    (catch Exception _ nil))]
    (boolean (and (string? commit) (<= 7 (count commit)) (str/starts-with? sha commit)))))

(defn- wait-la!
  "Waits until the environment `la` runs `sha` in good health, at most 20 minutes, the push having switched it on.
  Returns its address."
  [{:keys [normalln]}
   dir
   {:keys [health]
    :as la}
   sha]
  (let [address (la-address dir la)]
    (normalln "Waiting for la to run" (subs sha 0 7))
    (loop [n 0]
      (cond
        (and (la-runs? dir address la sha) (= "200" (:code (http-get dir (str address health)))))
        address
        (< 80 n)
        (stop!
         "la does not run"
         (subs sha 0 7)
         "in good health after 20 minutes: see its logs on Clever, or start it there if it was stopped, then run it again")
        :else (do (Thread/sleep pause-ms) (recur (inc n)))))))

(defn clever-app
  "The id of the Clever application whose address is `address`, the one Clever gives it; `nil` for another address."
  [address]
  (some->> (re-matches #"https://app-([0-9a-f]{8}(?:-[0-9a-f]{4}){3}-[0-9a-f]{12})\.cleverapps\.io"
                       address)
           second
           (str "app_")))

(defn- clever-stop
  "Stops the Clever application `id`, answers as [[sh]], when there is no `clever` too."
  [dir id]
  (try (sh dir "clever" "stop" "--app" id)
       (catch java.io.IOException e
         {:ok? false
          :err (ex-message e)})))

(defn- switch-off-la!
  "Switches off the environment `la` once production runs `sha`, unless it received another commit. Production is done:
  what goes wrong here is told, and does not fail the command."
  [{:keys [normalln errorln]} dir la sha]
  (try (git! dir "fetch" "-q" "origin")
       (let [address (la-address dir la)
             id (clever-app address)]
         (cond
           (not= sha (git! dir "rev-parse" "origin/la")) (normalln
                                                          "la received another commit: it stays on")
           (not= sha (git! dir "rev-parse" "origin/main"))
           (normalln "main is not on" (str (subs sha 0 7) ": la stays on"))
           (not (la-runs? dir address la sha))
           (normalln "la does not run" (str (subs sha 0 7) ": nothing to switch off"))
           (nil? id) (errorln "la stays on: its address does not tell its Clever application")
           :else (let [{:keys [ok? err]} (clever-stop dir id)]
                   (if ok?
                     (normalln "la is switched off, the next `bb la` switches it on")
                     (errorln "la stays on, run `bb prod` again or stop it on Clever:" err)))))
       (catch clojure.lang.ExceptionInfo e
         (if (::stop (ex-data e)) (errorln "la stays on:" (ex-message e)) (throw e)))))

(defn- deployed?
  "Is every run of the workflow `deploy` on `sha` over, the last one successful?"
  [dir sha deploy]
  (let [runs (filter #(= deploy (:workflowName %)) (runs-of dir sha nil))]
    (and (every? #(= "completed" (:status %)) runs)
         (every? empty? (vals (checks-state [deploy] runs))))))

;; ********************************************************************************
;; *** Production
;; ********************************************************************************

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

(defn promote!
  "Moves the application or the static site of this `path` to production: the workflow `:deploy` is started on la, it
  checks la, moves main and puts it online. A commit already on main whose deployment failed is deployed again. The trial
  environment `:la`, that a static site does not have, is then switched off."
  [{:keys [normalln]
    :as printers}
   dir
   {:keys [kind checks deploy la]}]
  (when-not (promoted? kind) (stop! "Nothing to promote without a version"))
  ;; a branch gone from GitHub proposes nothing any more
  (git! dir "fetch" "-q" "--prune" "origin")
  (let [sha (git! dir "rev-parse" "origin/la")
        issues (issues-work dir "origin/main..origin/la")]
    (if (= sha (git! dir "rev-parse" "origin/main"))
      (let [resumed? (resume-deploy! printers dir sha deploy)]
        (when-not resumed? (normalln "main is already on" (subs sha 0 7)))
        ;; the last time, la may have stayed on
        (when (and la (or resumed? (deployed? dir sha deploy)))
          (switch-off-la! printers dir la sha)))
      (do (wait-checks! printers dir {:sha sha} checks (on-missing printers dir "la"))
          (dispatch! printers dir (workflow-file dir deploy) "la" {})
          (when la (switch-off-la! printers dir la sha))
          (update-issues! printers dir issues)))))

(defn- consumers-ready!
  "Ends the command unless every consumer of the library of this `release` has the commit `sha`, validated, on its main."
  [release sha]
  (let [{:keys [untried to-promote]} (build-deploy/read-trial-progress release sha)]
    (when (seq untried)
      (stop! "Not tried everywhere yet:"
             (str/join "; " untried)
             "- run `bb propagate` in the monorepo"))
    (when (seq to-promote)
      (stop! "Tried, not in production yet:" (str/join ", " to-promote) "- run `bb prod` there"))))

(defn- push-tag!
  "Tags the commit `sha` as `version`, on the computer then on GitHub: on both, or on none."
  [dir sha version message]
  (git! dir "tag" "-a" version "-m" message sha)
  (let [{:keys [ok? err]} (git dir "push" "-q" "origin" (str "refs/tags/" version))]
    (when-not ok? (git dir "tag" "-d" version) (stop! "GitHub refuses the tag" version "-" err))))

(defn wait-version!
  "Waits, an hour at most, until nothing is running on GitHub on the branch `target` of `dir`, so that a version is not
  refused for a workflow about to succeed: the documentation starts once the commit is validated. Ends the command at once
  when something else keeps it back, nothing being started. The work in progress is told once, without keeping it back,
  `kept` being the branches of the project. `read-facts` reads what [[repo-state/version-progress]] decides on."
  ([printers dir target kept]
   (wait-version! printers dir target kept #(repo-state/remote-facts dir target)))
  ([{:keys [normalln]} dir target kept read-facts]
   (let [followers (repo-state/read-followers dir)]
     (loop [n 0
            told nil]
       (let [facts (read-facts)
             {:keys [running refused]}
             (repo-state/version-progress facts followers target (java.time.Instant/now))]
         (when (zero? n)
           (doseq [notice (repo-state/version-notices facts (cons target kept))]
             (normalln "In progress, not in this version," (str/join ": " notice))))
         (when (seq refused)
           (stop! "Not published, nothing is started:"
                  (str/join "; " (map (partial str/join ": ") refused))))
         (when (seq running)
           (when (< 240 n) (stop! "Not over after an hour:" (str/join ", " running)))
           (when (not= told running)
             (normalln "Waiting for GitHub on" target "-" (str/join ", " running)))
           (Thread/sleep pause-ms)
           (recur (inc n) running)))))))

(defn promote-version!
  "Turns the current commit of the library or tool of this `path`, a release candidate since it is on main, into
  `version`. Nothing is tested again: the commit must be validated, and for a library, every awaited consumer must have
  it on its main, validated. A library is published by the workflow « Release », the chain, once nothing runs on main nor
  keeps it back, see [[wait-version!]]; a tool gets its tag."
  [{:keys [normalln]
    :as printers}
   dir
   {:keys [kind release]}
   version
   message]
  (git! dir "fetch" "-q" "--tags" "origin")
  (let [sha (git! dir "rev-parse" "HEAD")
        short-sha (subs sha 0 7)]
    (when (seq (lines (git! dir "tag" "-l" version)))
      (stop! "The version" version "exists already: a published version never changes"))
    (when-not (ancestor? dir sha "origin/main")
      (stop! short-sha "is not on main: deliver it with `bb la`"))
    ;; first: on main, the commit just delivered may be under validation again
    (when (= :library kind)
      (consumers-ready! release sha)
      (wait-version! printers dir "main" (:kept release ["gh-pages"])))
    (let [{:keys [failed pending missing]} (checks-state [validation] (runs-of dir sha nil))]
      (when (seq (concat failed pending missing)) (stop! short-sha "is not validated on GitHub")))
    (if (= :library kind)
      (dispatch! printers
                 dir
                 "release.yml"
                 "main"
                 {:tag version
                  :message message
                  :commit sha})
      (push-tag! dir sha version message))
    (normalln "Version" version "is on" short-sha)))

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
   {:keys [kind checks la]}
   {:keys [message keep? impose? pins? pushed tell-pushed]}]
  (let [target (integration kind)
        base (str "origin/" target)
        current (git! dir "branch" "--show-current")
        ;; every commit the work had, before it is rebased and gathered
        work (atom #{})
        ;; those its commits cite, before they are gathered in one
        issues (atom {})]
    (when (str/blank? current) (stop! "Not on a branch"))
    (when (seq (lines (git! dir "status" "--porcelain")))
      (stop! "Some changes are not committed: commit them, or put them aside, then run it again"))
    (git! dir "fetch" "-q" "origin")
    (when pins?
      (swap! work into (lines (git! dir "rev-list" (str base "..HEAD"))))
      (take-pins! printers dir base pushed))
    (if (= (git! dir "rev-parse" "HEAD") (git! dir "rev-parse" base))
      (if impose?
        (stop! "No commit to impose:"
               target
               "has them all. An empty commit can be, it contains the others")
        (normalln "No commit to deliver," target
                  "is already on" (subs (git! dir "rev-parse" base) 0 7)))
      (loop [n 0]
        (swap! work into (lines (git! dir "rev-list" (str base "..HEAD"))))
        (rebase! dir base)
        (when (empty? (lines (git! dir "rev-list" (str base "..HEAD"))))
          (stop! "No commit to deliver: the work is behind" base))
        (swap! issues merge (issues-work dir (str base "..HEAD")))
        ;; before the tests: nothing else is worth it until the specs are agreed
        (refuse-unagreed! printers dir (when-not keep? message))
        (subtitle "Fast tests: bb bp")
        (let [;; it only warns: read during the tests, not to wait for it
              checked (future (sh dir
                                  {:extra-env (assoc chantier/outside "GITHUB_BASE_REF" target)}
                                  "bb"
                                  "deps-check"))]
          (when-not (run-bb dir "bp") (stop! "`bb bp` fails, nothing is pushed"))
          (warn-socle! printers @checked))
        (let [sha (gather! dir base message keep? impose?)]
          (subtitle "Commit" (subs sha 0 7) "-" (git! dir "log" "-1" "--format=%s"))
          ;; `Closes` may only be in the message given
          (swap! issues merge (issues-work dir (str base "..HEAD")))
          (update-issues! printers dir @issues)
          (let [branch (proposal-branch current
                                        target
                                        (or message (git! dir "log" "-1" "--format=%s"))
                                        (and (not= current target) (open-pr? dir current target)))]
            (if (propose! printers
                          dir
                          sha
                          {:branch branch
                           :target target
                           :checks checks
                           :pr? (promoted? kind)
                           :await? (boolean (seq pushed))
                           :tell-pushed tell-pushed})
              (do (when (= branch (str "ship/" current)) (drop-pushed-work! dir current @work))
                  (drop-stale-proposals! printers dir target @work))
              (if (< n 3) (recur (inc n)) (stop! target "moves too often")))))))
    (back-on-target! printers dir current target)
    ;; those GitHub closed as the commit arrived
    (update-issues! printers dir @issues)
    (case kind
      :site (if (= (git! dir "rev-parse" base) (git! dir "rev-parse" "origin/main"))
              (normalln
               "Production has it already: if its deployment failed, `bb prod` runs it again")
              (try-site! printers dir))
      :library
      (normalln
       "main has it, a release candidate: `bb propagate` in the monorepo has it tried, then `bb prod <version>` tags it")
      :application
      (let [sha (git! dir "rev-parse" base)]
        (cond
          (nil? la) (normalln "la has it: try it there, then, once agreed, `bb prod`")
          ;; nothing was delivered: la may be off, no push switches it on
          (= sha (git! dir "rev-parse" "origin/main"))
          (normalln
           "Production has it already: la may be off, start it on Clever to try it there again")
          :else (normalln "la runs it, in good health: try it on"
                          (str (wait-la! printers dir la sha) ", then, once agreed, `bb prod`"))))
      (normalln "main has it, a release candidate: once tried, `bb prod <version>` tags it"))))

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
  "Task `bb la -m <message>`: delivers the commits of `app-dir` along its `path` (see the namespace), imposed to the
  projects depending on it with `--impose`, after its own hephaistox dependencies moved to their last commit with
  `--pins`. Stops at the first check that fails; run again, it goes on, a check that had
  failed on this very commit being run again. With `--pins-only`, delivers the last versions alone, see [[follow!]]. Launching it is the agreement for all it does; a static site is then started on the computer. A second agreement, `bb prod`, puts in production or tags a version.
  Returns an exit code."
  [{:keys [normalln]
    :as printers}
   app-dir
   path]
  (let
    [{:keys [options arguments errors summary]}
     (build-cli-opts/parse-cli-args
      (concat
       build-cli-opts/help-options
       message-opt
       [["-k" "--keep" "Keep the commits as they are, one per feature already"]
        ["-i"
         "--impose"
         "Impose the commit to the projects depending on this one, without the delay of 7 days"]
        ["-p"
         "--pins"
         "First, in a commit, pin the hephaistox dependencies on their last commit and copy the shared files"]
        [nil
         "--pin LIB=SHA"
         "With --pins, take this commit of a dependency, pushed but not on its main yet, and wait for it before moving"
         :parse-fn
         #(let [[lib sha] (str/split % #"=" 2)] [(symbol lib) sha])
         :validate
         [(fn [[_ sha]] (re-matches #"[0-9a-f]{40}" (str sha))) "a whole sha is asked, lib=sha"]
         :assoc-fn
         (fn [m k [lib sha]] (assoc-in m [k lib] sha))]
        [nil "--pushed FILE" "Write in this file the commit pushed, as soon as it is"]
        [nil
         "--pins-only"
         "Deliver the last commit of the hephaistox dependencies and the shared files, not the work here: from what is published, in a copy, tested by GitHub only"]
        [nil "--branch NAME" "With --pins-only, deliver that branch too"]
        [nil "--check" "With --pins-only, run bb gha here before the push"]
        [nil "--dry-run" "With --pins-only, show the commits, push nothing"]]))
     usage
     "bb la -m \"<message>\" [--keep] [--impose] [--pins [--pin <lib>=<sha>]] [--pushed <file>] | --pins-only [--pin <lib>=<sha>] [--branch <name>] [--check] [--dry-run] [--pushed <file>]"
     {:keys [help message keep impose pins pin pushed pins-only branch check dry-run]} options]
    (cond
      help (do (normalln "Usage:" usage) (normalln summary) build-exit-codes/ok)
      errors (misuse printers usage (str/join ", " errors))
      (seq arguments)
      (misuse printers usage "A version is given to `bb prod`:" (str/join " " arguments))
      (and pins-only (or message keep impose pins))
      (misuse printers
              usage
              "--pins-only delivers no work: neither -m, --keep, --impose nor --pins")
      (and (not pins-only) (or branch check dry-run))
      (misuse printers usage "--branch, --check and --dry-run are given with --pins-only")
      pins-only (run-task printers
                          "Delivery of the last versions"
                          #(follow! printers
                                    app-dir
                                    (with-defaults path)
                                    {:branch branch
                                     :pushed pin
                                     :check? check
                                     :dry-run? dry-run
                                     :tell-pushed pushed}))
      (not (or message keep))
      (misuse
       printers
       usage
       "Message is mandatory: -m \"<message>\" gathers the commits in one, --keep delivers them as they are")
      (and pin (not pins)) (misuse printers usage "--pin is given with --pins")
      :else (run-task printers
                      "Delivery of the work"
                      #(ship! printers
                              app-dir
                              (with-defaults path)
                              {:message message
                               :keep? keep
                               :impose? impose
                               :pins? pins
                               :pushed pin
                               :tell-pushed pushed})))))

(defn promote
  "Task `bb prod`: moves an application, or a static site, to production, see [[promote!]]; with a version,
  `bb prod 1.2.3`, tags the current commit of a library or a tool, see [[promote-version!]]. Returns an exit
  code."
  [{:keys [normalln]
    :as printers}
   app-dir
   path]
  (let [{:keys [options arguments errors summary]}
        (build-cli-opts/parse-cli-args (concat build-cli-opts/help-options message-opt))
        versioned? (not (promoted? (:kind path)))
        usage (if versioned? "bb prod <version> [-m \"<message>\"]" "bb prod")
        [version & more] arguments]
    (cond
      (:help options) (do (normalln "Usage:" usage) (normalln summary) build-exit-codes/ok)
      errors (misuse printers usage (str/join ", " errors))
      (and versioned? (or more (not (re-matches version-re (str version)))))
      (misuse printers usage "A version is asked, as 1.2.3")
      versioned? (run-task printers
                           (str "Version " version)
                           #(promote-version! printers
                                              app-dir
                                              path
                                              version
                                              (or (:message options) (str "Version " version))))
      (or version (:message options))
      (misuse printers usage "An application or a site has no version")
      :else (run-task printers "To production" #(promote! printers app-dir (with-defaults path))))))
