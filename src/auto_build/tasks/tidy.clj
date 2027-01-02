(ns auto-build.tasks.tidy
  "Tells whether a work is over in the repository (socle:REQ-DPT-005): nothing uncommitted, untracked, stashed or
  unpushed, no branch but those of the project, neither local nor on `origin`, no open issue nor pull request, but the issues waiting for
  someone or something out of the project, told apart (`auto-build.tasks.repo-state/waiting-issues`), and
  the last run of each workflow on the integration branch succeeded. Read with git and the GitHub CLI. The project
  also conforms to the socle, by its registry (socle:REQ-DPT-004), and each decision, a requirement of the socle as the
  project applies it or a choice of its own specs, has an agreement that still holds (auto-build:REQ-MNT-034).

  A final version refused only because internal consumers have not validated its candidate yet is told apart, and
  does not fail: a repository is valid whatever its consumers pin, only the version waits for them."
  (:require
   [auto-build.os.exit-codes        :as build-exit-codes]
   [auto-build.os.git               :as git]
   [auto-build.tasks.deploy         :as build-deploy]
   [auto-build.tasks.repo-state     :as repo-state]
   [auto-build.tasks.socle-registry :as socle-registry]
   [auto-build.tasks.spec-choices   :as spec-choices]
   [clojure.string                  :as str]))

(defn refused-for-consumers?
  "Does `log`, the one of the failed steps of a release, tell it was refused only because of internal consumers
  (`auto-build.tasks.deploy/consumer-refusals`)?"
  [log]
  (let [refusals (map second (re-seq #"Not published: (.*)" (str log)))]
    (and (some? (seq refusals))
         (every? #(re-find #"^\S+ (does not pin it on its|has not validated its) " %) refusals))))

(defn- consumers-pending
  "When the last release among `runs` was refused only because of the internal `consumers`, what they still miss to
  prove the last commit of `integration`: `{:sha :refusals}`, no refusal when a release can be run again. `nil` when
  the release is green, or failed for another reason."
  [app-dir integration runs {:keys [consumers coordinate]}]
  (let [{:strs [databaseId status]
         :as run}
        (get (repo-state/last-runs runs) repo-state/release-workflow)]
    (when (and (seq consumers)
               (= "completed" status)
               (not (repo-state/green? run))
               (refused-for-consumers?
                (str/join
                 "\n"
                 (repo-state/out-lines app-dir "gh" "run" "view" (str databaseId) "--log-failed"))))
      (when-let [sha (first (git/out-lines app-dir "rev-parse" (str "origin/" integration)))]
        {:sha sha
         :refusals (build-deploy/consumer-refusals
                    (mapv #(build-deploy/consumer-state % (symbol coordinate)) consumers)
                    sha)}))))

(defn report
  "The lines to print, as `[level text detail]` with `level` `:ok`, `:info` or `:error`, given the `found` findings of the
  project, the `waiting` issues and the `pending` consumers (`consumers-pending`): the state of the project first, then the issues
  waiting and the consumers, for information only."
  [found
   waiting
   {:keys [sha refusals]
    :as pending}]
  (let [commit (some-> sha
                       (subs 0 7))]
    (concat
     (if (empty? found)
       [[:ok
         "Project ok: nothing left in progress, committed, pushed, merged, no open question, the chain green, conforming to the socle, every decision agreed"
         (when pending "but its last release")]]
       (for [[kind detail] found] [:error (str kind ":") detail]))
     (for [issue waiting] [:info "Issue waiting:" issue])
     (cond
       (nil? pending) nil
       (seq refusals)
       (cons [:info "Consumers not up to date:" (str "the release waits for them to pin " commit)]
             (for [r refusals] [:info "  -" r]))
       :else [[:info
               "Release to run again:"
               (str "refused when consumers were not up to date, they now all pin " commit)]]))))

(defn tidy
  "Checks the repository `app-dir` is clean: its integration branch is `integration`, its branches are `integration`
  and `kept` ones; and that it conforms to the socle (`auto-build.tasks.socle-registry/findings`), its
  choices agreed (`auto-build.tasks.spec-choices/findings`). With the internal `:consumers` and the `:coordinate` of the project, those of
  `auto-build.tasks.deploy/deploy`, a release waiting for its consumers is told apart from what is left in the
  project, without failing. A consumer badly declared, or not
  declared, is told (`auto-build.tasks.deploy/declaration-gaps`). Returns an exit code."
  ([printers app-dir integration kept] (tidy printers app-dir integration kept {}))
  ([{:keys [title normalln errorln]} app-dir integration kept release]
   (title "Repository clean, the work over")
   (let [socle-findings (future (socle-registry/findings app-dir))
         consumers-gaps (future (build-deploy/read-declaration-gaps app-dir release))
         {:keys [runs]
          :as fs}
         (repo-state/facts app-dir integration)
         pending (consumers-pending app-dir integration runs release)
         found (concat (repo-state/findings (cond-> fs
                                              pending repo-state/without-release)
                                            (cons integration kept))
                       @socle-findings
                       (spec-choices/findings app-dir)
                       (for [gap @consumers-gaps] ["consumers" gap]))]
     (doseq [[level text detail] (report found (repo-state/waiting-issues fs) pending)]
       (apply (if (= :error level) errorln normalln) (remove nil? [text detail])))
     (if (seq found) build-exit-codes/general-errors build-exit-codes/ok))))
