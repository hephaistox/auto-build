(ns auto-build.tasks.deploy
  (:require
   [auto-build.os.cli-opts   :as build-cli-opts]
   [auto-build.os.cmd        :as    build-cmd
                             :refer [analyze-if-success analyze-res execute-if-success]]
   [auto-build.os.exit-codes :as build-exit-codes]
   [babashka.process         :as p]
   [clojure.string           :as str]))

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
  "Lists the last run of the validation workflow on `branch` for `commit`, the one to tag: the last run of the branch
  may be the one of a former commit, the run of the commit just pushed not started yet."
  [branch commit]
  ["gh"
   "run"
   "list"
   "--branch"
   branch
   "--commit"
   commit
   "--workflow"
   validation-workflow
   "--limit"
   "1"])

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
                          (gh-run-list-cmd target-branch-name (head-commit app-dir))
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
  version never changes: an existing tag fails the task. Returns an exit code."
  [{:keys [errorln title uri-str]
    :as printers}
   app-dir
   target-branch-name
   current-task]
  (if-let [exit-code (build-cli-opts/enter cli-opts current-task)]
    exit-code
    (let [title-msg (str "Deploy version " (uri-str tag))]
      (title title-msg)
      (if (every? some? [tag message])
        (-> (deploy* printers target-branch-name app-dir)
            (build-cmd/status-to-exit-code printers title-msg))
        (do (when-not tag (errorln "Tag is mandatory"))
            (when-not message (errorln "Message is mandatory"))
            (build-cli-opts/print-help-message cli-opts current-task)
            build-exit-codes/misuse)))))
