(ns auto-build.tasks.deploy
  (:require
   [auto-build.os.cli-opts   :as build-cli-opts]
   [auto-build.os.cmd        :as    build-cmd
                             :refer [analyze-if-success analyze-res execute-if-success]]
   [auto-build.os.exit-codes :as build-exit-codes]
   [clojure.string           :as str]))

;; ********************************************************************************
;; *** Task setup
;; ********************************************************************************

(def cli-opts
  (-> []
      (concat build-cli-opts/help-options
              build-cli-opts/verbose-options
              [["-t" "--tag TAG" "Tag name, e.g. 1.3.2"]
               ["-f" "--force" "Force the tag push to replace"]
               ["-m" "--message MESSAGE" "Message for tag"]])
      build-cli-opts/parse-cli-args))

(def verbose (get-in cli-opts [:options :verbose]))

(def tag (get-in cli-opts [:options :tag]))

(def message (get-in cli-opts [:options :message]))

(def force? (get-in cli-opts [:options :force]))

(def validation-workflow
  "The workflow whose last run on the target branch validates a version."
  "commit_validation.yml")

(defn gh-run-list-cmd
  "Lists the last run of the validation workflow on `branch`."
  [branch]
  ["gh" "run" "list" "--branch" branch "--workflow" validation-workflow "--limit" "1"])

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

(defn- msg-tokenize [s] (str "\"" s "" "\""))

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
      (analyze-if-success
       printers
       app-dir
       verbose
       (gh-run-list-cmd target-branch-name)
       "Last validation of the branch on github runners"
       (str "Branch " (uri-str target-branch-name) " is not validated on github runners.")
       :gh-run-list (fn [{:keys [out-stream]}] (last-run-status (first out-stream))))
      (analyze-if-success
       printers
       app-dir
       verbose
       (if force?
         ["git" "tag" "-f" "-a" tag "-m" (msg-tokenize message)]
         ["git" "tag" "-a" tag "-m" (msg-tokenize message)])
       (str "Create tag " (uri-str tag) " locally")
       (str "Creation of tag " (uri-str tag) " has failed. Use `-f` option to force.")
       :create-tag
       nil)
      (execute-if-success printers
                          app-dir
                          verbose
                          (concat ["git" "push" "origin" tag "--force-with-lease"]
                                  (when force? ["--force"]))
                          (str "Push tag " (uri-str tag))
                          (str "Fail to push tag " (uri-str tag))
                          :tag-push)))

(defn deploy
  "Task tagging a version: on `target-branch-name`, clean, pushed and validated by the last run of
  `commit_validation.yml`, creates the annotated tag given with `--tag` and `--message`, then pushes it. Returns an
  exit code."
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
