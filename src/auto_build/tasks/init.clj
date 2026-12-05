(ns auto-build.tasks.init
  "Initialzation of a repo, do preparation tasks:

  - Add wiki repo in `docs/wiki`"
  (:require
   [auto-build.os.cli-opts :as build-cli-opts]
   [auto-build.os.cmd      :as    build-cmd
                           :refer [printing]]))

(def cli-opts
  (-> build-cli-opts/help-options
      build-cli-opts/parse-cli-args))

(defn run
  "Clones the `wiki-repo` in `docs/wiki`. Returns an exit code when the options are wrong or the help is asked."
  [{:keys [title errorln normalln]
    :as _printers}
   wiki-repo]
  (if-let [exit-code (build-cli-opts/enter cli-opts (build-cli-opts/current-task))]
    exit-code
    (do (title "Build wiki repo")
        (printing ["git" "clone" wiki-repo "docs/wiki"] "." normalln errorln 10))))
