(ns auto-build.tasks.delivery
  "Delivery of a built application by git: the build directory becomes a local repo, pushed by force to the hosting
  remote, named `clever`."
  (:require
   [auto-build.os.cmd :refer [execute-if-success]]))

(def remote "Name of the hosting remote." "clever")

(defn local-repo
  "Turns `target-dir` into a git repo on branch `master` committing all its files, with the hosting remote at
  `repo-url` when it is given. The url is never printed."
  [res printers target-dir verbose repo-url]
  (cond-> (execute-if-success res
                              printers
                              target-dir
                              verbose
                              ["git" "init" "-b" "master"]
                              "Creates a local repo"
                              "Error during local repo creation"
                              :init-repo)
    repo-url (execute-if-success printers
                                 target-dir
                                 verbose
                                 ["git" "remote" "add" remote repo-url]
                                 "Link to the production repository"
                                 "Error when linking to the production repository"
                                 :remote-repo)
    true (execute-if-success printers
                             target-dir
                             verbose
                             ["git" "add" "."]
                             "Add all to index"
                             "Error when adding files to index"
                             :create-stage)
    true (execute-if-success printers
                             target-dir
                             verbose
                             ["git" "commit" "-m" "\"auto\""]
                             "Commit"
                             "Error during commit creation"
                             :commit)))

(defn push
  "Pushes by force the local repo of `target-dir` to the hosting remote."
  [res printers target-dir verbose]
  (execute-if-success res
                      printers
                      target-dir
                      verbose
                      ["git" "push" "--force" "-u" remote "master"]
                      "Push to the production repository"
                      "Error during push"
                      :push))
