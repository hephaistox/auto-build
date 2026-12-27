(ns auto-build.tasks.integrate
  "Validates a pull request, then moves the integration branch to its very commit (`.github/scripts/integrate.sh`), by the
  script of the version of auto-build the project pins: it changes with that pin only.

  For a project without the script, which `bb copy` gives to the others. A step of a workflow, babashka installed, runs
  `bb -m auto-build.tasks.integrate \"$PR\"`, with `GH_TOKEN` and the permissions `contents`, `pull-requests`,
  `actions` and `statuses` in writing, `checks` in reading."
  (:require
   [auto-build.echo          :refer [level1-header]]
   [auto-build.os.exit-codes :as build-exit-codes]
   [babashka.fs              :as fs]
   [babashka.process         :as p]
   [clojure.java.io          :as io]))

(defn script
  "The script `integrate.sh` of the version of auto-build being run."
  []
  (-> (io/resource "auto_build/tasks/integrate.clj")
      io/file
      ;; tasks, auto_build, src, then the repository
      (->> (iterate fs/parent))
      (nth 4)
      (fs/path ".github" "scripts" "integrate.sh")
      str))

(defn integrate
  "Integrates the pull request `pr` of `GITHUB_REPOSITORY`. Returns an exit code."
  [{:keys [errorln]} pr]
  (if (re-matches #"\d+" (str pr))
    (:exit (p/shell {:continue true} "bash" (script) (str pr)))
    (do (errorln "The number of the pull request is mandatory") build-exit-codes/misuse)))

(defn -main [& [pr]] (System/exit (integrate level1-header pr)))
