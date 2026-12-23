(ns auto-build.tasks.gha
  "What the workflow « Commit validation » of a project does, in one task: the workflow launches `bb gha` only, so
  the same checks run on the developer's computer, and a new one is added in the project's `bb.edn`, never in its
  workflow."
  (:require
   [auto-build.os.exit-codes :as build-exit-codes]
   [babashka.process         :as p]
   [clojure.string           :as str]))

(defn- diff
  "What git sees changed in `app-dir`."
  [app-dir]
  (:out (p/shell {:dir (str app-dir)
                  :out :string}
                 "git diff")))

(defn formatted?
  "Is the code of `app-dir` as `format-cmd` leaves it? The changes not committed yet are not a gap. The files it
  rewrites are printed."
  [{:keys [errorln]} app-dir format-cmd]
  (let [before (diff app-dir)
        {:keys [exit]} (p/shell {:dir (str app-dir)
                                 :continue true}
                                format-cmd)
        after (diff app-dir)]
    (cond
      (not (zero? exit)) false
      (= before after) true
      :else (do (errorln "The code is not formatted," format-cmd "rewrites it:")
                (p/shell {:dir (str app-dir)
                          :continue true}
                         "git --no-pager diff --stat")
                false))))

(defn gha
  "Runs the formatting check with `:format` (`bb format` by default, `nil` for none), then each command of `cmds` in
  `app-dir`, until the first one that fails. Returns an exit code."
  ([printers app-dir cmds] (gha printers app-dir cmds {:format "bb format"}))
  ([{:keys [title errorln]
     :as printers}
    app-dir
    cmds
    {format-cmd :format}]
   (title "Commit validation:"
          (str/join ", "
                    (cond->> cmds
                      format-cmd (cons format-cmd))))
   (if (and format-cmd (not (formatted? printers app-dir format-cmd)))
     build-exit-codes/general-errors
     (or (some (fn [cmd]
                 (let [{:keys [exit]} (p/shell {:dir (str app-dir)
                                                :continue true}
                                               cmd)]
                   (when-not (zero? exit) (errorln "Failed:" cmd) exit)))
               cmds)
         build-exit-codes/ok))))
