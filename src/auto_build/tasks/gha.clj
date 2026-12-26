(ns auto-build.tasks.gha
  "What the workflow « Commit validation » of a project does, in one task: the workflow launches `bb gha` only, so
  the same checks run on the developer's computer, and a new one is added in the project's `bb.edn`, never in its
  workflow."
  (:require
   [auto-build.os.exit-codes :as build-exit-codes]
   [babashka.process         :as p]
   [clojure.string           :as str]))

(defn diff
  "What git sees changed in `app-dir`, along the options `args` of its command."
  [app-dir & args]
  (:out (apply p/shell
               {:dir (str app-dir)
                :out :string}
               "git"
               "diff"
               args)))

(defn formatted?
  "Is the code of `app-dir` as `format-cmd` leaves it? The changes not committed yet are not a gap. The files it
  rewrites are printed."
  [{:keys [errorln normalln]} app-dir format-cmd]
  (let [before (diff app-dir)
        {:keys [exit]} (p/shell {:dir (str app-dir)
                                 :continue true}
                                format-cmd)
        after (diff app-dir)]
    (cond
      (not (zero? exit)) false
      (= before after) true
      :else (do (errorln "The code is not formatted," format-cmd "rewrites it:")
                (normalln (diff app-dir "--stat"))
                false))))

(defn gha
  "Runs the formatting check with `:format` (`bb format` by default, `nil` for none), then each command of `checks` in
  `app-dir`, until the first one that fails. `checks` is the list of the commands, or `[part commands]` pairs:
  `bb gha <part>` runs this part only, so the chain runs the parts side by side, and `bb gha` all of them, one after
  the other; the formatting is checked with the first part. Returns an exit code."
  ([printers app-dir checks] (gha printers app-dir checks {}))
  ([{:keys [title errorln]
     :as printers}
    app-dir
    checks
    {format-cmd :format
     :or {format-cmd "bb format"}}]
   (let [parts (if (string? (first checks)) [[nil checks]] checks)
         [part & more] *command-line-args*
         asked (if part (filter #(= part (first %)) parts) parts)
         format-cmd (when (= (first parts) (first asked)) format-cmd)
         cmds (mapcat second asked)]
     (if (or more (empty? asked))
       (do (errorln "Usage: bb gha"
                    (when (ffirst parts) (str "[" (str/join "|" (map first parts)) "]")))
           build-exit-codes/misuse)
       (do (title "Commit validation:"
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
                 build-exit-codes/ok)))))))
