(ns auto-build.tasks.gha
  "What the workflow « Commit validation » of a project does, in one task: the workflow launches `bb gha` only, so
  the same checks run on the developer's computer, and a new one is added in the project's `bb.edn`, never in its
  workflow."
  (:require
   [auto-build.os.exit-codes        :as build-exit-codes]
   [auto-build.tasks.spec-agreement :as spec-agreement]
   [babashka.process                :as p]
   [clojure.string                  :as str]))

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

(defn- parts-of
  "The `[part commands]` pairs of `checks`, a list of commands being one part without a name."
  [checks]
  (if (string? (first checks)) [[nil checks]] checks))

(defn- asked-parts
  "The `parts` asked on the command line: all of them without argument, `nil` when it names none of them, after telling
  the usage of `task`."
  [{:keys [errorln]} task parts]
  (let [[part & more] *command-line-args*
        asked (if part (filter #(= part (first %)) parts) parts)]
    (if (or more (empty? asked))
      (errorln (str "Usage: bb " task)
               (when (ffirst parts) (str "[" (str/join "|" (map first parts)) "]")))
      asked)))

(defn- run-cmds
  "Runs each of `cmds` in `app-dir`, until the first one that fails, named. Returns an exit code."
  [{:keys [errorln]} app-dir cmds]
  (or (some (fn [cmd]
              (let [{:keys [exit]} (p/shell {:dir (str app-dir)
                                             :continue true}
                                            cmd)]
                (when-not (zero? exit) (errorln "Failed:" cmd) exit)))
            cmds)
      build-exit-codes/ok))

(defn gha
  "Refuses specs changed without an agreement (`auto-build.tasks.spec-agreement`), then runs the formatting check with
  `:format` (`bb format` by default, `nil` for none), then each command of `checks` in
  `app-dir`, until the first one that fails. `checks` is the list of the commands, or `[part commands]` pairs:
  `bb gha <part>` runs this part only, so the chain runs the parts side by side, and `bb gha` all of them, one after
  the other; the specs and the formatting are checked with the first part. The commands of `:long`, written as `checks`, are named and
  not run: [[test-long]] does. Returns an exit code."
  ([printers app-dir checks] (gha printers app-dir checks {}))
  ([{:keys [title normalln]
     :as printers}
    app-dir
    checks
    {format-cmd :format
     long-checks :long
     :or {format-cmd "bb format"}}]
   (let [parts (parts-of checks)]
     (if-let [asked (asked-parts printers "gha" parts)]
       (let [first? (= (first parts) (first asked))
             format-cmd (when first? format-cmd)
             cmds (mapcat second asked)]
         (title "Commit validation:"
                (str/join ", "
                          (cond->> cmds
                            format-cmd (cons format-cmd))))
         (when (seq long-checks)
           (normalln "Long tests, run apart by `bb test-long`:"
                     (str/join ", " (mapcat second (parts-of long-checks)))))
         (cond
           (and first? (not= build-exit-codes/ok (spec-agreement/check printers app-dir)))
           build-exit-codes/general-errors
           (and format-cmd (not (formatted? printers app-dir format-cmd)))
           build-exit-codes/general-errors
           :else (run-cmds printers app-dir cmds)))
       build-exit-codes/misuse))))

(defn test-long
  "Runs the commands of `long-checks`, those given to [[gha]] as `:long`, in `app-dir`, until the first one that fails:
  what the workflow « Long tests » does, in one task. `bb test-long <part>` runs this part only. Returns an exit code."
  [{:keys [title]
    :as printers}
   app-dir
   long-checks]
  (if-let [asked (asked-parts printers "test-long" (parts-of long-checks))]
    (let [cmds (mapcat second asked)]
      (title "Long tests:" (str/join ", " cmds))
      (run-cmds printers app-dir cmds))
    build-exit-codes/misuse))
