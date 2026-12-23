(ns auto-build.os.cli-opts
  "Parse cli options.

  Proxy to [tools.cli](https://github.com/clojure/tools.cli)"
  (:require
   [auto-build.echo.base     :as build-base]
   [auto-build.os.exit-codes :as build-exit-codes]
   [clojure.set              :as set]
   [clojure.string           :as str]
   [clojure.tools.cli        :as tools-cli]))

;; ********************************************************************************
;; Private
;; ********************************************************************************

(def ^:private normalln build-base/normalln)
(def ^:private errorln build-base/errorln)

(defn- print-usage-line
  "Prints `Usage: <launcher> <task> [options]` followed by `more`. The launcher is the `:launcher` of `current-task`,
  `bb` when it has none, and is left out when it is `nil` or blank (a task not launched by bb)."
  [current-task & more]
  (let [launcher (get current-task :launcher "bb")]
    (apply normalln
           (concat ["Usage:"]
                   (when-not (str/blank? launcher) [launcher])
                   [(:name current-task) "[options]"]
                   more))))

(defn- print-usage-msg
  "Returns the string for the summary of the task."
  [{:keys [summary]
    :as _parsed-cli-opts}
   current-task]
  (print-usage-line current-task)
  (normalln)
  (normalln "Options:")
  (normalln summary))

(defn- print-usage-msg-with-args
  "Returns the string for the summary of the task."
  [{:keys [summary]
    :as _parsed-cli-opts}
   current-task
   argument-name
   argument-desc]
  (print-usage-line current-task argument-name)
  (normalln)
  (normalln argument-name "should be" argument-desc)
  (normalln "Options:")
  (normalln summary))

(defn- print-error-message
  [cli-opts current-task]
  (when-let [errors (:errors cli-opts)]
    (errorln (str/join \newline errors))
    (print-usage-msg cli-opts current-task)
    build-exit-codes/misuse))

(defn- print-verbose
  [cli-opts]
  (when (and (number? (get-in cli-opts [:options :verbose]))
             (<= 2 (get-in cli-opts [:options :verbose])))
    (normalln "Options are:")
    (normalln (pr-str cli-opts))
    nil))

(defn print-help-message
  "Prints the usage of the task. Returns the exit code 0."
  [cli-opts current-task]
  (print-usage-msg cli-opts current-task)
  build-exit-codes/ok)

(defn- print-help
  [cli-opts current-task]
  (when (get-in cli-opts [:options :help]) (print-help-message cli-opts current-task)))

(defn- print-help-with-args
  [cli-opts current-task argument-name argument-desc]
  (when (get-in cli-opts [:options :help])
    (print-usage-msg-with-args cli-opts current-task argument-name argument-desc)
    build-exit-codes/ok))

(defn- print-no-args-required
  [cli-opts]
  (when-not (empty? (:arguments cli-opts))
    (errorln "No arguments are required: " (:arguments cli-opts))
    build-exit-codes/misuse))

;; ********************************************************************************
;; Public
;; ********************************************************************************

;; Definitions
(defn current-task
  "The running babashka task, as `babashka.tasks/current-task` returns it, or `{:name \"<task>\" :launcher nil}` outside
  a bb task (e.g. in a JVM REPL). Lets a task parse its options without asking its caller for the current task.

  A task launched otherwise than by bb passes its own map, with the `:launcher` its usage shows (e.g.
  `{:name \"-m my.batch\" :launcher \"clojure -M\"}`); without `:launcher`, the usage shows `bb`."
  []
  (or (try ((requiring-resolve 'babashka.tasks/current-task)) (catch Exception _ nil))
      {:name "<task>"
       :launcher nil}))

(def help-options [["-h" "--help" "Print usage."]])

(def verbose-options
  [["-v" "--verbose" "Verbose" :update-fn (fn [val] (if (nil? val) 1 (inc val)))]])

(defn str-to-kw
  "Turn a string starting with : and turn it into an actual keyword. Returns `nil` otherwise"
  [s]
  (when (= \: (first s))
    (->> s
         rest
         (apply str)
         keyword)))

;; Parsing
(defn parse-cli-args
  "Parse `cli-args` (defaulted to actual cli arguments.) with `cli-options.`.

  Returns a map with `[options arguments errors summary]` fields."
  ([cli-options] (tools-cli/parse-opts *command-line-args* cli-options))
  ([cli-args cli-options] (tools-cli/parse-opts cli-args cli-options)))

(declare parse-argument-list)

(defn parse-list-task-args
  "Parses the options and arguments of a task taking a list of arguments (e.g. test aliases): `arg-list` are the
  arguments the task proposes, `defined-args` those the project defines."
  [arg-list defined-args]
  (-> (concat help-options verbose-options)
      parse-cli-args
      (parse-argument-list arg-list defined-args)))

(defn- replace-all
  [{:keys [arguments]
    :as cli-opts}
   arg-list]
  (cond-> cli-opts
    (contains? (set arguments) "all") (assoc :arguments arg-list)
    (empty? arguments) (assoc :arguments arg-list)))

(defn parse-argument-list
  "Adds to `parsed-cli-opts` the arguments the task can take: `:valid-args` are those asked, proposed by the task
  (`arg-list`) and defined by the project (`defined-args`); `all` or no argument asks for all of them."
  [parsed-cli-opts arg-list defined-args]
  (let [parsed-cli-opts (replace-all parsed-cli-opts arg-list)
        defined-args (set defined-args)
        arg-list (set arg-list)
        arguments (set (:arguments parsed-cli-opts))
        valid-args (set/intersection arguments arg-list defined-args)]
    (assoc parsed-cli-opts
           :defined-args defined-args
           :arg-list arg-list
           :valid-args valid-args
           :not-defined-arg-list (set/difference arg-list defined-args)
           :not-arg-list (set/difference arguments arg-list))))

;; ********************************************************************************
;; entering functions
;; ********************************************************************************

(defn enter
  "Enter task execution. No argument is required

  Returns `nil` if ok or an exit code if an error occured."
  [cli-opts current-task]
  (or (print-verbose cli-opts)
      (print-help cli-opts current-task)
      (print-error-message cli-opts current-task)
      (print-no-args-required cli-opts)))

(defn- print-arg-in-list
  [cli-opts current-task argument-name argument-desc]
  (let [{:keys [valid-args not-arg-list not-defined-arg-list]} cli-opts]
    (when (empty? valid-args) (errorln "A valid argument is mandatory"))
    (when-not (empty? not-defined-arg-list)
      (normalln "Warning: these arguments are skipped as they are not defined: "
                (str/join ", " not-defined-arg-list)))
    (when-not (empty? not-arg-list)
      (normalln "Warning: these arguments are skipped as they are not part of the list: "
                (str/join ", " not-arg-list)))
    (when (empty? valid-args)
      (print-usage-msg-with-args cli-opts current-task argument-name argument-desc)
      build-exit-codes/misuse)))

(defn enter-args-in-a-list
  "As enter, but with arguments that should be in  `arg-list`.

  `argument-name` and `argument-desc` are used to display erros.

  Returns `nil` if ok or an exit code if an error occured."
  [cli-opts current-task argument-name arg-list]
  (let [argument-desc (apply str (concat ["["] (str/join "|" arg-list) ["]"]))]
    (or (print-verbose cli-opts)
        (print-help-with-args cli-opts current-task argument-name argument-desc)
        (print-error-message cli-opts current-task)
        (print-arg-in-list cli-opts current-task argument-name argument-desc))))
