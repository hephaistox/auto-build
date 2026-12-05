(ns auto-build.os.cmd
  "Execute an external command, called **cmd**.

  `cmd` are made of a vector of strings like `[\"ls\" \"-la\"]`

  There are many flavors to execute this command, the generic one made of `create-process`, `wait-for`, ... and the helpers to simplify some typical use cases.

  All functions deal with a **process**, a map describing the command execution and then enriched as the process is going on."
  (:refer-clojure :exclude [delay])
  (:require
   [auto-build.data.fixed-size-queue :as build-fix-size-queue]
   [auto-build.os.exit-codes         :as build-exit-codes]
   [auto-build.os.filename           :as build-filename]
   [babashka.process                 :as p]
   [clojure.java.io                  :as io]
   [clojure.string                   :as str]))

(defn parameterize
  "Turns `cmd` to an edn string parameter of a clojure command, e.g. `:version '\"1.0\"'`."
  [cmd]
  (str "'\"" cmd "\"'"))

(defn quote-arg
  "Quotes `s` so the command tokenizer passes it as one argument, unchanged, even with spaces, apostrophes or double
  quotes (e.g. a commit message). The tokenizer takes all between single quotes literally, and reads `\\\"` as a
  double quote between double quotes: a backslash followed by a double quote, or ending `s`, is not supported
  when `s` holds an apostrophe."
  [s]
  (if (str/includes? s "'") (str "\"" (str/replace s "\"" "\\\"") "\"") (str "'" s "'")))

(defn when-success?
  "Returns `printers` if `res` is successful, `nil` otherwise"
  ([res printers message] (when-success? res printers message nil))
  ([{:keys [status]
     :as _res}
    {:keys [subtitle errorln]
     :as printers}
    message
    error-message]
   (if (= :success status)
     (do (when message (subtitle message)) printers)
     (do (when error-message (errorln error-message)) nil))))

(defn final-cmd
  "Returns the status and print the message if status is successful"
  [{:keys [status]
    :as _res}
   {:keys [subtitle title]
    :as _printers}
   message
   end-message]
  (when message (subtitle message))
  (when end-message (title end-message))
  status)

(defn- watch-proc-stream
  "Watch the `stream-kw` process in the `bb-proc` (babashka process) and listen to each new line in the stream:
  * stores the line in `a-stream`, an atom containing a fixed size queue of strings
  * prints the line with `on-new-line`

  To save resources, if the stream is empty a pause of `delay` milliseconds is waited before checking again

  `a-stream` and `on-new-line` could be `nil` and will skip their behavior"
  [a-stream bb-proc stream-kw on-new-line delay]
  (with-open [rdr (io/reader (get bb-proc stream-kw))]
    (let [proc-in-bb-proc (:proc bb-proc)
          delay (if (and (number? delay) (pos? delay)) delay 10)]
      (binding [*in* rdr]
        (loop []
          (let [line (read-line)]
            (when line
              (when on-new-line (on-new-line line))
              (when a-stream (swap! a-stream build-fix-size-queue/enqueue line)))
            (let [remaining-lines? (.ready rdr)
                  proc-alive? (.isAlive proc-in-bb-proc)]
              (when (and (empty? line) (not remaining-lines?)) (Thread/sleep delay))
              (when (or remaining-lines? proc-alive?) (recur)))))))))

;; ********************************************************************************
;; Detailed API
;; ********************************************************************************

(defn to-str "Turns `cmd` into an executable command" [cmd] (str "`" (str/join " " cmd) "`"))

(defn create-process
  "Starts the execution of the command `cmd` in directory `dir` and store command outputs in atoms respectively named in `:out-stream` and `:err-stream`.
  To save resources, if the stream is empty a pause of `delay` milliseconds is waited before checking again
  Only `max-out-lines` and `max-err-lines` are stored in the atoms, if `nil` no value is stored at all.

  It's a non blocking function, next step could be `still-running?`, `wait-for` or `kill`.

  Returns a `process` with:

   * `:cmd` the command, e.g. [\"ls\" \"-la\"]
   * `:cmd-str` the command as a string e.g. `ls -la`
   * `:dir` the directory as provided by the user, e.g. \"\"
   * `:status` is a value among `:wip`, `:didnt-start`, `:success`, `:fail`
   * `:adir` the expanded directory (useful for debug), e.g. \"/User/johndoe/hephaistox\"

   * If the command starts successfully, it returns also
      * `:status = :wip`
      * `:bb-proc` the babashka process, normally for internal use only
      * `out-stream` a fixed size queue of lines to print on out stream
      * `err-stream` a fixed size queue of lines to print on err stream
   * If not - most probably if directory or command does not exist - returns a `process` with
      * `status=:cmd-doesnt-exist`
      * and prints an error message

  `cant-start` is executed if the command execution can't start.
  `on-end` will be executed once, at the end of an execution"
  [cmd dir on-out on-err on-end delay cant-start max-out-lines max-err-lines]
  (if (empty? cmd)
    {:status :empty-cmd}
    (let [adir (-> (if (str/blank? dir) "." dir)
                   build-filename/absolutize)
          out-lines (when (number? max-out-lines) (atom (build-fix-size-queue/init max-out-lines)))
          err-lines (when (number? max-err-lines) (atom (build-fix-size-queue/init max-err-lines)))
          cmd-str (str/join " " cmd)]
      (merge {:cmd cmd
              :cmd-str cmd-str
              :dir dir
              :status :wip
              :adir adir}
             ;; Create a process that will destroy itself, will not create
             ;; any exception, and not print anything
             (try (let [bb-proc (p/process {:shutdown p/destroy-tree
                                            :continue true
                                            :out nil
                                            :err nil
                                            :dir adir}
                                           cmd-str)]
                    {:bb-proc bb-proc
                     :out-stream out-lines
                     :err-stream err-lines
                     :readers [(future (watch-proc-stream out-lines bb-proc :out on-out delay)
                                       (when on-end (on-end)))
                               (future (watch-proc-stream err-lines bb-proc :err on-err delay))]})
                  (catch Exception exception
                    (when cant-start (cant-start cmd))
                    {:exception exception
                     :status :didnt-start}))))))

(defn still-running?
  "Returns true if the `process` is still living?"
  [process]
  (let [bb-proc (:bb-proc process)] (if bb-proc (p/alive? bb-proc) false)))

(defn wait-for
  "Block the current thread execution until the end of `process`.

  This function is noop if the status is different from :wip

  Otherwise, the process is executed, if it is failing:
     * functions `out-print-ln` and `on-err` are called with `(on-out line)`. That functions could be `nil`.

  Returns the `process` with `out-stream` and `err-stream` turned into vector of strings, once all the lines of
  the process are read."
  [{:keys [bb-proc cmd out-stream err-stream status readers]
    :as process}
   on-out
   on-err]
  (if (and (= :wip status) bb-proc)
    (let [process (-> process
                      (update :bb-proc deref)
                      (dissoc :readers))
          _ (run! deref readers)
          exit (get-in process [:bb-proc :exit])
          status (if (= 0 exit) :success :fail)]
      (when (and on-err (not= :success status))
        (on-err (str "Error during execution of " (to-str cmd))))
      ;; It's important to print message first, as stream manipulation
      ;; could be long, and message order messed up
      (let [out-stream (-> out-stream
                           deref
                           build-fix-size-queue/content)
            err-stream (-> err-stream
                           deref
                           build-fix-size-queue/content)]
        (when (and on-out (not= :success status))
          (run! on-out out-stream)
          (when-not (empty? err-stream) (on-out "Error stream:") (run! on-out err-stream)))
        (cond-> (assoc process :status status)
          out-stream (assoc :out-stream out-stream)
          err-stream (assoc :err-stream err-stream))))
    process))

(defn kill
  "Kill `process` if it is still running

  Returns `process` with `killed`."
  [{:keys [bb-proc cmd-str]
    :as process}
   on-out]
  (if (still-running? process)
    (do (p/destroy-tree bb-proc)
        (when (fn? on-out) (on-out (str "process `" cmd-str "` is killed")))
        (assoc process :killed? true :success? false))
    process))

(defn exec-cmd
  "Returns the string of the execution of a command `cmd`"
  [cmd]
  (str "execute command `" (to-str cmd) "`"))

;; ********************************************************************************
;; High level API
;; ********************************************************************************
(defn muted
  "When only exit code is useful.

  Print nothing, even errors, is blocking."
  [cmd dir]
  (-> (create-process cmd dir nil nil nil 0 nil 0 0)
      (wait-for nil nil)))

(defn muted-non-blocking
  "When only side effects are important, no feedback on terminal. Most probably elsewhere"
  [cmd dir]
  (create-process cmd dir nil nil nil 0 nil 0 0))

(defn as-string
  "Returns only data in process, as strings"
  ([cmd dir] (as-string cmd dir 1000 1000))
  ([cmd dir max-out-lines max-err-lines]
   (-> (create-process cmd dir nil nil nil 1 nil max-out-lines max-err-lines)
       (wait-for nil nil))))

(defn printing-non-blocking
  "When a command should be printed on the terminal, like a REPL, a compilation, ....

  This command is non blocking"
  [cmd dir on-out on-err on-end delay]
  (create-process cmd dir on-out on-err on-end delay #(on-err "Cant' start" % "in dir" dir) 0 0))

(defn printing
  "Print the whole command execution on the terminal. Is blocking until the end."
  [cmd dir on-out on-err delay]
  (-> (create-process cmd dir on-out on-err nil delay #(on-err "Cant' start" % "in dir" dir) 0 0)
      (wait-for nil nil)))

(defn print-on-error
  "Does not print on the terminal, except if an error occur."
  [cmd dir on-out on-err delay max-out-lines max-err-lines]
  (-> (create-process cmd
                      dir
                      nil
                      nil
                      nil
                      delay
                      #(on-err "Cant' start" % "in dir" dir)
                      max-out-lines
                      max-err-lines)
      (wait-for on-out on-err)))

(defn print-verbosely
  "Prints the whole execution of `cmd` when `verbose`, only its errors otherwise."
  [verbose cmd dir on-out on-err delay max-out-lines max-err-lines]
  (if verbose
    (printing cmd dir on-out on-err delay)
    (print-on-error cmd dir on-out on-err delay max-out-lines max-err-lines)))

(defn execute-whateverstatus
  "Executes `cmd` in `app-dir` whatever `previous-res` status, printing `subtitle-msg`, the command output only on
  error unless `verbose`, and `error-msg` on failure. Returns `previous-res` with the process under `concept-kw`;
  its `:status` stays the one of `previous-res` when it has failed, otherwise it is `:success` or `:cmd-failed`."
  [previous-res
   {:keys [normalln errorln subtitle]
    :as _printers}
   app-dir
   verbose
   cmd
   subtitle-msg
   error-msg
   concept-kw]
  (when (fn? subtitle) (subtitle subtitle-msg))
  (when verbose (normalln "Execute" cmd))
  (let [res (if verbose
              (printing cmd app-dir normalln errorln 10)
              (print-on-error cmd app-dir normalln errorln 10 100 100))
        {:keys [status]} res
        previous-status (:status previous-res)]
    (merge previous-res
           {:status status
            concept-kw res}
           (when-not (= status :success) (errorln error-msg) {:status :cmd-failed})
           (when (and previous-status (not= :success previous-status)) {:status previous-status}))))

(defn analyze-res
  "Executes `cmd` in `app-dir`, then analyzes its result with `stream-to-res-fn`, which returns a map with its own
  `:status` and any data. Returns `previous-res` with the merged result under `concept-kw`."
  [previous-res
   {:keys [normalln errorln subtitle]
    :as _printers}
   app-dir
   verbose
   cmd
   subtitle-msg
   error-msg
   concept-kw
   stream-to-res-fn]
  (when (fn? subtitle) (subtitle subtitle-msg))
  (when verbose (normalln "Execute" cmd))
  (let [res (as-string cmd app-dir 100 100)
        {:keys [status]} res
        _
        (when (and (number? verbose) (<= 3 verbose)) (normalln "Command result is") (normalln res))
        updated-res
        (if (and (= status :success) (fn? stream-to-res-fn)) (stream-to-res-fn res) res)]
    (merge
     previous-res
     {:status status
      concept-kw (merge res updated-res)}
     (when-not (= (:status updated-res) :success) (errorln error-msg) {:status :cmd-failed}))))

(defn analyze-if-success
  "As `analyze-res` when `previous-res` is successful; otherwise prints that the step is skipped."
  [{previous-status :status
    :as previous-res}
   {:keys [subtitle]
    :as printers}
   app-dir
   verbose
   cmd
   subtitle-msg
   error-msg
   concept-kw
   stream-to-res-fn]
  (if (= :success previous-status)
    (analyze-res previous-res
                 printers
                 app-dir
                 verbose
                 cmd
                 subtitle-msg
                 error-msg
                 concept-kw
                 stream-to-res-fn)
    (do (subtitle "Skip:" subtitle-msg) (assoc previous-res concept-kw :skipped))))

(defn execute-if-success
  "As `execute-whateverstatus` when `previous-res` is successful; otherwise prints that the step is skipped and
  marks `concept-kw` as `:skipped`."
  [{previous-status :status
    :as previous-res}
   {:keys [subtitle]
    :as printers}
   app-dir
   verbose
   cmd
   subtitle-msg
   error-msg
   concept-kw]
  (if (and (some? cmd) (= :success previous-status))
    (execute-whateverstatus previous-res
                            printers
                            app-dir
                            verbose
                            cmd
                            subtitle-msg
                            error-msg
                            concept-kw)
    (do (subtitle "Skip:" subtitle-msg) (assoc previous-res concept-kw :skipped))))

(defn status-to-exit-code
  "Prints whether the task titled `message` succeeded or failed, and returns the matching exit code (0 or 1)."
  [{:keys [status]
    :as _previous-res}
   {:keys [title-valid title-error]
    :as _printers}
   message]
  (if (= :success status)
    (do (title-valid message "is successful") build-exit-codes/ok)
    (do (title-error message "has failed") build-exit-codes/general-errors)))
