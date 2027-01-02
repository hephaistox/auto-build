(ns auto-build.tasks.repl
  (:require
   [auto-build.os.cli-opts      :as build-cli-opts]
   [auto-build.os.cmd           :as build-cmd]
   [auto-build.os.exit-codes    :refer [ok]]
   [auto-build.project.chantier :as build-chantier]
   [babashka.fs                 :as fs]
   [babashka.process            :as p]
   [clojure.string              :as str]))

;; ********************************************************************************
;; *** Task setup
;; ********************************************************************************

(def detailed-message
  ["Merge the content below to `.clojure/deps.edn` to create a repl adapter to your IDE"
   " {:aliases"
   "  {;; Launch a CIDER-friendly nREPL"
   "   :repl"
   "     {:extra-deps {cider/cider-nrepl{:mvn/version \"0.55.7\"},"
   "                   nrepl/nrepl {:mvn/version \"1.1.1\"},"
   "                   refactor-nrepl/refactor-nrepl #:mvn{:version \"3.10.0\"}},"
   "      :main-opts"
   "        [\"-m\" \"nrepl.cmdline\" \"--middleware\""
   "         \"[cider.nrepl/cider-middleware,refactor-nrepl.middleware/wrap-refactor]\"]}}}"])

(defn print-detailed-message
  "Prints the `:repl` alias to add to `~/.clojure/deps.edn`."
  []
  (doseq [x detailed-message] (println x)))

(def cli-opts
  (-> [["-e" "--example" "Deps.edn example."]]
      (concat build-cli-opts/help-options build-cli-opts/verbose-options)
      build-cli-opts/parse-cli-args))

(def verbose (get-in cli-opts [:options :verbose]))

;; ********************************************************************************
;; *** Task code
;; ********************************************************************************

(defn- mark
  "The option of the JVM telling which clone a REPL is for, before the process that started it."
  [app-dir]
  (str "-J-Dauto-build.repl=" (fs/canonicalize app-dir) "|"))

(defn repl-cmd
  "The command starting a clojure nREPL with the `repl-aliases` and the user alias `:repl`, for the process `pid`. Without a port,
  nREPL takes a free one, and writes it in `.nrepl-port`."
  [app-dir repl-aliases pid]
  (let [[clojure & args] (build-chantier/clojure-cmd
                          app-dir
                          ["clojure" (str "-M" (str/join "" repl-aliases) ":repl")])]
    (into [clojure (str (mark app-dir) pid)] args)))

(defn- started-by
  "The number of the process that started the REPL of `app-dir` these `arguments` are of, `nil` for anything else."
  [app-dir arguments]
  (let [marked (subs (mark app-dir) 2)]
    (some #(when (str/starts-with? % marked) (subs % (count marked))) arguments)))

(defn left?
  "Is a process of these `arguments` a REPL of `app-dir` whose command is over? Its `parent`, `{:pid :arguments}`, is no longer the
  process that started it. One that a REPL starts has for an instant the arguments of the REPL: it is no REPL."
  [app-dir arguments parent]
  (let [starter (started-by app-dir arguments)]
    (boolean (and starter
                  (not= starter (str (:pid parent)))
                  (not (started-by app-dir (:arguments parent)))))))

(defn- arguments-of [^java.lang.ProcessHandle handle] (.orElse (.arguments (.info handle)) nil))

(defn stop-left!
  "Stops the REPLs of `app-dir` that a command killed left, and no other: once over, each has removed its `.nrepl-port`."
  [{:keys [normalln]} app-dir]
  (doseq [^java.lang.ProcessHandle h (iterator-seq (.iterator
                                                    (java.lang.ProcessHandle/allProcesses)))
          :let [parent (.orElse (.parent h) nil)]
          :when (left? app-dir
                       (arguments-of h)
                       (when parent
                         {:pid (.pid ^java.lang.ProcessHandle parent)
                          :arguments (arguments-of parent)}))]
    (normalln "Stops the REPL left here, process" (.pid h))
    (.destroy h)
    (try (.get (.onExit h) 5 java.util.concurrent.TimeUnit/SECONDS)
         (catch java.util.concurrent.TimeoutException _ (.destroyForcibly h)))))

(defn repl*
  "Starts a clojure nREPL, see [[repl-cmd]], once those left here are stopped. Returns its exit code."
  [{:keys [normalln]
    :as printers}
   app-dir
   repl-aliases]
  (stop-left! printers app-dir)
  (let [cmd (repl-cmd app-dir repl-aliases (.pid (java.lang.ProcessHandle/current)))]
    (normalln "Execute" (build-cmd/to-str cmd))
    (-> (apply p/shell
               {:continue true
                :dir app-dir}
               cmd)
        :exit)))

(defn repl
  "Task starting a clojure nREPL on a free port; with `-e`, prints the `:repl` alias it needs instead. A port given by the project
  is not used. Returns an exit code."
  [{:keys [title]
    :as printers}
   app-dir
   current-task
   repl-aliases
   &
   _port]
  (if-let [exit-code (build-cli-opts/enter cli-opts current-task)]
    exit-code
    (if (get-in cli-opts [:options :example])
      (do (print-detailed-message) ok)
      (let [title-msg (str "Start clj repl - alias " repl-aliases)]
        (title title-msg)
        (repl* printers app-dir repl-aliases)))))
