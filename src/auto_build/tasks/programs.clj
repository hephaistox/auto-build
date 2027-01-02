(ns auto-build.tasks.programs
  "The programs a task of a project starts and that stay until they are stopped, a server, a database, a browser: each clone has its
  own, on a port nothing else has, and none is left once the command is over.

  [[run!]] runs one in front, until it ends; [[while-running]] runs one behind, as long as a function needs it. Both stop it with all
  it started, when the command finishes, fails or is interrupted. A command killed can do nothing: what it started is written in
  [[records-dir]], outside the clone, which a build empties, and the next command of the same clone stops it."
  (:refer-clojure :exclude [run!])
  (:require
   [auto-build.os.cmd        :as build-cmd]
   [auto-build.os.exit-codes :as build-exit-codes]
   [babashka.fs              :as fs]
   [babashka.process         :as p]
   [clojure.edn              :as edn]
   [clojure.string           :as str])
  (:import (java.io IOException)
           (java.net InetAddress InetSocketAddress ServerSocket Socket)
           (java.nio.file FileAlreadyExistsException)
           (java.util.concurrent TimeUnit TimeoutException)))

(defn records-dir
  "Where the programs started and the ports given are written, for every clone of the user."
  []
  (str (fs/xdg-cache-home "auto-build") "/programs"))

;; ********************************************************************************
;; *** Processes
;; ********************************************************************************

(defn- identity-of
  "What tells the process `handle` from a later one of the same number."
  [^java.lang.ProcessHandle handle]
  {:pid (.pid handle)
   :start (str (.orElse (.startInstant (.info handle)) nil))})

(defn- handle-of
  "The process `known`, as [[identity-of]] gives it; `nil` once it is over."
  [{:keys [pid]
    :as known}]
  (when-let [^java.lang.ProcessHandle handle
             (and pid (.orElse (java.lang.ProcessHandle/of (long pid)) nil))]
    (when (and (.isAlive handle) (= known (identity-of handle))) handle)))

(defn- this-process [] (identity-of (java.lang.ProcessHandle/current)))

(defn- started-by
  "The processes `known` still there, and all those they started. Looking for the latter reads every process of the computer: one
  already found is not looked from, so the one that started the others comes first."
  [known]
  (reduce (fn [found k]
            (if-let [^java.lang.ProcessHandle h (when-not (found k) (handle-of k))]
              (into (conj found k) (map identity-of) (iterator-seq (.iterator (.descendants h))))
              found))
          #{}
          known))

(defn- stop-processes!
  "Stops the processes `known` and those they started, by force the ones still there after `patience-ms`."
  [known patience-ms]
  (let [all (into (set known) (started-by known))
        until (+ (System/currentTimeMillis) patience-ms)]
    (doseq [k all]
      (some-> ^java.lang.ProcessHandle (handle-of k)
              .destroy))
    (doseq [k all
            :let [^java.lang.ProcessHandle h (handle-of k)]
            :when h]
      (try (.get (.onExit h) (max 1 (- until (System/currentTimeMillis))) TimeUnit/MILLISECONDS)
           (catch TimeoutException _ (.destroyForcibly h))))
    ;; what one of them started while it was ending
    (doseq [k (started-by all)]
      (some-> ^java.lang.ProcessHandle (handle-of k)
              .destroyForcibly))))

(def ^:private patience-ms 5000)

;; ********************************************************************************
;; *** What is written of them
;; ********************************************************************************

(defn- read-record [file] (try (edn/read-string (slurp (str file))) (catch Exception _ nil)))

(defn- write-record!
  "Writes `content` in `file`, whole or not at all."
  [file content]
  (let [tmp (str file ".tmp")]
    (spit tmp (pr-str content))
    (fs/move tmp file {:replace-existing true})))

(defn- clone-of [app-dir] (str (fs/canonicalize app-dir)))

(defn stop-left!
  "Stops the programs a command killed left in the clone `app-dir`. Those of another clone, or of a command that still runs, are not
  touched."
  [{:keys [normalln]} app-dir]
  (doseq [file (when (fs/exists? (records-dir)) (sort (fs/glob (records-dir) "*.edn")))
          :let [{:keys [clone starter processes]
                 program :name}
                (read-record file)]
          :when (and (= clone (clone-of app-dir)) (not (handle-of starter)))]
    (when-let [left (seq (started-by processes))]
      (normalln "Stops" program "left here, process" (str/join ", " (sort (map :pid left))))
      (stop-processes! left patience-ms))
    (fs/delete-if-exists file)))

;; ********************************************************************************
;; *** Ports
;; ********************************************************************************

(defn- answers?
  "Does a program listen on `port` of this computer?"
  [port]
  (boolean (some (fn [address]
                   (try (with-open [socket (Socket.)]
                          (.connect socket
                                    (InetSocketAddress. (InetAddress/getByName address) (int port))
                                    300)
                          true)
                        (catch IOException _ false)))
                 ["127.0.0.1" "::1"])))

(defn- free?
  "Can a program listen on `port`? One just stopped does not hold it."
  [port]
  (and (not (answers? port))
       (try (with-open [socket (ServerSocket.)]
              (.setReuseAddress socket true)
              (.bind socket (InetSocketAddress. (int port)))
              true)
            (catch IOException _ false))))

(defn- port-file [port] (str (records-dir) "/port-" port))

(defn- give!
  "Gives `port` to this command, until [[give-back!]]: another one starting at the same time, before any program listens, takes the next.
  Is it given?"
  [port]
  (let [file (port-file port)
        mine (str file "." (random-uuid))]
    (spit mine (pr-str (this-process)))
    (try (loop [again? true]
           (let [given
                 (try (fs/create-link file mine) :given (catch FileAlreadyExistsException _ :held))]
             (cond
               (= :given given) true
               (handle-of (read-record file)) false
               again? (do (fs/delete-if-exists file) (recur false))
               :else false)))
         (finally (fs/delete-if-exists mine)))))

(defn- give-back! [ports] (doseq [port ports] (fs/delete-if-exists (port-file port))))

(defn- take-port!
  "The first port nothing has from `usual` on."
  [usual]
  (or (some #(when (and (free? %) (give! %)) %) (range usual (min 65536 (+ usual 200))))
      (throw (ex-info (str "No free port from " usual " on") {:port usual}))))

(defn- take-ports!
  "The ports of `usual`, `{variable port}`; the one the shell gives to a variable goes before the usual one."
  [usual]
  (reduce-kv (fn [taken variable port]
               (try (assoc taken
                           variable
                           (take-port! (or (some-> (System/getenv variable)
                                                   parse-long)
                                           port)))
                    (catch Exception e (give-back! (vals taken)) (throw e))))
             {}
             usual))

;; ********************************************************************************
;; *** Programs
;; ********************************************************************************

(defn- keep-written!
  "Writes in `file` the processes of the program `root` as they come, until `over?`: those of a parent that is over can't be found from
  it any more."
  [file record root seen over?]
  (doto (Thread. (fn []
                   (loop []
                     (when-not @over?
                       (let [before @seen
                             now (swap! seen into (started-by (cons root before)))]
                         (when (not= before now)
                           (locking over?
                             (when-not @over? (write-record! file (assoc record :processes now))))))
                       (Thread/sleep 200)
                       (recur)))))
    (.setDaemon true)
    (.start)))

(defn- start!
  "Starts `program`, see [[run!]], with the options `process-opts` of `babashka.process`, once what the clone was left is stopped.
  Returns `{:ports :process :stop!}`."
  [{:keys [normalln]
    :as printers}
   app-dir
   {:keys [cmd ports env address]
    program :name}
   process-opts]
  (stop-left! printers app-dir)
  (fs/create-dirs (records-dir))
  (let [given (take-ports! (or ports {}))
        file (str (records-dir) "/" (random-uuid) ".edn")
        over? (atom false)
        seen (atom #{})
        stop! (fn []
                ;; once, by the end of the command or by its interruption: the other waits, the command would be over before
                (locking over?
                  (when-not @over?
                    (reset! over? true)
                    (stop-processes! @seen patience-ms)
                    (fs/delete-if-exists file)
                    (give-back! (vals given)))))
        hook (Thread. ^Runnable stop!)]
    (try (let [cmd (if (fn? cmd) (cmd given) cmd)]
           (doseq [[variable usual] ports
                   :when (not= usual (get given variable))]
             (normalln variable "is" (get given variable) "- the usual port is" usual))
           (when-let [told (cond
                             address (address given)
                             (seq given) (str "http://localhost:" (val (first given))))]
             (normalln "Address of" (str program ":") told))
           (normalln "Execute" (build-cmd/to-str cmd))
           (.addShutdownHook (Runtime/getRuntime) hook)
           (let [process (apply p/process
                                (merge {:dir app-dir
                                        :extra-env (merge env (update-vals given str))}
                                       process-opts)
                                cmd)
                 root (identity-of (.toHandle ^Process (:proc process)))
                 record {:clone (clone-of app-dir)
                         :name program
                         :starter (this-process)
                         :processes #{root}}]
             (swap! seen conj root)
             (write-record! file record)
             (keep-written! file record root seen over?)
             {:ports given
              :process process
              :stop! (fn []
                       (stop!)
                       (try (.removeShutdownHook (Runtime/getRuntime) hook)
                            (catch IllegalStateException _ "interrupted: the hook runs")))}))
         (catch Exception e (stop!) (throw e)))))

(defn run!
  "Runs `program` in front, in `app-dir`, until it ends or the command is interrupted. Returns its exit code. `program` is a map:

  - `:name`, for the messages;
  - `:cmd`, its command, a vector, or a function of the ports given;
  - `:ports`, `{variable usual-port}`, in an array map the first one being the one of its address: each is given free, the usual one or the
    first after it, in this environment variable. The value the shell already has for it replaces the usual one;
  - `:env`, other environment variables;
  - `:address`, a function of the ports given, `{variable port}`, telling where it answers; `http://localhost:<first port>` by default."
  [printers app-dir program]
  (let [{:keys [process stop!]} (start! printers app-dir program {:inherit true})]
    (try (:exit @process) (finally (stop!)))))

(defn- wait-ready
  "Waits until `port` answers, `ready-s` at most, unless the program of `process` ends. Does it answer?"
  [process port ready-s]
  (let [until (+ (System/currentTimeMillis) (* 1000 ready-s))]
    (loop []
      (cond
        (not (p/alive? process)) false
        (answers? port) true
        (< until (System/currentTimeMillis)) false
        :else (do (Thread/sleep 100) (recur))))))

(defn while-running
  "Runs `program`, see [[run!]], behind, calls `f` with the ports given, `{variable port}`, once its first port answers, then stops it.
  Returns what `f` does, an exit code; a failure, without calling `f`, when the program ends or does not answer. Two more keys:

  - `:log`, the file its output is written in, in `app-dir`; with the one of the command by default;
  - `:ready-s`, the seconds it has to answer, 60 by default."
  [{:keys [errorln]
    :as printers}
   app-dir
   {:keys [log ready-s]
    program :name
    :or {ready-s 60}
    :as options}
   f]
  (let [log (some->> log
                     (fs/path app-dir))
        out (if log
              (do (fs/create-dirs (fs/parent log))
                  {:out (fs/file log)
                   :err :out})
              {:out :inherit
               :err :inherit})
        {:keys [ports process stop!]} (start! printers app-dir options out)]
    (try (if (or (empty? ports) (wait-ready process (val (first ports)) ready-s))
           (f ports)
           (do (errorln "No answer from" program (if log (str "- see " log) ""))
               build-exit-codes/general-errors))
         (finally (stop!)))))
