(ns auto-build.tasks.programs-test
  "The programs a task starts, real ones: a server of babashka, and commands interrupted by a signal."
  (:require
   [auto-build.tasks.programs :as sut]
   [auto-build.test-helpers   :as th]
   [babashka.fs               :as fs]
   [babashka.process          :as p]
   [clojure.string            :as str]
   [clojure.test              :refer [deftest is testing]])
  (:import (java.net InetAddress ServerSocket)))

(def ^:private server
  "A server on the port of `PORT`, that started `sleep`, and lets it live when it is stopped."
  ["bash"
   "-c"
   "sleep 300 & echo $! > child; exec bb -e '(with-open [s (java.net.ServerSocket. (parse-long (System/getenv \"PORT\")))] (spit \"port\" (System/getenv \"PORT\")) (while true (.close (.accept s))))'"])

(defn- usual-port
  "A port free now, that nothing else is likely to take: not one of those the system gives."
  []
  (+ 20000 (rand-int 10000)))

(defn- wait-for
  "What `f` gives once it is true, 10 s at most."
  [f]
  (loop [n 0] (or (f) (when (< n 200) (Thread/sleep 50) (recur (inc n))))))

(defn- written
  [dir file]
  (wait-for #(not-empty (str/trim (str (try (slurp (str (fs/path dir file)))
                                            (catch Exception _ nil)))))))

(defn- running?
  [pid]
  (let [h (.orElse (java.lang.ProcessHandle/of (parse-long pid)) nil)]
    (boolean (and h (.isAlive h)))))

(defn- over? [pid] (boolean (wait-for #(not (running? pid)))))

(defn- with-records
  "Calls `f` with the directory of its own records."
  [f]
  (let [cache (th/temp-dir)]
    (with-redefs [sut/records-dir (constantly (str cache "/auto-build/programs"))] (f cache))))

(defn- records [cache] (map fs/file-name (fs/glob cache "**" {:hidden true})))

(defn- command
  "Another command, a real babashka, running [[server]] in `dir` on the usual `port`."
  [cache dir port]
  (p/process {:extra-env {"XDG_CACHE_HOME" cache}
              ;; not read by this test: what is left of a command killed would hold it
              :out (fs/file dir "command.log")
              :err :out}
             "bb"
             "-cp" "src"
             "-e" (pr-str `(do (require 'auto-build.tasks.programs 'auto-build.echo)
                               (System/exit ((resolve 'auto-build.tasks.programs/run!)
                                             @(resolve 'auto-build.echo/level1-header)
                                             ~dir
                                             {:name "site"
                                              :ports {"PORT" ~port}
                                              :cmd ~server}))))))

(deftest port-test
  (with-records
   (fn [cache]
     (let [dir (th/temp-dir)
           port (usual-port)
           printed (atom [])
           run (fn []
                 (sut/run! (th/recording-printers printed)
                           dir
                           {:name "site"
                            :ports {"PORT" port}
                            :cmd ["bash" "-c" "echo $PORT > port; exit 3"]}))]
       (testing
         "REQ-DEV-019 the usual port when it is free, its address told, the exit code of the program"
         (is (= 3 (run)))
         (is (= (str port) (written dir "port")))
         (is (th/printed? printed :normalln (str "http://localhost:" port)))
         (is (= ["auto-build" "programs"] (sort (records cache))) "nothing is left written"))
       (testing
         "REQ-DEV-019 the first one free after it, when a program listens, on this computer only too"
         (with-open [_ (ServerSocket. port 1 (InetAddress/getByName "127.0.0.1"))]
           (run)
           (is (= (str (inc port)) (written dir "port")))
           (is (th/printed? printed :normalln (str "PORT is " (inc port))))))
       (testing
         "REQ-DEV-019 two programs starting at the same time have each their port, before they listen"
         (let [both (atom [])
               program (fn [f]
                         #(sut/while-running (th/recording-printers printed)
                                             dir
                                             {:name "a"
                                              :ports {"PORT" port}
                                              :cmd server}
                                             f))]
           ((program (fn [a] ((program (fn [b] (reset! both [(get a "PORT") (get b "PORT")]) 0))))))
           (is (= [port (inc port)] @both))))
       (testing "REQ-DEV-019 a command, its address and its environment can depend on the port"
         (sut/run! (th/recording-printers printed)
                   dir
                   {:name "db"
                    :ports {"PORT" port}
                    :env {"WHO" "me"}
                    :address #(str "mysql://localhost:" (get % "PORT"))
                    :cmd
                    (fn [ports] ["bash" "-c" (str "echo $WHO " (get ports "PORT") " > said")])})
         (is (= (str "me " port) (written dir "said")))
         (is (th/printed? printed :normalln (str "mysql://localhost:" port))))))))

(deftest while-running-test
  (with-records
   (fn [cache]
     (let [dir (th/temp-dir)
           port (usual-port)
           program {:name "site"
                    :ports {"PORT" port}
                    :cmd server
                    :log "target/site.log"}]
       (testing "REQ-DEV-019 the program answers, then is stopped with what it started"
         (is (= 7
                (sut/while-running (th/recording-printers (atom []))
                                   dir
                                   program
                                   (fn [ports]
                                     (.close (java.net.Socket. "localhost"
                                                               (int (get ports "PORT"))))
                                     (is (running? (written dir "child")))
                                     7))))
         (is (over? (written dir "child")))
         (is (fs/exists? (fs/path dir "target/site.log"))))
       (testing "REQ-DEV-019 stopped when what needs it fails"
         (fs/delete (fs/path dir "child"))
         (is (thrown? Exception
                      (sut/while-running (th/recording-printers (atom []))
                                         dir
                                         program
                                         (fn [_] (written dir "child") (throw (ex-info "no" {}))))))
         (is (over? (written dir "child"))))
       (testing "REQ-DEV-019 a program that ends before it answers is a failure"
         (is (= 1
                (sut/while-running (th/recording-printers (atom []))
                                   dir
                                   (assoc program :cmd ["false"])
                                   (fn [_] (is false "not called") 0)))))
       (is (empty? (filter #(str/includes? % ".edn") (records cache))))))))

(defn- interruptible?
  "Does `SIGINT` stop a program here? A shell has those it starts behind (`&`) ignore it."
  []
  (str/blank? (:out (p/shell {:out :string
                              :err :string
                              :continue true}
                             "bash"
                             "-c"
                             "kill -INT $$; echo ignored"))))

(deftest interrupted-test
  (let [port (usual-port)
        runs (doall (for [[n signal] (map-indexed vector
                                                  (cond->> ["TERM" "HUP" "KILL"]
                                                    (interruptible?) (cons "INT")))]
                      (let [cache (th/temp-dir)
                            dir (th/temp-dir)]
                        {:signal signal
                         :cache cache
                         :dir dir
                         :port (+ port (* 300 n))
                         :command (command cache dir (+ port (* 300 n)))})))]
    (doseq [{:keys [dir]} runs] (is (written dir "port")))
    ;; what it started is written within some tenths of a second
    (Thread/sleep 600)
    (doseq [{:keys [signal command]} runs]
      (p/shell "kill" (str "-" signal) (.pid ^Process (:proc command))))
    (testing "REQ-DEV-019 a command interrupted leaves nothing"
      (doseq [{:keys [signal dir cache command]} (butlast runs)]
        (is (over? (written dir "child")) signal)
        (is (over? (str (.pid ^Process (:proc command)))) signal)
        (is (empty? (filter #(re-find #"edn|port" %) (records cache))) signal)))
    (testing
      "REQ-DEV-019 a command killed leaves its program to the next one of the same clone only"
      (let [{:keys [dir cache port command]} (last runs)
            child (written dir "child")
            printed (atom [])
            stop (fn [d] (sut/stop-left! (th/recording-printers printed) d))]
        (is (over? (str (.pid ^Process (:proc command)))))
        (is (running? child))
        (with-redefs [sut/records-dir (constantly (str cache "/auto-build/programs"))]
          (stop (th/temp-dir))
          (is (running? child) "another clone")
          (is (= 0
                 (sut/run! (th/recording-printers printed)
                           dir
                           {:name "site"
                            :ports {"PORT" port}
                            :cmd ["bash" "-c" "echo $PORT > again"]})))
          (is (over? child))
          (is (= (str port) (written dir "again")) "its port is free again")
          (is (th/printed? printed :normalln "Stops site left here")))))))

(deftest in-use-test
  (testing "REQ-DEV-019 the program of a command that still runs is not stopped"
    (let [cache (th/temp-dir)
          dir (th/temp-dir)
          command (command cache dir (usual-port))]
      (is (written dir "port"))
      (with-redefs [sut/records-dir (constantly (str cache "/auto-build/programs"))]
        (sut/stop-left! (th/recording-printers (atom [])) dir))
      (is (running? (written dir "child")))
      (p/destroy-tree command)
      (p/shell {:continue true} "kill" (written dir "child")))))
