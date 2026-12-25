(ns auto-build.tasks.ship-helpers
  "What the tests of `bb claude-ship` share: a project to deliver, GitHub answering what the test says."
  (:require
   [auto-build.tasks.ship   :as sut]
   [auto-build.test-helpers :as th]
   [babashka.fs             :as fs]
   [cheshire.core           :as json]
   [clojure.string          :as str]))

(defn run-of
  "A run of `workflow` as `gh run list` tells it, not over without `conclusion`."
  [workflow conclusion]
  {:workflowName workflow
   :status (if conclusion "completed" "in_progress")
   :conclusion conclusion
   :url "http://run"
   :createdAt "2026-12-23T10:00:00Z"})

(def green "Every check succeeded." [(run-of sut/validation "success")])

(defn project
  "A repository whose fast tests are the command `bp`, with a branch la, and the work commits `messages`."
  ([messages] (project messages "true"))
  ([messages bp]
   (let [dir (th/git-repo true)]
     (spit (str (fs/path dir "bb.edn"))
           (pr-str {:tasks {'bp (list 'shell bp)
                            'deps-check
                            ;; the marker lets `bp` wait for it, see `ship-test`
                            (list 'do (list 'spit ".git/checked" "") (list 'println "Gap: REQ-A-1"))
                            'try (list 'spit ".git/tried" "")}}))
     (th/git dir "add" "-A")
     (th/git dir "commit" "-q" "-m" "tasks")
     (th/git dir "push" "-q" "origin" "main" "main:la")
     (doseq [[i m] (map-indexed vector messages)]
       (spit (str (fs/path dir (str "f" i ".txt"))) m)
       (th/git dir "add" "-A")
       (th/git dir "commit" "-q" "-m" m))
     dir)))

(defn runs-on-branches
  "The `runs`, once for each remote branch of `dir` on the commit the `gh` command `args` asks for."
  [dir args runs]
  (let [sha (second (drop-while #(not= "--commit" %) args))]
    (for [l (th/git dir "ls-remote" "--heads" "origin")
          :let [[_ head branch] (re-matches #"(\S+)\s+refs/heads/(.+)" l)]
          :when (= sha head)
          run runs]
      (assoc run :headBranch branch))))

(defn run-task
  "Runs `task`, `sut/ship` or `sut/promote`, on `dir` along `path`, GitHub answering the `runs` and recording the other `gh` commands. Returns
  `{:exit :printed :gh}`."
  [task dir path runs & cli-args]
  (let [printed (atom [])
        gh (atom [])
        sh sut/sh]
    (with-redefs [sut/pause-ms 0
                  sut/sh (fn [d & [cmd & args :as all]]
                           (if (= "gh" cmd)
                             (do (when-not (= ["run" "list"] (take 2 args))
                                   (swap! gh conj (vec args)))
                                 {:ok? true
                                  :out (if (= "run" (first args))
                                         (json/generate-string (runs-on-branches d args runs))
                                         "")
                                  :err ""})
                             (apply sh d all)))]
      (binding [*command-line-args* cli-args]
        {:exit (task (th/recording-printers printed) dir path)
         :printed printed
         :gh @gh}))))

(defn ship
  "Delivers `dir` along `path`, see [[run-task]]."
  [dir path runs & cli-args]
  (apply run-task sut/ship dir path runs cli-args))

(defn remote-log
  "The messages of the commits of the remote `branch`, the last first."
  [dir branch]
  (th/git dir "fetch" "-q" "origin")
  (th/git dir "log" "--format=%s" (str "origin/" branch)))

(defn remote-branches
  "The names of the remote branches."
  [dir]
  (set (map #(str/replace % #".*refs/heads/" "") (th/git dir "ls-remote" "--heads" "origin"))))
