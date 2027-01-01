(ns auto-build.tasks.ship-helpers
  "What the tests of `bb la` and `bb prod` share. What they decide is tested on [[told]] answers of git and GitHub, no
  process being started; that git does what they ask, once for each path, on a real [[project]]."
  (:require
   [auto-build.tasks.ship           :as sut]
   [auto-build.tasks.spec-agreement :as spec-agreement]
   [auto-build.test-helpers         :as th]
   [babashka.fs                     :as fs]
   [cheshire.core                   :as json]
   [clojure.string                  :as str]))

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
                            ;; the marker lets `bp` wait for it, see `delivery-test`
                            (list 'do (list 'spit ".git/checked" "") (list 'println "Gap: REQ-A-1"))
                            'local (list 'spit ".git/tried" "")}}))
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

(defn commit-on-remote!
  "A commit of another developer, adding the file `message`, on the remote `branch` of `dir`, which does not know it
  yet."
  [dir branch message]
  (let [remote (th/remote-of dir)
        out #(first (apply th/git remote %&))]
    (th/git remote "read-tree" branch)
    (th/git remote
            "update-index" "--add"
            "--cacheinfo" (str "100644," (out "rev-parse" (str branch ":README.md")) "," message))
    (th/git remote
            "update-ref"
            (str "refs/heads/" branch)
            (out "-c" "user.name=o"
                 "-c" "user.email=o@x"
                 "commit-tree" (out "write-tree")
                 "-p" branch
                 "-m" message))))

(def facts
  "A work of one commit on main, the remote not having moved: what git and the project say of it in [[told]]."
  {:current "main"
   :changes ""
   ;; what git status says once the pins are moved, `:changes` when absent
   :changes-after nil
   :refs {"HEAD" "aaaaaaa1"
          "origin/main" "bbbbbbb1"
          "origin/la" "bbbbbbb1"}
   :commits ["aaaaaaa1"]
   ;; the pairs git merge-base --is-ancestor denies
   :not-ancestors #{}
   ;; the pushes GitHub refuses, by their last word
   :refused #{}
   :diff ""
   :tags []
   ;; the branches `ship/` on GitHub once the work is delivered, `{branch sha}`
   :proposals {}
   ;; the address of la, the commits it says it runs, one answer after the other, `nil` when off, and the code of its health
   :la-url "https://app-01234567-89ab-cdef-0123-456789abcdef.cleverapps.io"
   :la-runs [nil]
   :la-health "200"
   ;; what `clever` answers, `:missing` when there is none
   :clever {:ok? true
            :out ""
            :err ""}
   ;; what `bb bp` and `bb deps-check` answer
   :bp? true
   ;; are the specs agreed?
   :agreed? true
   :deps-check {:ok? true
                :out ""
                :err ""}})

(defn- git-answer
  "What git answers to `args` along `facts`. A question it does not know fails the test, rather than being supposed
  answered."
  [{:keys [current changes refs commits not-ancestors refused diff tags proposals]} [cmd & args]]
  (let [ok (fn [out]
             {:ok? true
              :out out
              :err ""})]
    (case cmd
      "status" (ok changes)
      "branch" (ok (if (= ["--show-current"] args) current ""))
      "rev-parse" (if-let [sha (refs (last args))]
                    (ok sha)
                    {:ok? false
                     :out ""
                     :err "unknown revision"})
      "rev-list" (ok (str/join "\n" commits))
      "merge-base" (assoc (ok "") :ok? (not (contains? not-ancestors (vec (rest args)))))
      "for-each-ref" (ok (str/join "\n" (for [[branch sha] proposals] (str sha " " branch))))
      "log" (ok (if (= "-p" (first args)) diff "M"))
      "tag" (ok (if (= "-l" (first args)) (str/join "\n" (filter #{(second args)} tags)) ""))
      "push" (if (refused (last args))
               {:ok? false
                :out ""
                :err "not allowed here"}
               (ok ""))
      ("add" "commit" "fetch" "merge" "rebase" "reset" "switch") (ok "")
      (throw (ex-info "A git command the test does not know" {:args (cons cmd args)})))))

(defn told
  "Runs `task`, `sut/ship` or `sut/promote`, along `path`, git and the project answering the `facts` and GitHub the
  `runs`, on every branch; no process is started. Returns `{:exit :printed :asked}`, the last one the commands, but the
  readings of the runs."
  [task path facts runs & cli-args]
  (let [printed (atom [])
        asked (atom [])
        statuses (atom 0)
        la-runs (atom (:la-runs facts))
        branches ["main" "la" "ship/m" (str "ship/" (:current facts))]]
    (with-redefs [sut/pause-ms 0
                  spec-agreement/check (fn [& _] (if (:agreed? facts) 0 1))
                  sut/run-bb (fn [_ & args] (swap! asked conj (into ["bb"] args)) (:bp? facts))
                  sut/sh
                  (fn [_ & args]
                    (let [[cmd & args] (remove map? args)
                          runs? (= ["gh" "run" "list"] (into [cmd] (take 2 args)))]
                      (when-not runs? (swap! asked conj (into [cmd] args)))
                      (case cmd
                        "git" (git-answer (cond-> facts
                                            (and (= "status" (first args))
                                                 (:changes-after facts)
                                                 (< 1 (swap! statuses inc)))
                                            (assoc :changes (:changes-after facts)))
                                          args)
                        "bb" (:deps-check facts)
                        "curl" {:ok? true
                                :out (if (str/ends-with? (last args) "/health")
                                       (str "ok\n" (:la-health facts))
                                       (let [[commit & more] @la-runs]
                                         (when more (reset! la-runs more))
                                         (if commit
                                           (str (json/generate-string {:commit commit}) "\n200")
                                           "<p>Not found</p>\n404")))
                                :err ""}
                        "clever" (if (= :missing (:clever facts))
                                   (throw (java.io.IOException. "no clever"))
                                   (:clever facts))
                        "gh" {:ok? true
                              :out (if runs?
                                     (json/generate-string
                                      (for [r runs b (distinct branches)] (assoc r :headBranch b)))
                                     (if (= ["variable" "get"] (take 2 args)) (:la-url facts) ""))
                              :err ""})))]
      (binding [*command-line-args* cli-args]
        {:exit (task (th/recording-printers printed) (:dir facts ".") path)
         :printed printed
         :asked @asked}))))

(defn pushes
  "What was pushed among the commands `asked`: the last word of each, `branch` for a deletion, `<sha>:<ref>` else."
  [asked]
  (map last (filter #(= ["git" "push"] (take 2 %)) asked)))
