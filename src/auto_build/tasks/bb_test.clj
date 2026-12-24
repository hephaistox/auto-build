(ns auto-build.tasks.bb-test
  "Runs the tests of a project under babashka, the platform its tasks run on: each `*_test.clj` namespace in its own
  babashka process, several at once.

  A test namespace marked `^:long` is run only when something it is made of changed since the last commit validated on
  main: its own file, those it depends on, the test resources and [[shared-files]]. A weekly run does them all."
  (:require
   [auto-build.os.exit-codes :as build-exit-codes]
   [babashka.classpath       :as cp]
   [babashka.fs              :as fs]
   [babashka.process         :as p]
   [clojure.string           :as str]
   [clojure.test             :as t]))

(def shared-files
  "What every test depends on: the dependencies and the versions of the tools."
  #{"bb.edn" "deps.edn" ".github/tool-versions.env"})

(defn file->ns
  "The namespace of the clj file at `path`, relative to its source directory."
  [path]
  (-> (str path)
      (str/replace #"\.clj$" "")
      (str/replace fs/file-separator ".")
      (str/replace "_" "-")
      symbol))

(defn test-namespaces
  "The namespaces of the `*_test.clj` files under `dir`, sorted."
  [dir]
  (->> (fs/glob dir "**_test.clj")
       (map #(file->ns (fs/relativize dir %)))
       sort))

(defn sources
  "The clj files of `dirs`, relative to `app-dir`: `{namespace {:file :text}}`."
  [app-dir dirs]
  (into {}
        (for [dir dirs
              :let [root (fs/path app-dir dir)]
              file (when (fs/exists? root) (fs/glob root "**.clj"))]
          [(file->ns (fs/relativize root file))
           {:file (str (fs/relativize app-dir file))
            :text (slurp (str file))}])))

(defn long?
  "Is the namespace of source `text` marked `^:long`?"
  [text]
  (boolean (re-find #"(?m)^\(ns\s+\^:long\s" text)))

(defn files-of
  "The files the namespace `ns-sym` is made of: its own, and those of each namespace of `srcs` named in it, a call by its
  full name included, step by step."
  [srcs ns-sym]
  (loop [[n & more] [ns-sym]
         seen #{}]
    (cond
      (nil? n) (set (map #(get-in srcs [% :file]) seen))
      (seen n) (recur more seen)
      :else (recur (into (vec more)
                         (comp (map symbol) (filter srcs))
                         (re-seq #"[a-zA-Z][\w.\-]*" (get-in srcs [n :text])))
                   (conj seen n)))))

(defn- output
  "What `args` prints in `dir`, `nil` if it fails."
  [dir & args]
  (try (let [{:keys [exit out]} (apply p/shell
                                       {:dir (str dir)
                                        :out :string
                                        :err :string
                                        :continue true}
                                       args)]
         (when (zero? exit) (str/trim out)))
       (catch java.io.IOException _ nil)))

(defn validated-commit
  "The last commit of main « Commit validation » succeeded on, `nil` when GitHub does not tell."
  [dir]
  (not-empty (output dir
                     "gh"
                     "run" "list"
                     "--workflow" "commit_validation.yml"
                     "--branch" "main"
                     "--status" "success"
                     "--limit" "1"
                     "--json" "headSha"
                     "-q" ".[0].headSha")))

(defn changed-files
  "The files of `dir` that differ from the last validated commit, those not committed yet included; `nil` when it can't be
  known."
  [dir]
  (when-let [commit (validated-commit dir)]
    (let [changed (output dir "git" "diff" "--name-only" "--no-renames" "--relative" commit)
          untracked (output dir "git" "ls-files" "--others" "--exclude-standard")]
      (when (and changed untracked)
        (set (remove str/blank? (mapcat str/split-lines [changed untracked])))))))

(defn unchanged?
  "Is nothing `ns-sym` depends on in `changed`? Never when `changed` is unknown."
  [srcs resource-dirs changed ns-sym]
  (and (some? changed)
       (not-any? (into shared-files (files-of srcs ns-sym)) changed)
       (not-any? (fn [file] (some #(str/starts-with? file (str % "/")) resource-dirs)) changed)))

(defn- in-parallel
  "`f` on each of `coll`, `n` at once, in the order of `coll`."
  [n f coll]
  (let [todo (atom (seq coll))
        done (atom {})]
    (->> #(future (loop []
                    (let [[[x]] (swap-vals! todo next)]
                      (when x (swap! done assoc x (f x)) (recur)))))
         (repeatedly n)
         doall
         (run! deref))
    (map @done coll)))

(defn- run-ns
  "Runs the tests of `ns-sym` in a babashka process: `{:ok? :tests :assertions :out}`."
  [app-dir classpath ns-sym]
  (let [{:keys [exit out]} (p/shell {:dir (str app-dir)
                                     :out :string
                                     :err :out
                                     :continue true}
                                    "bb"
                                    "-cp"
                                    classpath
                                    "-m"
                                    "auto-build.tasks.bb-test"
                                    ns-sym)
        [_ tests assertions] (re-find #"Ran (\d+) tests? containing (\d+) assertions?" out)]
    {:ok? (and (zero? exit) (some? tests))
     :tests (parse-long (or tests "0"))
     :assertions (parse-long (or assertions "0"))
     :out out}))

(defn -main
  "Runs the tests of the namespace named `ns-name`, in this process, and exits with 1 when one fails."
  [ns-name]
  (let [ns-sym (symbol ns-name)]
    (require ns-sym)
    (let [{:keys [fail error]} (t/run-tests ns-sym)]
      (System/exit
       (if (zero? (+ fail error)) build-exit-codes/ok build-exit-codes/general-errors)))))

(defn bb-test
  "Runs under babashka the tests of the `*_test.clj` files in `test-dirs`, with `resource-dirs` on the classpath, all
  relative to `app-dir`. The long ones none of whose `source-dirs` and test files changed are named and not run; with
  `:long-only?`, only the long ones are run, all of them. Returns an exit code: 0 when every test passes."
  [{:keys [title errorln normalln uri-str]}
   app-dir
   {:keys [source-dirs test-dirs resource-dirs long-only?]}]
  (title "Tests under babashka")
  (let [srcs (sources app-dir (concat source-dirs test-dirs))
        nss (mapcat #(test-namespaces (fs/path app-dir %)) test-dirs)
        long-nss (filter #(long? (get-in srcs [% :text])) nss)
        changed (when-not long-only? (changed-files app-dir))
        skipped
        (if long-only? #{} (set (filter #(unchanged? srcs resource-dirs changed %) long-nss)))
        asked (->> (if long-only? long-nss (remove skipped nss))
                   ;; The biggest first, so none is left alone at the end
                   (sort-by #(- (count (get-in srcs [% :text])))))
        classpath (->> (concat (str/split (cp/get-classpath) (re-pattern fs/path-separator))
                               (map #(fs/path app-dir %)
                                    (concat source-dirs test-dirs resource-dirs)))
                       (map #(str (fs/absolutize %)))
                       distinct
                       (str/join fs/path-separator))
        ;; One processor is left to the rest of the computer
        at-once (max 1 (dec (.availableProcessors (Runtime/getRuntime))))
        results (in-parallel at-once #(run-ns app-dir classpath %) asked)
        failed (remove (comp :ok? second) (map vector asked results))]
    (normalln "Tests of" (str/join ", " (map uri-str test-dirs)))
    (when (seq skipped)
      (normalln "Not run, nothing they depend on changed since the last validated commit:"
                (str/join ", " (sort skipped))))
    (doseq [[ns-sym {:keys [out]}] failed]
      (errorln "Failed:" ns-sym)
      (normalln out))
    (if (seq failed)
      build-exit-codes/general-errors
      (do (normalln (reduce + (map :tests results))
                    "tests,"
                    (reduce + (map :assertions results))
                    "assertions passed")
          build-exit-codes/ok))))
