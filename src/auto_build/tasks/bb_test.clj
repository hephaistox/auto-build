(ns auto-build.tasks.bb-test
  "Runs the tests of a project under babashka, the platform its tasks run on: each `*_test.clj` namespace in its own
  babashka process, several at once.

  A test namespace marked `^:long` is not on the path of a commit: it tries, for real, what the others take for granted,
  git above all. `:long-only?` runs them, apart (REQ-QUA-014)."
  (:require
   [auto-build.os.exit-codes :as build-exit-codes]
   [auto-build.os.parallel   :as parallel]
   [babashka.classpath       :as cp]
   [babashka.fs              :as fs]
   [babashka.process         :as p]
   [clojure.string           :as str]
   [clojure.test             :as t]))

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
  relative to `app-dir`. The long ones are named and not run; with `:long-only?`, they are the only ones run. Returns an
  exit code: 0 when every test passes."
  [{:keys [title errorln normalln uri-str]}
   app-dir
   {:keys [source-dirs test-dirs resource-dirs long-only?]}]
  (title "Tests under babashka")
  (let [srcs (sources app-dir test-dirs)
        text #(get-in srcs [% :text])
        {long-nss true
         short-nss false}
        (group-by (comp long? text) (mapcat #(test-namespaces (fs/path app-dir %)) test-dirs))
        ;; The biggest first, so none is left alone at the end
        asked (sort-by #(- (count (text %))) (if long-only? long-nss short-nss))
        classpath (->> (concat (str/split (cp/get-classpath) (re-pattern fs/path-separator))
                               (map #(fs/path app-dir %)
                                    (concat source-dirs test-dirs resource-dirs)))
                       (map #(str (fs/absolutize %)))
                       distinct
                       (str/join fs/path-separator))
        results
        (parallel/in-parallel (parallel/processors-but-one) #(run-ns app-dir classpath %) asked)
        failed (remove (comp :ok? second) (map vector asked results))]
    (normalln "Tests of" (str/join ", " (map uri-str test-dirs)))
    (when (and (seq long-nss) (not long-only?))
      (normalln "Long tests, run apart by `bb test-long`:" (str/join ", " (sort long-nss))))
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
