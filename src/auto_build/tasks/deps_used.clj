(ns auto-build.tasks.deps-used
  "Fails when a dependency the project delivers (`:deps` of its `deps.edn`) is not used by its code: none of the
  namespaces it provides is named in the project sources (socle:REQ-CHD-003, socle:REQ-LIV-003, socle:REQ-DPT-003).
  A dependency providing no Clojure namespace (a Java library) can't be judged this way: it is told, not failed on."
  (:require
   [auto-build.os.exit-codes :as build-exit-codes]
   [babashka.fs              :as fs]
   [babashka.process         :as p]
   [clojure.edn              :as edn]
   [clojure.string           :as str]))

(defn path->ns
  "The namespace of the Clojure source at relative `path` (`a/b_c.cljc` gives `a.b-c`), `nil` for another file."
  [path]
  (when-let [[_ base] (re-matches #"(.+)\.clj[cs]?" (str/replace path "\\" "/"))]
    (-> base
        (str/replace "/" ".")
        (str/replace "_" "-"))))

(defn provided-namespaces
  "The namespaces the jars and directories of `paths` provide."
  [paths]
  (set (for [path paths
             rel (if (and (fs/regular-file? path) (str/ends-with? (str path) ".jar"))
                   (with-open [jar (java.util.jar.JarFile. (str path))]
                     (doall (map #(.getName ^java.util.jar.JarEntry %)
                                 (enumeration-seq (.entries jar)))))
                   (when (fs/directory? path)
                     (map #(str (fs/relativize path %)) (fs/glob path "**.{clj,cljc,cljs}"))))
             :let [n (path->ns rel)]
             :when n]
         n)))

(defn named-in?
  "Is one of `namespaces` named in `text`, as a whole symbol?"
  [namespaces text]
  (some #(re-find (re-pattern
                   (str "(?<![\\w.\\-])" (java.util.regex.Pattern/quote %) "(?![\\w.\\-])"))
                  text)
        namespaces))

(defn unused
  "The libs of `declared` (`{lib paths}`) none of whose namespaces is named in `sources-text`: `{:unused [...]
  :unknown [...]}`, `:unknown` for those providing no namespace."
  [declared sources-text]
  (reduce (fn [res [lib paths]]
            (let [nss (provided-namespaces paths)]
              (cond
                (empty? nss) (update res :unknown conj lib)
                (named-in? nss sources-text) res
                :else (update res :unused conj lib))))
          {:unused []
           :unknown []}
          (sort-by (comp str key) declared)))

(defn deps-used
  "Checks every dependency of the `:deps` of `app-dir` provides a namespace named in its sources (`src-dirs`).
  Returns an exit code."
  [{:keys [title errorln normalln uri-str]} app-dir src-dirs]
  (title "Dependencies delivered and used")
  (let [declared (-> (fs/path app-dir "deps.edn")
                     str
                     slurp
                     edn/read-string
                     :deps
                     keys
                     set)
        listed (edn/read-string (:out (p/shell {:dir (str app-dir)
                                                :out :string}
                                               "clojure -X:deps list :format :edn")))
        sources (->> src-dirs
                     (map #(fs/path app-dir %))
                     (filter fs/exists?)
                     (mapcat #(fs/glob % "**.{clj,cljc,cljs,edn}"))
                     (map (comp slurp str))
                     (str/join "\n"))
        {:keys [unused unknown]} (unused (select-keys (update-vals listed :paths) declared)
                                         sources)]
    (normalln (count declared) "delivered dependencies")
    (doseq [lib unknown]
      (normalln "No Clojure namespace in" (uri-str lib) "- its use is not checked"))
    (doseq [lib unused] (errorln (uri-str lib) "is delivered but none of its namespaces is used"))
    (if (seq unused) build-exit-codes/general-errors build-exit-codes/ok)))
