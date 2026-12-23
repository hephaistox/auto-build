(ns auto-build.tasks.vulns
  "Fails when a dependency of a project has a published vulnerability of critical or high severity.

  - Clojure: every Maven dependency, transitive, of the project (`:deps` of its `deps.edn`: what it delivers), of each
    of its aliases and of its bb tooling (`bb.edn`), looked up in OSV.dev, which gathers the GitHub, NVD and ecosystem
    advisories; public, no token needed. A git dependency is looked up by its commit. A critical or high vulnerability in what the project delivers fails; one in a
    tool, never delivered, is told as a warning. An advisory without a severity counts as high.
  - Tools of the chain, at the version the project fixes (`auto-build.tasks.tool-versions`): those OSV.dev knows by the
    tag of their GitHub repository are looked up as tools, the others are named as not covered. The npm packages of
    specy, when its commit is fixed, are read by `npm audit`, as tools. The GitHub actions are
    left to the alerts of Dependabot.
  - npm: `npm audit` over the packages of `package-lock.json`, when there is one, with the same rule: a critical or high
    vulnerability in a delivered package fails, one in a development package (`devDependencies`) is told as a warning.

  An advisory accepted after review goes in `vulns-ignore.edn`, `{\"GHSA-...\" \"its reason\"}`: it is then told, not
  failed on. A refused or failed request is tried again, 5 times in all, 5 s more apart each time."
  (:require
   [auto-build.os.exit-codes       :as build-exit-codes]
   [auto-build.tasks.tool-versions :as tool-versions]
   [babashka.fs                    :as fs]
   [babashka.process               :as p]
   [cheshire.core                  :as json]
   [clojure.edn                    :as edn]
   [clojure.string                 :as str]))

(def blocking-severities #{"CRITICAL" "HIGH"})

(defn severity
  "The severity of an OSV advisory: its `database_specific.severity` (GitHub advisories), upper case; `\"HIGH\"` when it
  has none, so an advisory not rated is not let through."
  [advisory]
  (or (some-> (get-in advisory ["database_specific" "severity"])
              str/upper-case
              (str/replace "MODERATE" "MEDIUM"))
      "HIGH"))

(defn blocking? [advisory] (contains? blocking-severities (severity advisory)))

(defn listed-deps
  "The `[\"group:artifact\" version]` of the Maven dependencies of `clojure -X:deps list` output `edn-text`, and the
  `[name commit]` of the git ones; local dependencies left out."
  [edn-text]
  (->> (edn/read-string edn-text)
       (keep (fn [[lib {:keys [mvn/version git/sha]}]]
               (cond
                 version [(str (or (namespace lib) (name lib)) ":" (name lib)) version]
                 sha [(str lib) sha])))
       set))

(defn- deps-list
  "The Maven and git dependencies `clojure -X:deps list` resolves in `dir`, with `aliases`."
  [dir aliases]
  (listed-deps (:out (p/shell {:dir (str dir)
                               :out :string}
                              (str "clojure -X:deps list"
                                   (when (seq aliases)
                                     (str " :aliases '" (pr-str (vec aliases)) "'"))
                                   " :format :edn")))))

(defn- bb-deps
  "The Maven and git dependencies of the bb tooling of `app-dir`, resolved in a directory of their own."
  [app-dir]
  (let [{:keys [exit out]} (p/shell {:dir (str app-dir)
                                     :out :string
                                     :err :string
                                     :continue true}
                                    "bb print-deps --format deps")
        dir (fs/create-temp-dir)]
    (if (zero? exit) (do (spit (str (fs/path dir "deps.edn")) out) (deps-list dir nil)) #{})))

(def tool-repositories
  "The GitHub repository of each tool of the chain OSV.dev knows by its tags, with what precedes the version in them."
  {:babashka ["babashka/babashka" "v"]
   :clj-kondo ["clj-kondo/clj-kondo" "v"]
   :zprint ["kkinnear/zprint" ""]
   :fd ["sharkdp/fd" "v"]
   :node ["nodejs/node" "v"]
   :imagemagick ["ImageMagick/ImageMagick" ""]
   :inter ["rsms/inter" "v"]
   :shellcheck ["koalaman/shellcheck" "v"]})

(defn chain-tools
  "The tools of the chain whose `occurrences` (`{:tool :version}`) are written in a project, split into `:covered`, as
  the dependencies OSV.dev is asked for, and `:not-covered`, `[tool-name version]` each."
  [occurrences]
  (reduce
   (fn [res {:keys [tool version]}]
     (let [[repo prefix] (tool-repositories tool)]
       (cond
         repo (update res :covered conj [(str "https://github.com/" repo) (str prefix version)])
         (= :specy tool) (update res :covered conj ["specy" version])
         :else (update res
                       :not-covered
                       conj
                       [(some #(when (= tool (:tool %)) (:name %)) tool-versions/tools) version]))))
   {:covered #{}
    :not-covered (sorted-set)}
   occurrences))

(defn clojure-deps
  "`{:delivered #{...} :tools #{...}}`: the Maven and git dependencies the project delivers, and those of its aliases and of
  its bb tooling that it does not."
  [app-dir]
  (let [aliases (some-> (fs/path app-dir "deps.edn")
                        str
                        slurp
                        edn/read-string
                        :aliases
                        keys)
        delivered (deps-list app-dir nil)
        tools (reduce into (bb-deps app-dir) (map #(deps-list app-dir [%]) aliases))]
    {:delivered delivered
     :tools (apply disj tools delivered)}))

(defn- with-retries
  "`(f)`, tried again on an exception or a status other than 200, 5 times in all."
  [f]
  (loop [attempt 1]
    (let [r (try (f)
                 (catch Exception e
                   {:status nil
                    :error (ex-message e)}))]
      (cond
        (= 200 (:status r)) r
        (= 5 attempt) (throw (ex-info "A source of advisories did not answer"
                                      (select-keys r [:status :error])))
        :else (do (Thread/sleep (* 5000 attempt)) (recur (inc attempt)))))))

(defn- http
  "`{:status :body}` of a request to `url`, with `body` posted as JSON when given."
  ([url] (http url nil))
  ([url body]
   (let [client (java.net.http.HttpClient/newHttpClient)
         builder (-> (java.net.http.HttpRequest/newBuilder (java.net.URI. url))
                     (.timeout (java.time.Duration/ofSeconds 60))
                     (.header "User-Agent" "auto-build")
                     (.header "Content-Type" "application/json"))
         req (.build (if body
                       (.POST builder (java.net.http.HttpRequest$BodyPublishers/ofString body))
                       builder))
         resp (.send client req (java.net.http.HttpResponse$BodyHandlers/ofString))]
     {:status (.statusCode resp)
      :body (.body resp)})))

(defn osv-query
  "The body of an OSV.dev batch query for the `deps`: by its commit for a git dependency, by its tag for a GitHub
  repository, in Maven for the others. Only the commit of a git dependency is sent, not its name."
  [deps]
  (json/generate-string
   {:queries (for [[n v] deps]
               (if (re-matches #"[0-9a-f]{40}" v)
                 {:commit v}
                 {:package {:ecosystem (if (str/starts-with? n "https://github.com/") "GIT" "Maven")
                            :name n}
                  :version v}))}))

(defn osv-ids
  "For each of `deps`, in order, the ids of the advisories OSV.dev knows for its version."
  [deps]
  (if (empty? deps)
    []
    (let [{:keys [body]} (with-retries #(http "https://api.osv.dev/v1/querybatch"
                                              (osv-query deps)))]
      (map (fn [dep {:strs [vulns]}] [dep (mapv #(get % "id") vulns)])
           deps
           (get (json/parse-string body) "results")))))

(defn advisory
  [id]
  (json/parse-string (:body (with-retries #(http (str "https://api.osv.dev/v1/vulns/" id))))))

(defn classify
  "The advisories `found`, `{:dep :id :advisory}` each, split into `:accepted` (in `ignored`), `:blocking` (critical or
  high, in a dependency `delivered`) and `:warnings` (the others)."
  [found ignored delivered]
  (let [delivered? (set (map (fn [[n v]] (str n " " v)) delivered))]
    (group-by (fn [{:keys [dep id advisory]}]
                (cond
                  (contains? ignored id) :accepted
                  (and (delivered? dep) (blocking? advisory)) :blocking
                  :else :warnings))
              found)))

(defn npm-found
  "The advisories of `report`, the output of `npm audit --json` parsed, `{:dep :id :advisory}` each as `classify` reads
  them, `:dep` being the package and the vulnerable versions; `nil` when `report` is not the one of an audit."
  [report]
  (when-let [vulnerabilities (get report "vulnerabilities")]
    (->> (vals vulnerabilities)
         (mapcat #(get % "via"))
         ;; a string names another vulnerable package, whose advisories are listed under it
         (filter map?)
         (map (fn [{:strs [name range url title severity]}]
                {:dep (str name " " range)
                 :id (last (str/split (str url) #"/"))
                 :advisory {"summary" title
                            "database_specific" {"severity" severity}}}))
         distinct)))

(defn- npm-audit
  "The advisories `npm audit` finds in the packages of the `package-lock.json` of `app-dir`, with the `args`."
  [app-dir & args]
  (let [{:keys [out]} (apply p/shell
                             {:dir (str app-dir)
                              :out :string
                              :continue true}
                             "npm" "audit"
                             "--json" args)
        report (try (json/parse-string out) (catch Exception _ nil))]
    (or (npm-found report)
        (throw (ex-info "npm audit did not answer" {:error (get report "message")})))))

(defn- specy-npm-audit
  "The advisories `npm audit` finds in the packages specy is built with, at its commit `sha`."
  [sha]
  (let [dir (fs/create-temp-dir)]
    (try (doseq [f ["package.json" "package-lock.json"]]
           (spit (str (fs/path dir f))
                 (:body (with-retries #(http
                                        (str "https://raw.githubusercontent.com/specy-ai/specy/" sha
                                             "/metamodels/src/langium/specy-domain/" f))))))
         (vec (npm-audit dir "--package-lock-only"))
         (finally (fs/delete-tree dir)))))

(defn npm-classify
  "The advisories `found` in all the npm packages, split as `classify` does: those also in `delivered`, found without
  the development packages, can block."
  [found delivered ignored]
  (let [delivered (set delivered)
        {in true
         out false}
        (group-by #(contains? delivered %) found)]
    (merge-with into
                (classify in ignored (map #(str/split (:dep %) #" " 2) in))
                (classify out ignored #{}))))

(defn vulns
  "Checks the dependencies of `app-dir` against the published vulnerabilities. Returns an exit code: 1 when a
  dependency the project delivers, Maven or npm, has a critical or high one."
  [{:keys [title errorln normalln uri-str]} app-dir]
  (title "Known vulnerabilities of the dependencies")
  (let [ignore-file (fs/path app-dir "vulns-ignore.edn")
        ignored (if (fs/exists? ignore-file) (edn/read-string (slurp (str ignore-file))) {})
        {:keys [delivered tools]} (clojure-deps app-dir)
        fixed-tools (mapcat #(tool-versions/occurrences (slurp %))
                     (tool-versions/version-files app-dir))
        {:keys [covered not-covered]} (chain-tools fixed-tools)
        specy (some #(when (= :specy (:tool %)) (:version %)) fixed-tools)
        tools (into tools covered)
        deps (sort-by first (concat delivered tools))
        found (for [[[n v] ids] (osv-ids deps)
                    id ids]
                {:dep (str n " " v)
                 :id id
                 :advisory (advisory id)})
        npm? (fs/exists? (fs/path app-dir "package-lock.json"))
        {:keys [accepted blocking warnings]}
        (merge-with into
                    (classify found ignored delivered)
                    (when specy (classify (specy-npm-audit specy) ignored #{}))
                    (when npm?
                      (npm-classify (npm-audit app-dir) (npm-audit app-dir "--omit=dev") ignored)))
        line (fn [{:keys [dep id advisory]}]
               [(uri-str id) (severity advisory) "in" dep "-" (get advisory "summary")])]
    (normalln (count delivered)
              "delivered and"
              (count tools)
              "tool dependencies checked against OSV.dev, the tools of the chain included")
    (when (seq not-covered)
      (normalln "Not covered by OSV.dev, to follow by their updates:"
                (str/join ", " (map #(str/join " " %) not-covered))))
    (when npm? (normalln "npm packages, development ones included, checked by npm audit"))
    (doseq [{:keys [id]
             :as a}
            accepted]
      (apply normalln "Accepted:" (concat (line a) ["-" (get ignored id)])))
    (doseq [a warnings] (apply normalln "Warning:" (line a)))
    (doseq [a blocking] (apply errorln "Vulnerable:" (line a)))
    (if (seq blocking) build-exit-codes/general-errors build-exit-codes/ok)))
