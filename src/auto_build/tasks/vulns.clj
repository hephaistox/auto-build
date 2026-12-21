(ns auto-build.tasks.vulns
  "Fails when a dependency of a project has a published vulnerability of critical or high severity.

  - Clojure: every Maven dependency, transitive, of the project (`:deps` of its `deps.edn`: what it delivers), of each
    of its aliases and of its bb tooling (`bb.edn`), looked up in OSV.dev, which gathers the GitHub, NVD and ecosystem
    advisories; public, no token needed. A critical or high vulnerability in what the project delivers fails; one in a
    tool, never delivered, is told as a warning. An advisory without a severity counts as high.
  - npm: `npm audit` over the packages of `package-lock.json`, when there is one.

  An advisory accepted after review goes in `vulns-ignore.edn`, `{\"GHSA-...\" \"its reason\"}`: it is then told, not
  failed on. A refused or failed request is tried again, 5 times in all, 5 s more apart each time."
  (:require
   [auto-build.os.exit-codes :as build-exit-codes]
   [babashka.fs              :as fs]
   [babashka.process         :as p]
   [cheshire.core            :as json]
   [clojure.edn              :as edn]
   [clojure.string           :as str]))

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
  "The `[\"group:artifact\" version]` of the Maven dependencies of `clojure -X:deps list` output `edn-text`, git and
  local dependencies left out."
  [edn-text]
  (->> (edn/read-string edn-text)
       (keep (fn [[lib {:keys [mvn/version]}]]
               (when version [(str (or (namespace lib) (name lib)) ":" (name lib)) version])))
       set))

(defn- deps-list
  "The Maven dependencies `clojure -X:deps list` resolves in `dir`, with `aliases`."
  [dir aliases]
  (listed-deps (:out (p/shell {:dir (str dir)
                               :out :string}
                              (str "clojure -X:deps list"
                                   (when (seq aliases)
                                     (str " :aliases '" (pr-str (vec aliases)) "'"))
                                   " :format :edn")))))

(defn- bb-deps
  "The Maven dependencies of the bb tooling of `app-dir`, resolved in a directory of their own."
  [app-dir]
  (let [{:keys [exit out]} (p/shell {:dir (str app-dir)
                                     :out :string
                                     :err :string
                                     :continue true}
                                    "bb print-deps --format deps")
        dir (fs/create-temp-dir)]
    (if (zero? exit) (do (spit (str (fs/path dir "deps.edn")) out) (deps-list dir nil)) #{})))

(defn maven-deps
  "`{:delivered #{...} :tools #{...}}`: the Maven dependencies the project delivers, and those of its aliases and of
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
        (= 5 attempt) (throw (ex-info "OSV.dev did not answer" (select-keys r [:status :error])))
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
  "The body of an OSV.dev batch query for the Maven `deps`."
  [deps]
  (json/generate-string {:queries (for [[n v] deps]
                                    {:package {:ecosystem "Maven"
                                               :name n}
                                     :version v})}))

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

(defn- npm-audit
  "Runs `npm audit` in `app-dir` when it has a `package-lock.json`: `true` when a critical or high vulnerability is found."
  [{:keys [normalln errorln]} app-dir]
  (when (fs/exists? (fs/path app-dir "package-lock.json"))
    (let [{:keys [exit out]} (p/shell {:dir (str app-dir)
                                       :out :string
                                       :continue true}
                                      "npm audit --audit-level=high --omit=dev")]
      (normalln "npm:" (last (str/split-lines (str out))))
      (when-not (zero? exit) (errorln "npm audit found a critical or high vulnerability") true))))

(defn vulns
  "Checks the dependencies of `app-dir` against the published vulnerabilities. Returns an exit code: 1 when a
  dependency the project delivers, or an npm package, has a critical or high one."
  [{:keys [title errorln normalln uri-str]
    :as printers}
   app-dir]
  (title "Known vulnerabilities of the dependencies")
  (let [ignore-file (fs/path app-dir "vulns-ignore.edn")
        ignored (if (fs/exists? ignore-file) (edn/read-string (slurp (str ignore-file))) {})
        {:keys [delivered tools]} (maven-deps app-dir)
        deps (sort-by first (concat delivered tools))
        found (for [[[n v] ids] (osv-ids deps)
                    id ids]
                {:dep (str n " " v)
                 :id id
                 :advisory (advisory id)})
        {:keys [accepted blocking warnings]} (classify found ignored delivered)
        line (fn [{:keys [dep id advisory]}]
               [(uri-str id) (severity advisory) "in" dep "-" (get advisory "summary")])]
    (normalln (count delivered)
              "delivered and"
              (count tools)
              "tool Maven dependencies checked against OSV.dev")
    (doseq [{:keys [id]
             :as a}
            accepted]
      (apply normalln "Accepted:" (concat (line a) ["-" (get ignored id)])))
    (doseq [a warnings] (apply normalln "Warning:" (line a)))
    (doseq [a blocking] (apply errorln "Vulnerable:" (line a)))
    (let [npm-failed (npm-audit printers app-dir)]
      (if (or (seq blocking) npm-failed) build-exit-codes/general-errors build-exit-codes/ok))))
