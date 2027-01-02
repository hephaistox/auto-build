(ns auto-build.tasks.vulns
  "Fails when a dependency of a project has a published vulnerability of critical or high severity.

  - Clojure: every Maven dependency, transitive, of the project (`:deps` of its `deps.edn`: what it delivers), of each
    of its aliases and of its bb tooling (`bb.edn`), looked up in OSV.dev, which gathers the GitHub, NVD and ecosystem
    advisories; public, no token needed. A git dependency is looked up by its commit. A critical or high vulnerability
    in what the project delivers fails; one in a tool, never delivered, is told as a warning. An advisory without a
    severity counts as high.
  - Tools of the chain, at the version the project fixes (`auto-build.tasks.tool-versions`): those OSV.dev knows, by the
    tag of their GitHub repository or their npm package, are looked up as tools, the others are named as not covered.
    The npm packages of specy, when its commit is fixed, are read by `npm audit`, as tools; those of
    clever-tools too, resolved as its installation would.
  - Third-party steps of the workflows and of the composite actions (`auto-build.tasks.steps`), as tools.
  - npm: `npm audit` over the packages of `package-lock.json`, when there is one, with the same rule: a critical or high
    vulnerability in a delivered package fails, one in a development package (`devDependencies`) is told as a warning.

  A dependency kept among the tools, but compiled in a file the project delivers, is delivered: the project declares it
  (`:compiled`, see [[vulns]]).

  An advisory accepted after review goes in `vulns-ignore.edn`, `{\"GHSA-...\" \"its reason\"}`: it is then told, not
  failed on. A refused or failed request is tried again, 5 times in all, 5 s more apart each time. The dependencies of
  each alias, the advisories and the npm packages are read at the same time."
  (:require
   [auto-build.code.web            :as build-web]
   [auto-build.os.exit-codes       :as build-exit-codes]
   [auto-build.os.parallel         :as parallel]
   [auto-build.tasks.steps         :as steps]
   [auto-build.tasks.tool-versions :as tool-versions]
   [babashka.fs                    :as fs]
   [babashka.process               :as p]
   [cheshire.core                  :as json]
   [clojure.edn                    :as edn]
   [clojure.set                    :as set]
   [clojure.string                 :as str]
   [clojure.walk                   :as walk]))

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

(defn- deps-edn-text
  "What `clojure -X:deps list` prints of the dependencies resolved in `dir`, with `aliases`."
  [dir aliases]
  (:out (p/shell {:dir (str dir)
                  :out :string}
                 (str "clojure -X:deps list"
                      (when (seq aliases) (str " :aliases '" (pr-str (vec aliases)) "'"))
                      " :format :edn"))))

(defn- deps-list
  "The Maven and git dependencies resolved in `dir`, with `aliases`."
  [dir aliases]
  (listed-deps (deps-edn-text dir aliases)))

(defn- in-temp-project
  "`(f dir)`, `dir` being a directory of its own whose `deps.edn` is the text `deps-edn`."
  [deps-edn f]
  (let [dir (fs/create-temp-dir)]
    (try (spit (str (fs/path dir "deps.edn")) deps-edn) (f dir) (finally (fs/delete-tree dir)))))

(defn- absolute-roots
  "`deps`, each `:local/root` relative to `app-dir` made absolute."
  [app-dir deps]
  (walk/postwalk (fn [x]
                   (if (and (map? x) (:local/root x))
                     (update x :local/root #(str (fs/canonicalize (fs/path app-dir %))))
                     x))
                 deps))

(defn- bb-deps
  "The Maven and git dependencies of the bb tooling of `app-dir`, resolved in a directory of their own."
  [app-dir]
  (let [{:keys [exit out]} (p/shell {:dir (str app-dir)
                                     :out :string
                                     :err :string
                                     :continue true}
                                    "bb print-deps --format deps")]
    (if (zero? exit)
      (in-temp-project (pr-str (absolute-roots app-dir (edn/read-string out))) #(deps-list % nil))
      #{})))

(defn with-dependencies
  "The names among `libs`, and those of all they bring, given `dependents`, the names requiring each name."
  [libs dependents]
  (loop [names (set libs)]
    (let [more
          (into names (keep (fn [[lib requiring]] (when (some names requiring) lib))) dependents)]
      (if (= names more) names (recur more)))))

(defn compiled-deps
  "Among the dependencies of `clojure -X:deps list` output `edn-text`, `libs` and all they bring, as [[listed-deps]]
  gives them; a lib is a symbol or its text. A lib that is not there throws: a name mistyped would let its vulnerabilities through."
  [edn-text libs]
  (let [deps (edn/read-string edn-text)
        libs (map symbol libs)]
    (when-let [unknown (seq (remove #(contains? deps %) libs))]
      (throw (ex-info (str "Declared compiled, but not a dependency: " (str/join ", " unknown))
                      {})))
    (listed-deps (pr-str (select-keys deps
                                      (with-dependencies libs (update-vals deps :dependents)))))))

(defn npm-with-dependencies
  "`packages`, and all they bring, by the parsed `package-lock.json` `lock`. A package that is not there throws."
  [lock packages]
  (let [lock-name #(last (str/split % #"(^|/)node_modules/"))
        dependents (reduce (fn [acc [path {:strs [dependencies optionalDependencies]}]]
                             (reduce (fn [acc dep]
                                       (update acc dep (fnil conj #{}) (lock-name path)))
                                     acc
                                     (concat (keys dependencies) (keys optionalDependencies))))
                           {}
                           (dissoc (get lock "packages") ""))
        known (set (map lock-name (keys (dissoc (get lock "packages") ""))))]
    (when-let [unknown (seq (remove known packages))]
      (throw (ex-info (str "Declared compiled, but not a npm package: " (str/join ", " unknown))
                      {})))
    (with-dependencies packages dependents)))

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

(defn tool-dep
  "The `tool` of the chain at `version`, as the dependency OSV.dev is asked for; `nil` when it does not know it."
  [tool version]
  (if (= :clever-tools tool)
    ["npm:clever-tools" version]
    (when-let [[repo prefix] (tool-repositories tool)]
      [(str "https://github.com/" repo) (str prefix version)])))

(defn chain-tools
  "The tools of the chain whose `occurrences` (`{:tool :version}`) are written in a project, split into `:covered`, as
  the dependencies OSV.dev is asked for, and `:not-covered`, `[tool-name version]` each."
  [occurrences]
  (reduce (fn [res {:keys [tool version]}]
            (let [dep (tool-dep tool version)]
              (cond
                dep (update res :covered conj dep)
                (= :specy tool) (update res :covered conj ["specy" version])
                :else (update res :not-covered conj [(tool-versions/tool-name tool) version]))))
          {:covered #{}
           :not-covered (sorted-set)}
          occurrences))

(defn clojure-deps
  "`{:delivered #{...} :tools #{...}}`: the Maven and git dependencies the project delivers, those of `:deps` with the
  aliases `:aliases` and those of `:compiled` (see [[vulns]]), and those of its aliases and of its bb tooling that it
  does not. A project without `deps.edn` delivers none."
  ([app-dir] (clojure-deps app-dir {}))
  ([app-dir {:keys [aliases compiled]}]
   (let [deps-edn (fs/path app-dir "deps.edn")
         deps? (fs/exists? deps-edn)
         delivered (into (if deps? (deps-list app-dir aliases) #{})
                         (mapcat (fn [[alias libs]]
                                   (compiled-deps (deps-edn-text app-dir [alias]) libs)))
                         (:clojure compiled))
         ;; what the project delivers is read before, alone: most of what they download is then there
         tools (->> (when deps? (keys (:aliases (edn/read-string (slurp (str deps-edn))))))
                    (map (fn [alias] #(deps-list app-dir [alias])))
                    (cons #(bb-deps app-dir))
                    (parallel/in-parallel (parallel/processors-but-one) #(%))
                    (reduce into #{}))]
     {:delivered delivered
      :tools (apply disj tools delivered)})))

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
  repository, in npm for `npm:<name>`, in Maven for the others; a third-party step, whose version OSV.dev does not
  compare, by its name alone. Only the commit of a git dependency is sent, not its name."
  [deps]
  (json/generate-string
   {:queries (for [[n v] deps]
               (cond
                 (str/starts-with? n steps/prefix) {:package {:ecosystem steps/ecosystem
                                                              :name (subs n (count steps/prefix))}}
                 (re-matches #"[0-9a-f]{40}" v) {:commit v}
                 (str/starts-with? n "npm:") {:package {:ecosystem "npm"
                                                        :name (subs n 4)}
                                              :version v}
                 :else {:package {:ecosystem
                                  (if (str/starts-with? n "https://github.com/") "GIT" "Maven")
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

(def ^:private advisories-at-once "How many advisories are read at once." 8)

(defn osv-found
  "The advisories OSV.dev knows for `deps`, `{:dep :id :advisory}` each; those of a third-party step that do not reach
  its version are left out."
  [deps]
  (for [[[n v] id a] (parallel/in-parallel advisories-at-once
                                           (fn [[dep id]] [dep id (advisory id)])
                                           (for [[dep ids] (osv-ids deps) id ids] [dep id]))
        :let [step (when (str/starts-with? n steps/prefix) (subs n (count steps/prefix)))]
        :when (or (nil? step) (steps/affected? a step v))]
    (cond-> {:dep (str (or step n) " " v)
             :id id
             :advisory a}
      step (assoc :step [step v]))))

(defn grave
  "The ids of the advisories `found` of critical or high severity, those accepted in `ignored` left out."
  [found ignored]
  (set (for [{:keys [id advisory]} found
             :when (and (blocking? advisory) (not (contains? ignored id)))]
         id)))

(defn read-ignored
  "The advisories `app-dir` accepted after review, with their reason."
  [app-dir]
  (let [f (fs/path app-dir "vulns-ignore.edn")]
    (if (fs/exists? f) (edn/read-string (slurp (str f))) {})))

(defn fixing?
  "Does a version whose grave advisories are `after` fix one of `needed`, that the present one, with `before`, has, and
  bring none?"
  [needed before after]
  (boolean (and (seq (set/difference (set/intersection needed before) after))
                (set/subset? after before))))

(defn dep-grave
  "The grave advisories of the Maven dependency `lib` at `version`, and of all it brings, resolved with the
  repositories of `app-dir`."
  [app-dir ignored lib version]
  (let [repos (:mvn/repos (edn/read-string (slurp (str (fs/path app-dir "deps.edn")))))
        deps-edn (cond-> {:deps {(symbol lib) {:mvn/version version}}}
                   repos (assoc :mvn/repos repos))]
    (grave (osv-found (in-temp-project (pr-str deps-edn) #(deps-list % nil))) ignored)))

(defn project-grave
  "The grave advisories of all the Clojure dependencies of `app-dir`, delivered or not."
  [app-dir ignored]
  (let [{:keys [delivered tools]} (clojure-deps app-dir)]
    (grave (osv-found (into delivered tools)) ignored)))

(defn fix-known?
  "Does `advisory` tell that a version out of its reach exists: the one that fixes it, or the last one it reaches? Some
  sources, the one of Node.js for instance, give only the latter."
  [advisory]
  (boolean (some
            #(or (contains? % "fixed") (contains? % "last_affected"))
            (for [{:strs [ranges]} (get advisory "affected") {:strs [events]} ranges e events] e))))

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

(defn tool-package-json
  "The `package.json` of a project whose only tool is the npm package `lib` at `version`."
  [lib version]
  (json/generate-string {:private true
                         :devDependencies {lib version}}))

(defn- npm-tool-audit
  "The advisories `npm audit` finds in the npm package `lib` at `version` and in all it brings, resolved as its
  installation would."
  [lib version]
  (let [dir (fs/create-temp-dir)]
    (try (spit (str (fs/path dir "package.json")) (tool-package-json lib version))
         (with-retries
          (fn []
            (let [{:keys [exit err]}
                  (p/shell {:dir (str dir)
                            :out :string
                            :err :string
                            :continue true}
                           "npm install --package-lock-only --ignore-scripts --no-audit --no-fund")]
              {:status (when (zero? exit) 200)
               :error err})))
         (vec (npm-audit dir "--package-lock-only"))
         (finally (fs/delete-tree dir)))))

(defn audited-tool
  "The advisories of the npm packages of the `tool` of the chain at `version`, for a tool made of them: `:bundled?`, as
  only a later version of the tool fixes them; `nil` for another one."
  [tool version]
  (some->> (case tool
             :specy (specy-npm-audit version)
             :clever-tools (npm-tool-audit "clever-tools" version)
             nil)
           (map #(assoc % :bundled? true))))

(defn tool-grave
  "The grave advisories of the `tool` of the chain at `version`, those of its npm packages included, none when no public
  base follows it."
  [ignored tool version]
  (grave (or (audited-tool tool version)
             (some-> (tool-dep tool version)
                     vector
                     osv-found))
         ignored))

(defn npm-classify
  "The advisories `found` in all the npm packages, split as `classify` does: those also in `delivered`, found without
  the development packages, and those of the packages `compiled` can block."
  ([found delivered ignored] (npm-classify found delivered ignored #{}))
  ([found delivered ignored compiled]
   (let [delivered (set delivered)
         {in true
          out false}
         (group-by #(or (contains? delivered %)
                        (contains? compiled (first (str/split (:dep %) #" " 2))))
                   found)]
     (merge-with into
                 (classify in ignored (map #(str/split (:dep %) #" " 2) in))
                 (classify out ignored #{})))))

(defn upgradable?
  "May `bb deps` bring a fix of an advisory found? The one it tells, or a later version of the tool that brings the
  package, `:bundled?`."
  [{:keys [bundled? advisory]}]
  (and (blocking? advisory) (or bundled? (fix-known? advisory))))

(defn chain-outputs
  "The outputs the workflow « Vulnerabilities » reads: `fix`, whether `bb deps` may bring a fix of one of the advisories
  `found` in the dependencies and the tools; `steps`, whether some third-party steps, `vulnerable-steps`, are to fix."
  [found vulnerable-steps]
  (str "fix="
       (boolean (some upgradable? found))
       "\nsteps="
       (boolean (some #(blocking? (:advisory %)) vulnerable-steps))
       "\n"))

(defn- step-deps
  "The third-party steps `used` whose version is known, as the dependencies OSV.dev is asked for."
  [used]
  (set
   (for [{:keys [step version]} used :when (and step version)] [(str steps/prefix step) version])))

(defn steps-to-fix
  "The markdown of the third-party steps of `chain-dir` with a critical or high advisory that is not accepted, each with
  the line to write; empty when none."
  [chain-dir]
  (let [ignored (read-ignored chain-dir)
        used (steps/project-steps chain-dir)]
    (steps/fixes-markdown (filter #(and (blocking? (:advisory %)) (not (contains? ignored (:id %))))
                                  (osv-found (sort-by first (step-deps used))))
                          used)))

(defn vulns
  "Checks the dependencies of `app-dir` against the published vulnerabilities. Returns an exit code: 1 when a
  dependency the project delivers, Maven or npm, has a critical or high one. In GitHub Actions, writes the
  [[chain-outputs]] of the step.

  Options:
  - `:compiled`: the dependencies kept among the tools but compiled in a file the project delivers, delivered with all
    they bring: `{:clojure {:cljs-deps [\"reagent/reagent\"]} :npm [\"react\" \"react-dom\"]}`, those of an alias of
    `deps.edn` and those of `package.json`;
  - `:aliases`: the aliases of `deps.edn` the delivered jar is built with;
  - `:chain-dir`: the directory holding `.github`, `app-dir` by default; without `.github`, no tool nor step is read: it
    is told, and fails when the directory was given."
  ([printers app-dir] (vulns printers app-dir {}))
  ([{:keys [title errorln normalln uri-str]}
    app-dir
    {:keys [chain-dir compiled]
     :or {chain-dir app-dir}
     :as options}]
   (title "Known vulnerabilities of the dependencies")
   (let [no-chain? (not (fs/directory? (fs/path chain-dir ".github")))
         ignored (read-ignored app-dir)
         fixed-tools (mapcat #(tool-versions/occurrences (slurp %))
                      (tool-versions/version-files chain-dir))
         npm? (fs/exists? (fs/path app-dir "package-lock.json"))
         web-dir (fs/path app-dir "resources" build-web/bundle-dir)
         web? (fs/exists? (fs/path web-dir "package-lock.json"))
         ;; npm and the Clojure CLI do not wait for each other
         npm-audits
         (future (parallel/in-parallel
                  2
                  #(%)
                  (concat (map (fn [{:keys [tool version]}] #(vec (audited-tool tool version)))
                               (distinct (map #(select-keys % [:tool :version]) fixed-tools)))
                          ;; in auto-build, the npm packages it formats and lints with: tools, for every project
                          (when web?
                            [#(mapv (fn [found] (assoc found :bundled? true))
                                    (npm-audit web-dir "--package-lock-only"))])
                          (when npm? [#(npm-audit app-dir) #(npm-audit app-dir "--omit=dev")]))))
         {:keys [delivered tools]} (clojure-deps app-dir options)
         {:keys [covered not-covered]} (chain-tools fixed-tools)
         used-steps (steps/project-steps chain-dir)
         third-party (step-deps used-steps)
         ;; made of npm packages, they are audited with all they bring
         tools (into tools (remove #(#{"specy" "npm:clever-tools"} (first %))) covered)
         found (osv-found (sort-by first (concat delivered tools third-party)))
         npm-compiled (when (seq (:npm compiled))
                        (npm-with-dependencies (json/parse-string
                                                (slurp (str (fs/path app-dir "package-lock.json"))))
                                               (:npm compiled)))
         [in-npm delivered-in-npm] (when npm? (take-last 2 @npm-audits))
         told (set (map (juxt :dep :id) in-npm))
         ;; a project may have the package of a tool among its own: told once
         bundled (->> (apply concat
                             (cond->> @npm-audits
                               npm? (drop-last 2)))
                      (remove #(told ((juxt :dep :id) %)))
                      distinct)
         {:keys [accepted blocking warnings]}
         (merge-with into
                     (classify found ignored delivered)
                     (classify bundled ignored #{})
                     (when npm?
                       (npm-classify in-npm delivered-in-npm ignored (or npm-compiled #{}))))
         line (fn [{:keys [dep id advisory]}]
                [(uri-str id) (severity advisory) "in" dep "-" (get advisory "summary")])
         unknown (concat (map #(str/join " " %) not-covered)
                         (distinct (for [{:keys [step version uses]} used-steps
                                         :when (not (and step version))]
                                     uses)))]
     (normalln (count delivered)
               "delivered dependencies,"
               (count tools)
               "tools and"
               (count third-party)
               "third-party steps of the chain checked against OSV.dev")
     (when (seq unknown)
       (normalln "Not covered by OSV.dev, to follow by their updates:" (str/join ", " unknown)))
     (when web? (normalln "npm packages auto-build formats and lints with, checked by npm audit"))
     (when npm? (normalln "npm packages, development ones included, checked by npm audit"))
     (doseq [{:keys [id]
              :as a}
             accepted]
       (apply normalln "Accepted:" (concat (line a) ["-" (get ignored id)])))
     (doseq [a warnings] (apply normalln "Warning:" (line a)))
     (doseq [a blocking] (apply errorln "Vulnerable:" (line a)))
     (when-let [output (System/getenv "GITHUB_OUTPUT")]
       (spit output
             (let [open (remove #(contains? ignored (:id %)) (concat found bundled))]
               (chain-outputs (remove :step open) (filter :step open)))
             :append
             true))
     (when no-chain?
       (errorln "No .github in" (uri-str chain-dir) "- no tool nor step of the chain is checked"))
     (if (or (seq blocking) (and no-chain? (:chain-dir options)))
       build-exit-codes/general-errors
       build-exit-codes/ok))))

(defn -main
  "Prints [[steps-to-fix]] of the directory given, the current one by default."
  [& [chain-dir]]
  (let [markdown (steps-to-fix (or chain-dir "."))] (when (seq markdown) (println markdown))))
