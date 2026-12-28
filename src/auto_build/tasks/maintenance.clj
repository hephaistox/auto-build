(ns auto-build.tasks.maintenance
  "Keeps a project's dependencies up to date, by the project itself: each hephaistox dependency it pins
  (`auto-build` in its `bb.edn`, `auto-core`, `auto-web`... in its `deps.edn` and the ones of its
  sub-projects) follows the `main` branch of its repository, its other clojure dependencies are upgraded
  with antq, the `shadow-cljs` npm package follows the `thheller/shadow-cljs` jar, and the tools of its chain
  follow their latest version (`auto-build.tasks.tool-versions`).

  Its check leaves 7 days to take a commit of a hephaistox dependency, from its arrival on `main`, but one imposed by
  its repository, by a line `Imposed: yes` of its message (`bb la --impose`)."
  (:require
   [auto-build.os.cmd               :as build-cmd]
   [auto-build.os.exit-codes]
   [auto-build.project.deps         :as pd]
   [auto-build.tasks.cooldown       :as cooldown]
   [auto-build.tasks.socle          :as socle]
   [auto-build.tasks.socle-registry :as socle-registry]
   [auto-build.tasks.steps          :as steps]
   [auto-build.tasks.tool-versions  :as tool-versions]
   [auto-build.tasks.vulns          :as vulns]
   [babashka.fs                     :as fs]
   [babashka.process                :as p]
   [cheshire.core                   :as json]
   [clojure.edn                     :as edn]
   [clojure.string                  :as str]))

(def auto-build-url "https://github.com/hephaistox/auto-build.git")

(def auto-build-alias 'com.github.hephaistox/auto-build)

(defn parse-ls-remote
  "Returns the sha of the first line of a `git ls-remote` output, `nil` if there is none."
  [out-lines]
  (some-> out-lines
          first
          (str/split #"\s+")
          first
          not-empty))

(defn latest-auto-build-sha
  "Returns the sha of the `main` branch of auto-build, `nil` if it can't be read."
  [app-dir]
  (let [{:keys [status out-stream]}
        (build-cmd/as-string ["git" "ls-remote" auto-build-url "refs/heads/main"] app-dir)]
    (when (= :success status) (parse-ls-remote out-stream))))

(defn auto-build-pin
  "Returns the `auto-build` dependency of the `bb.edn` of `app-dir`, `nil` if it has none."
  [printers app-dir]
  (->> (pd/bb-hephaistox-deps printers app-dir)
       (filter #(= auto-build-alias (:dep-alias %)))
       first))

(defn pin-status
  "Compares the `auto-build` `pin` (as returned by `auto-build-pin`) with the `latest` sha.
  Returns `:no-pin`, `:local`, `:unknown-latest`, `:up-to-date` or `:outdated`."
  [pin latest]
  (cond
    (nil? pin) :no-pin
    (:is-local? pin) :local
    (nil? latest) :unknown-latest
    (= latest (get-in pin [:dep :git/sha])) :up-to-date
    :else :outdated))

(defn parse-missing-commits
  "The commits told by the `lines` `<sha> <seconds> <imposed>`, a tab and the title, `<imposed>` empty for a commit not
  imposed: `{:sha :on :title :imposed?}` each, `:on` an `Instant`."
  [lines]
  (for [l lines
        :let [[_ sha seconds imposed title] (re-matches #"(\S+) (\d+) ([^\t]*)\t(.*)" l)]
        :when sha]
    {:sha sha
     :on (java.time.Instant/ofEpochSecond (parse-long seconds))
     :title title
     :imposed? (not (str/blank? imposed))}))

(defn missing-commits
  "The commits of the `main` of the repository at `url` that `sha` does not contain, see [[parse-missing-commits]];
  `:not-on-main` when `sha` is not one of its commits, `nil` when its history can't be read. Only the history is read,
  no file. A commit is dated by its committer: `bb la` commits, or rebases, just before it delivers."
  [url sha app-dir]
  (let [tmp (fs/create-temp-dir)
        git
        (fn [dir & args]
          (let [{:keys [status out-stream]}
                (build-cmd/as-string (into ["git"] (map build-cmd/quote-arg) args) dir 100000 1000)]
            (when (= :success status) (vec out-stream))))
        history (str (fs/path tmp "history"))]
    (try (when (and
                ;; from the project: the address of a repository may be relative to it
                (git app-dir "init" "-q" "--bare" history)
                (git app-dir
                     (str "--git-dir=" history)
                     "fetch"
                     "-q"
                     "--no-tags"
                     "--filter=tree:0"
                     url
                     "+refs/heads/main:refs/heads/main"))
           (if (git history "merge-base" "--is-ancestor" sha "main")
             (some-> (git history
                          "log"
                          "--format=%H %ct %(trailers:key=Imposed,valueonly,separator=%x20)%x09%s"
                          (str sha "..main"))
                     parse-missing-commits)
             :not-on-main))
         (finally (fs/delete-tree tmp)))))

(defn lateness
  "What the commits `missing` from a pin (see [[missing-commits]]) say of it at `now`: `:unreadable`, `:not-on-main`,
  `:imposed` when one of them is, `:overdue` when the oldest is on `main` since more than 7 days, `:late` otherwise. The
  oldest decides, not the last: a dependency moving every day would put the delay off forever."
  [missing now]
  (let [deadline (fn [{:keys [on]}]
                   (.plus ^java.time.Instant on (java.time.Duration/ofDays cooldown/days)))]
    (cond
      (nil? missing) {:state :unreadable}
      (= :not-on-main missing) {:state :not-on-main}
      ;; `main` moved between its two readings
      (empty? missing) {:state :unreadable}
      :else (let [imposed (filter :imposed? missing)
                  oldest (first (sort-by :on missing))]
              {:state (cond
                        (seq imposed) :imposed
                        (.isBefore ^java.time.Instant (deadline oldest) now) :overdue
                        :else :late)
               :imposed imposed
               :oldest oldest
               :deadline (deadline oldest)}))))

(defn- tell-late
  "Tells the pin `told` on `sha`, not the `latest` commit of the repository at `url`: returns `:failed` when it is too
  late (see [[lateness]]), `nil` when it is only warned."
  [{:keys [errorln uri-str]
    :as printers}
   app-dir
   told
   url
   sha
   latest]
  (let [{:keys [state imposed oldest deadline]} (lateness (missing-commits url sha app-dir)
                                                          (java.time.Instant/now))
        day #(subs (str %) 0 10)
        fail (fn [& texts] (apply errorln told "is pinned on" (uri-str sha) texts) :failed)
        instead ["instead of its latest commit" (uri-str latest)]]
    (case state
      :unreadable (do (errorln "Can't read the history of"
                               (uri-str url)
                               "- how late"
                               told
                               "is on"
                               (uri-str sha)
                               "is not known")
                      :failed)
      :not-on-main (fail "which is not on the main of"
                         (uri-str url)
                         "- latest commit"
                         (uri-str latest)
                         "- run `bb deps`")
      :imposed
      (do
        (doseq [{:keys [sha title]} imposed]
          (fail "without the imposed commit" (uri-str sha) (str "« " title " »") "- run `bb deps`"))
        :failed)
      :overdue (apply fail
                      (concat instead
                              ["- it lacks"
                               (uri-str (:sha oldest))
                               "on main since"
                               (day (:on oldest))
                               (str "more than " cooldown/days " days - run `bb deps`")]))
      :late (do (apply socle/warn
                       printers
                       told
                       "is pinned on"
                       (uri-str sha)
                       (concat instead ["- accepted until" (day deadline) "- run `bb deps`"]))
                nil))))

(defn check-auto-build
  "Returns `nil` if the `auto-build` pin of `app-dir` is the latest commit of auto-build `main`, or late within the delay
  (see [[lateness]]), an exit code otherwise. A project with no pin, or a local one, is not checked."
  [{:keys [errorln normalln subtitle uri-str]
    :as printers}
   app-dir]
  (subtitle "Check auto-build is pinned on its latest commit")
  (let [pin (auto-build-pin printers app-dir)
        latest (latest-auto-build-sha app-dir)]
    (case (pin-status pin latest)
      :no-pin (do (normalln "No auto-build pin in bb.edn") nil)
      :local (do (normalln "auto-build is a local dependency") nil)
      :unknown-latest (do (errorln "Can't read the latest commit of" (uri-str auto-build-url))
                          auto-build.os.exit-codes/general-errors)
      :up-to-date (do (normalln "auto-build is pinned on" (uri-str latest)) nil)
      :outdated
      (when
        (tell-late printers app-dir "auto-build" auto-build-url (get-in pin [:dep :git/sha]) latest)
        auto-build.os.exit-codes/general-errors))))

(defn update-auto-build
  "Pins `auto-build` on the latest commit of its `main` branch in the `bb.edn` of `app-dir`.
  Returns `nil` if it is done or not needed, an exit code otherwise."
  [{:keys [errorln normalln subtitle uri-str]
    :as printers}
   app-dir]
  (subtitle "Pin auto-build on its latest commit")
  (let [pin (auto-build-pin printers app-dir)
        latest (latest-auto-build-sha app-dir)]
    (case (pin-status pin latest)
      (:no-pin :local :up-to-date) nil
      :unknown-latest (do (errorln "Can't read the latest commit of" (uri-str auto-build-url))
                          auto-build.os.exit-codes/general-errors)
      :outdated (do (pd/update-bb-edn printers app-dir (conj (:path pin) :git/sha) latest)
                    (normalln "auto-build is now pinned on" (uri-str latest))
                    nil))))

(defn antq-cmd
  "The antq command upgrading every dependency but the `excluded` ones, each given with its own
  `--exclude` as antq reads only one name per option. GitHub actions are left to Dependabot."
  [excluded]
  (into ["clojure" "-M:antq" "--upgrade" "--force" "--skip=github-action"]
        (map #(str "--exclude=" %) (sort excluded))))

(defn hephaistox-dep?
  "Is `dep-symbol` a hephaistox dependency, with a `com.github` or an `io.github` coordinate?"
  [dep-symbol]
  (some? (re-find #"^(com|io)\.github\.hephaistox/" (str dep-symbol))))

(defn- deps-maps
  "The dependency maps of a `deps.edn` content, each with its path: `:deps`, and the `:deps` and `:extra-deps`
  of each alias."
  [deps-edn]
  (concat [[[:deps] (:deps deps-edn)]]
          (mapcat (fn [[alias-name {:keys [deps extra-deps]}]] [[[:aliases alias-name :deps] deps]
                                                                [[:aliases alias-name :extra-deps]
                                                                 extra-deps]])
           (:aliases deps-edn))))

(defn project-dirs
  "`app-dir` and the directories of its sub-projects: the `:local/root` of its `deps.edn` files that stay
  inside `app-dir`, followed transitively. A sibling repository (`../auto_core`) is not a sub-project."
  [printers app-dir]
  (let [root (str (fs/canonicalize app-dir))
        inside? #(let [c (str (fs/canonicalize %))]
                   (or (= c root) (str/starts-with? c (str root "/"))))]
    (loop [todo [app-dir]
           seen #{}
           dirs []]
      (if-let [dir (first todo)]
        (let [c (str (fs/canonicalize dir))]
          (if (or (seen c) (not (fs/exists? (fs/path dir "deps.edn"))))
            (recur (rest todo) (conj seen c) dirs)
            (let [sub-dirs (->> (deps-maps (:edn (pd/read printers dir)))
                                (mapcat (comp vals second))
                                (keep :local/root)
                                (map #(str (fs/normalize (fs/path dir %))))
                                (filter inside?))]
              (recur (concat (rest todo) sub-dirs) (conj seen c) (conj dirs dir)))))
        dirs))))

(defn hephaistox-pins
  "Every hephaistox dependency `app-dir` pins on a git sha: in its `bb.edn`, and in the `deps.edn` of the
  project and of its sub-projects. Each is a map with `:file` (`:bb` or `:deps`), `:dir` the directory of
  that file, `:path` to the sha in it, `:dep-alias` and `:dep`."
  [printers app-dir]
  (concat (for [[dep-alias dep] (:deps (:edn (pd/read-bb printers app-dir)))
                :when (and (hephaistox-dep? dep-alias) (:git/sha dep))]
            {:file :bb
             :dir app-dir
             :path [:deps dep-alias :git/sha]
             :dep-alias dep-alias
             :dep dep})
          (for [dir (project-dirs printers app-dir)
                [path deps] (deps-maps (:edn (pd/read printers dir)))
                [dep-alias dep] deps
                :when (and (hephaistox-dep? dep-alias) (:git/sha dep))]
            {:file :deps
             :dir dir
             :path (conj (vec path) dep-alias :git/sha)
             :dep-alias dep-alias
             :dep dep})))

(defn hephaistox-deps-symbols
  "The hephaistox dependencies of `app-dir` and its sub-projects: they follow the `main` of their
  repository (`update-pins`), not the releases antq would pick."
  [printers app-dir]
  (->> (concat (keys (:deps (:edn (pd/read-bb printers app-dir))))
               (for [dir (project-dirs printers app-dir)
                     [_ deps] (deps-maps (:edn (pd/read printers dir)))
                     dep-alias (keys deps)]
                 dep-alias))
       (filter hephaistox-dep?)
       (map str)
       set))

(defn dep-url
  "The repository of a hephaistox dependency: its `:hephaistox/url`, else its `:git/url`, else the
  repository named after its artifact."
  [dep-alias dep]
  (or (:hephaistox/url dep)
      (:git/url dep)
      (str "https://github.com/hephaistox/" (name dep-alias) ".git")))

(defn latest-sha
  "The sha of the `main` branch of the repository at `url`, `nil` if it can't be read."
  [url app-dir]
  (let [{:keys [status out-stream]} (build-cmd/as-string ["git" "ls-remote" url "refs/heads/main"]
                                                         app-dir)]
    (when (= :success status) (parse-ls-remote out-stream))))

(defn delivery-state
  "Where the commit `sha` of the repository at `url` is: `:delivered`, the head of its `main`; `:in-delivery`, the head of
  a branch `ship/`, whose checks move `main` to this very commit once they succeed; `nil` otherwise. Both are read at
  once, as `main` moves just before the branch is deleted."
  [url sha app-dir]
  (let [{:keys [status out-stream]} (build-cmd/as-string
                                     ["git" "ls-remote" url "refs/heads/main" "'refs/heads/ship/*'"]
                                     app-dir)
        refs (when (= :success status)
               (keep #(let [[s ref] (str/split % #"\s+")] (when (= sha s) ref)) out-stream))]
    (cond
      (some #{"refs/heads/main"} refs) :delivered
      (seq refs) :in-delivery)))

(defn- pins-with-latest
  "`pins` each with its `:url` and the `:latest` sha of its `main`, each repository read once."
  [pins app-dir]
  (let [urls (distinct (map #(dep-url (:dep-alias %) (:dep %)) pins))
        latest (zipmap urls (map #(latest-sha % app-dir) urls))]
    (map (fn [{:keys [dep-alias dep]
               :as pin}]
           (let [url (dep-url dep-alias dep)] (assoc pin :url url :latest (latest url))))
         pins)))

(defn- pin-file [{:keys [file dir]}] (str (fs/path dir (if (= :bb file) "bb.edn" "deps.edn"))))

(defn replace-sha
  "Replaces `old-sha` by `new-sha` in the text of `file`. Only the sha changes: the comments, the order
  and the layout of the file are kept, which rewriting the edn would lose."
  [file old-sha new-sha]
  (let [content (slurp file)]
    (when (str/includes? content old-sha) (spit file (str/replace content old-sha new-sha)))))

(defn check-pins
  "Returns `nil` if every hephaistox dependency of `app-dir` is pinned on the latest commit of the `main`
  of its repository, on a commit being delivered to it (see [[delivery-state]]), or late within the delay (see
  [[lateness]]), an exit code otherwise."
  [{:keys [errorln normalln subtitle uri-str]
    :as printers}
   app-dir]
  (subtitle "Check the hephaistox dependencies are pinned on the latest commit of their main")
  (let [failures (->> (pins-with-latest (hephaistox-pins printers app-dir) app-dir)
                      (keep
                       (fn [{:keys [dep-alias dep url latest]
                             :as pin}]
                         (case (pin-status pin latest)
                           :up-to-date (do (normalln (uri-str dep-alias)
                                                     "is pinned on" (uri-str latest)
                                                     "in" (uri-str (pin-file pin)))
                                           nil)
                           :unknown-latest
                           (do (errorln "Can't read the latest commit of" (uri-str url)) :failed)
                           :outdated
                           (if (delivery-state url (:git/sha dep) app-dir)
                             (normalln (uri-str dep-alias)
                                       "is pinned on"
                                       (uri-str (:git/sha dep))
                                       "in"
                                       (uri-str (pin-file pin))
                                       "- being delivered, its main is about to move to it")
                             (tell-late printers
                                        app-dir
                                        (str (uri-str dep-alias) " in " (uri-str (pin-file pin)))
                                        url
                                        (:git/sha dep)
                                        latest))
                           nil)))
                      doall)]
    (when (seq failures) auto-build.os.exit-codes/general-errors)))

(defn pins-in-delivery
  "The hephaistox dependencies `app-dir` pins on a commit still on its delivery branch: a project moves its own `main`
  after theirs."
  [printers app-dir]
  (->> (hephaistox-pins printers app-dir)
       (map (fn [{:keys [dep-alias dep]}] [dep-alias (dep-url dep-alias dep) (:git/sha dep)]))
       distinct
       (filter (fn [[_ url sha]] (= :in-delivery (delivery-state url sha app-dir))))
       (mapv first)))

(defn pins-off-main
  "The hephaistox dependencies `app-dir` pins on a commit the `main` of their repository does not have: delivered on a
  `main` that moved, a commit is made again, and the former one never gets there."
  [printers app-dir]
  (->> (hephaistox-pins printers app-dir)
       (map (fn [{:keys [dep-alias dep]}] [dep-alias (dep-url dep-alias dep) (:git/sha dep)]))
       distinct
       (filter (fn [[_ url sha]] (= :not-on-main (missing-commits url sha app-dir))))
       (mapv first)))

(defn update-pins
  "Pins each hephaistox dependency of `app-dir` on the latest commit of the `main` of its repository, or on the one
  `pushed` gives, `{dep-alias sha}`: a commit on its delivery branch, see [[delivery-state]].
  Returns `nil` if it is done or not needed, an exit code otherwise."
  [{:keys [errorln normalln subtitle uri-str]
    :as printers}
   app-dir
   &
   [pushed]]
  (subtitle "Pin the hephaistox dependencies on the latest commit of their main")
  (let [{given true
         others false}
        (group-by #(contains? pushed (:dep-alias %)) (hephaistox-pins printers app-dir))
        failures (->> (concat (map #(assoc % :latest (get pushed (:dep-alias %))) given)
                              (pins-with-latest others app-dir))
                      (keep
                       (fn [{:keys [dep-alias url latest]
                             :as pin}]
                         (case (pin-status pin latest)
                           :unknown-latest
                           (do (errorln "Can't read the latest commit of" (uri-str url)) :failed)
                           :outdated (do (replace-sha (pin-file pin) (:git/sha (:dep pin)) latest)
                                         (normalln (uri-str dep-alias)
                                                   "is now pinned on" (uri-str latest)
                                                   "in" (uri-str (pin-file pin)))
                                         nil)
                           nil)))
                      doall)]
    (when (seq failures) auto-build.os.exit-codes/general-errors)))

;; shadow-cljs: the npm package and the jar must be the same version, or shadow-cljs warns and may break

(def shadow-cljs-alias 'thheller/shadow-cljs)

(def ^:private npm-shadow-cljs-re #"(\"shadow-cljs\"\s*:\s*\")([\^~]?)([^\"]+)(\")")

(defn shadow-cljs-jar-version
  "The `thheller/shadow-cljs` version of the `deps.edn` of `app-dir` or of one of its sub-projects, `nil`
  if there is none."
  [printers app-dir]
  (first (for [dir (project-dirs printers app-dir)
               [_ deps] (deps-maps (:edn (pd/read printers dir)))
               :let [v (get-in deps [shadow-cljs-alias :mvn/version])]
               :when v]
           v)))

(defn- package-json [app-dir] (str (fs/path app-dir "package.json")))

(defn shadow-cljs-npm-version
  "The `shadow-cljs` version of the `package.json` of `app-dir`, without its range prefix, `nil` if there
  is none."
  [app-dir]
  (let [f (package-json app-dir)]
    (when (fs/exists? f)
      (some-> (re-find npm-shadow-cljs-re (slurp f))
              (nth 3)))))

(defn check-shadow-cljs
  "Returns `nil` if the `shadow-cljs` npm package of `app-dir` is the version of its jar, or if the
  project has not both, an exit code otherwise."
  [{:keys [errorln normalln subtitle uri-str]
    :as printers}
   app-dir]
  (subtitle "Check shadow-cljs is the same version in npm and in clojure")
  (let [jar (shadow-cljs-jar-version printers app-dir)
        npm (shadow-cljs-npm-version app-dir)]
    (cond
      (not (and jar npm)) (do (normalln "No shadow-cljs in both package.json and deps.edn") nil)
      (= jar npm) (do (normalln "shadow-cljs is" (uri-str jar)) nil)
      :else (do (errorln "shadow-cljs is"
                         (uri-str npm)
                         "in package.json and"
                         (uri-str jar)
                         "in deps.edn - run `bb deps`")
                auto-build.os.exit-codes/general-errors))))

(defn align-shadow-cljs
  "Sets the `shadow-cljs` npm package of `app-dir` to the version of its jar, and updates the npm lock.
  Returns `nil` if it is done or not needed, an exit code otherwise."
  [{:keys [errorln normalln subtitle uri-str]
    :as printers}
   app-dir]
  (subtitle "Align the shadow-cljs npm package on its jar")
  (let [jar (shadow-cljs-jar-version printers app-dir)
        npm (shadow-cljs-npm-version app-dir)]
    (when (and jar npm (not= jar npm))
      (let [f (package-json app-dir)]
        (spit f (str/replace (slurp f) npm-shadow-cljs-re (str "$1$2" jar "$4")))
        (normalln "shadow-cljs is now" (uri-str jar) "in package.json")
        (when-not (= :success
                     (:status (build-cmd/printing
                               ["npm" "install" "--package-lock-only" "--ignore-scripts"]
                               app-dir
                               normalln
                               errorln
                               10)))
          (errorln "npm failed to update the lock")
          auto-build.os.exit-codes/general-errors)))))

(defn local-hephaistox-deps
  "The hephaistox dependencies `app-dir` takes from a directory outside of it (`bb pins-local`): in its
  `bb.edn`, and in the `deps.edn` of the project and of its sub-projects. Each is a map with `:file`,
  `:dep-alias` and `:local/root`."
  [printers app-dir]
  (let [root (str (fs/canonicalize app-dir))
        outside? (fn [dir local-root]
                   (let [c (str (fs/canonicalize (fs/path dir local-root)))]
                     (not (or (= c root) (str/starts-with? c (str root "/"))))))]
    (concat (for [[dep-alias dep] (:deps (:edn (pd/read-bb printers app-dir)))
                  :let [local-root (:local/root dep)]
                  :when (and (hephaistox-dep? dep-alias) local-root (outside? app-dir local-root))]
              {:file (str (fs/path app-dir "bb.edn"))
               :dep-alias dep-alias
               :local/root local-root})
            (for [dir (project-dirs printers app-dir)
                  [_ deps] (deps-maps (:edn (pd/read printers dir)))
                  [dep-alias dep] deps
                  :let [local-root (:local/root dep)]
                  :when (and (hephaistox-dep? dep-alias) local-root (outside? dir local-root))]
              {:file (str (fs/path dir "deps.edn"))
               :dep-alias dep-alias
               :local/root local-root}))))

(defn check-local-deps
  "Returns `nil` if no hephaistox dependency of `app-dir` is taken from a local directory, an exit code
  otherwise."
  [{:keys [errorln normalln subtitle uri-str]
    :as printers}
   app-dir]
  (subtitle "Check no hephaistox dependency is taken from a local directory")
  (if-let [locals (seq (local-hephaistox-deps printers app-dir))]
    (do (doseq [{:keys [file dep-alias]
                 :as l}
                locals]
          (errorln (uri-str dep-alias)
                   "is taken from"
                   (uri-str (:local/root l))
                   "in"
                   (uri-str file)
                   "- run `bb pins-latest` from the monorepo"))
        auto-build.os.exit-codes/general-errors)
    (do (normalln "No local hephaistox dependency") nil)))

(def enforced-branch
  "A branch the dependencies must always be up to date for: `main` points at the `main` of its dependencies."
  "main")

(def proposal-re
  "The branches proposing a commit to the integration branch: `bb la`, « Dependencies » and Dependabot."
  #"^(ship|deps|dependabot)/.+")

(defn- first-line
  "The first line `args` prints in `app-dir`, `nil` when it fails or prints none."
  [app-dir args]
  (let [{:keys [status out-stream]} (build-cmd/as-string args app-dir)]
    (when (= :success status)
      (some-> out-stream
              first
              str/trim
              not-empty))))

(defn event-default-branch
  "The default branch of the repository, in the event of GitHub `event`, a JSON text; `nil` when it does not say."
  [event]
  (try (get-in (json/parse-string event) ["repository" "default_branch"]) (catch Exception _ nil)))

(defn integration-branch
  "The branch the work of `app-dir` is gathered on, the default one of its repository: `main`, `la` for an application.
  Read from the event of GitHub (`GITHUB_EVENT_PATH`), else from the clone, else from its remote; `main` when none
  says. `env` defaults to the process environment."
  ([app-dir] (integration-branch app-dir (System/getenv)))
  ([app-dir env]
   (or (when-let [event (not-empty (get env "GITHUB_EVENT_PATH"))]
         (when (fs/exists? event) (event-default-branch (slurp event))))
       (some->> (first-line app-dir ["git" "symbolic-ref" "--short" "refs/remotes/origin/HEAD"])
                (re-matches #"origin/(.+)")
                second)
       (some->> (first-line app-dir ["git" "ls-remote" "--symref" "origin" "HEAD"])
                (re-find #"^ref: refs/heads/(\S+)")
                second)
       enforced-branch)))

(defn target-branch
  "The branch the work of `app-dir` goes to: the base branch of a pull request in CI (`GITHUB_BASE_REF`), else the
  branch CI runs on (`GITHUB_REF_NAME`), else the current git branch; a branch proposing a commit to the integration
  branch ([[proposal-re]]) goes to it. `env` defaults to the process environment."
  ([app-dir] (target-branch app-dir (System/getenv)))
  ([app-dir env]
   (or (not-empty (get env "GITHUB_BASE_REF"))
       (when-let [branch (or (not-empty (get env "GITHUB_REF_NAME"))
                             (first-line app-dir ["git" "rev-parse" "--abbrev-ref" "HEAD"]))]
         (if (re-find proposal-re branch) (integration-branch app-dir env) branch)))))

(defn in-ci? "Is it run by GitHub Actions?" [] (= "true" (System/getenv "GITHUB_ACTIONS")))

(defn check
  "Checks the dependencies of `app-dir` are as `upgrade` leaves them: hephaistox pins on their `main`, or late within the
  delay (see [[lateness]]),
  none taken from a local directory, shadow-cljs the same in npm and in clojure; and that the requirements of the
  socle its specs cite are in the `main` of the socle (`auto-build.tasks.socle`), and that its conformity registry
  to the socle is well formed (`auto-build.tasks.socle-registry`). Towards the
  integration branch of the project, `main` or `la` (`target-branch`, `integration-branch`), and towards `main`, a gap
  ends with an exit code; on another branch it is only told, so a work branch can pin a given commit or a local
  directory. The socle is not a matter of branch: in CI, a gap with it fails
  whatever the branch."
  ([printers app-dir] (check printers app-dir (target-branch app-dir) (integration-branch app-dir)))
  ([printers app-dir branch] (check printers app-dir branch enforced-branch))
  ([{:keys [normalln uri-str]
     :as printers}
    app-dir
    branch
    integration]
   (let [pins [(check-pins printers app-dir)
               (check-local-deps printers app-dir)
               (check-shadow-cljs printers app-dir)]
         socle [(socle/check printers app-dir) (socle-registry/check printers app-dir)]
         failed (some identity (concat pins socle))
         socle-failed (some identity socle)]
     (cond
       (not failed) nil
       (and socle-failed (in-ci?)) socle-failed
       (or (= enforced-branch branch) (= integration branch)) failed
       :else (do (normalln "Not blocking: the target branch is" (uri-str branch)
                           "- the dependencies must be up to date only to go to" (uri-str
                                                                                  integration))
                 nil)))))

(defn parse-antq
  "The outdated dependencies antq tells, given its `exit` code and what it prints with its edn reporter: 1 is its code
  when it finds some, not a failure. `nil` when it is no answer: not known to be up to date."
  [exit out]
  (when (#{0 1} exit)
    (let [answer (some->> (str/split-lines (str out))
                          (remove str/blank?)
                          last)]
      (if answer
        (try (let [outdated (edn/read-string {:default (fn [_ v] v)} answer)]
               (when (sequential? outdated) outdated))
             (catch Exception _ nil))
        (when (zero? exit) [])))))

(defn antq-outdated
  "The outdated dependencies antq finds in `app-dir`, the `excluded` ones left out: `{:name :version
  :latest-version}` each. Throws when antq does not answer: taken for none, every version would be adopted at once."
  [app-dir excluded]
  (let [{:keys [exit out err]}
        (p/shell {:dir (str app-dir)
                  :out :string
                  :err :string
                  :continue true}
                 (str/join " "
                           (into ["clojure" "-M:antq" "--reporter=edn" "--skip=github-action"]
                                 (map #(str "--exclude=" %) (sort excluded)))))]
    (or (parse-antq exit out)
        (throw (ex-info (str "antq does not tell the outdated dependencies: " (str/trim err))
                        {::antq true})))))

(defn too-recent
  "The `name@latest-version` of the `outdated` dependencies whose latest version is not published since 7 days
  before `now`, `published-on` giving the publication of a `name` `version`."
  [outdated published-on now]
  (->> outdated
       (remove (fn [{:keys [name latest-version]}]
                 (cooldown/old-enough? (published-on name latest-version) now)))
       (map (fn [{:keys [name latest-version]}] (str name "@" latest-version)))
       set))

(def max-versions
  "How many versions of a dependency, too recent, are left aside before the dependency itself is."
  20)

(defn cooldown-excluded
  "`excluded`, with each version too recent to adopt (socle:REQ-MAJ-007): antq then proposes the latest one old
  enough. `outdated` gives what antq finds with some exclusions, `published-on` the publication of a version. A
  dependency with more than [[max-versions]] of them is left aside whole."
  [excluded outdated published-on now]
  (loop [excluded excluded
         n 0]
    (let [recent (too-recent (outdated excluded) published-on now)]
      (cond
        (empty? recent) excluded
        (= max-versions n) (into excluded (map #(first (str/split % #"@" 2))) recent)
        :else (recur (into excluded recent) (inc n))))))

(defn security-excluded
  "`excluded`, without the version that fixes a grave advisory of the project, `needed`, for each dependency whose
  version normally chosen does not: the oldest one, too recent, that does. `kept` are the exclusions that are not a
  matter of publication, `outdated` gives what antq finds with some exclusions, `grave` the grave advisories of a `name`
  `version` with all it brings, `nil` when unknown."
  [excluded kept outdated grave needed]
  (let [chosen (into {} (map (juxt :name :latest-version)) (outdated excluded))
        recent (group-by #(first (str/split % #"@" 2))
                         (filter #(str/includes? % "@") (remove kept excluded)))]
    (reduce (fn [excluded {:keys [name version]}]
              (let [before (grave name (get chosen name version))
                    fix (when (seq before)
                          (->> (recent name)
                               (map #(second (str/split % #"@" 2)))
                               (sort steps/compare-versions)
                               (some #(when-let [after (grave name %)]
                                        (when (vulns/fixing? needed before after) %)))))]
                (cond-> excluded
                  fix (disj (str name "@" fix)))))
            excluded
            (filter #(recent (:name %)) (outdated kept)))))

(defn- upgrade-with-antq
  "[[upgrade-clojure-deps]], throwing when antq does not answer."
  [{:keys [errorln normalln subtitle]
    :as printers}
   app-dir
   security?]
  (subtitle "Upgrade clojure dependencies")
  (let [hephaistox (set (hephaistox-deps-symbols printers app-dir))
        outdated (memoize #(antq-outdated app-dir %))
        waiting (set (cooldown-excluded hephaistox
                                        outdated
                                        cooldown/maven-published-on
                                        (java.time.Instant/now)))
        excluded (if (and security? (not= waiting hephaistox))
                   (let [ignored (vulns/read-ignored app-dir)]
                     (security-excluded waiting
                                        hephaistox
                                        outdated
                                        (memoize (fn [lib version]
                                                   ;; a dependency that does not resolve alone, a git one, waits
                                                   (try
                                                     (vulns/dep-grave app-dir ignored lib version)
                                                     (catch Exception _ nil))))
                                        (vulns/project-grave app-dir ignored)))
                   waiting)
        _ (doseq [e (sort (remove excluded waiting))]
            (normalln "Security fix, adopted without waiting" cooldown/days "days:" e))
        _ (doseq [e (sort (remove hephaistox excluded))]
            (normalln "Not adopted yet, published less than" cooldown/days "days ago:" e))
        {:keys [status]} (build-cmd/printing (antq-cmd excluded) app-dir normalln errorln 10)]
    (when-not (= :success status)
      (errorln "antq failed to upgrade the dependencies")
      auto-build.os.exit-codes/general-errors)))

(defn upgrade-clojure-deps
  "Upgrades the clojure dependencies of `app-dir` with antq, each to its latest version published since 7 days; when
  `security?`, one whose vulnerability, critical or high, is fixed only by a more recent version goes to that version
  (socle:REQ-MAJ-007). Returns `nil` on success, an exit code otherwise."
  [{:keys [errorln]
    :as printers}
   app-dir
   security?]
  (try (upgrade-with-antq printers app-dir security?)
       (catch clojure.lang.ExceptionInfo e
         (if (::antq (ex-data e))
           (do (errorln (ex-message e) "- nothing is upgraded")
               auto-build.os.exit-codes/general-errors)
           (throw e)))))

(defn tool-fixes?
  "A `(fixes? tool version new-version)`: does `new-version` fix a critical or high vulnerability of `version`, and bring
  none? `(grave tool version)` gives those of a version."
  [grave]
  (fn [tool version new-version]
    (let [before (grave tool version)]
      (boolean (and (seq before) (vulns/fixing? before before (grave tool new-version)))))))

(defn upgrade-tools
  "Upgrades the tools of the chain only, for a project whose pins are elsewhere or that has no Clojure dependency: each to
  its latest version published since 7 days (socle:REQ-MAJ-007). Returns an exit code.

  Options:
  - `:security?`: a vulnerable tool goes at once to the version that fixes it;
  - `:chain-dir`: the directory holding `.github` and the scripts, `app-dir` by default, which holds
    `vulns-ignore.edn`."
  ([printers app-dir] (upgrade-tools printers app-dir {}))
  ([printers
    app-dir
    {:keys [chain-dir security?]
     :or {chain-dir app-dir}}]
   (let [ignored (delay (vulns/read-ignored app-dir))]
     (tool-versions/update-tool-versions
      printers
      chain-dir
      (tool-versions/latest-fetcher)
      (tool-versions/checksum-fetcher)
      (tool-versions/published-fetcher)
      (java.time.Instant/now)
      (if security?
        (tool-fixes? (memoize (fn [tool version] (vulns/tool-grave @ignored tool version))))
        (constantly false)))
     auto-build.os.exit-codes/ok)))

(defn upgrade
  "Upgrades the dependencies of `app-dir`: the hephaistox pins (`auto-build` included), then the other
  clojure dependencies, then the `shadow-cljs` npm package, then the tools of its chain ([[upgrade-tools]]). An external
  version is adopted once published since 7 days; when `security?`, a dependency or a tool that is vulnerable does not
  wait for the version that fixes it, the others do (socle:REQ-MAJ-007). Returns an exit code."
  ([printers app-dir] (upgrade printers app-dir false))
  ([printers app-dir security?]
   (or (update-pins printers app-dir)
       (upgrade-clojure-deps printers app-dir security?)
       (align-shadow-cljs printers app-dir)
       (upgrade-tools printers app-dir {:security? security?}))))
