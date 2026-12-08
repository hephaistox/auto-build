(ns auto-build.tasks.maintenance
  "Keeps a project's dependencies up to date, by the project itself: each hephaistox dependency it pins
  (`auto-build` in its `bb.edn`, `auto-core`, `auto-web`... in its `deps.edn` and the ones of its
  sub-projects) follows the `main` branch of its repository, its other clojure dependencies are upgraded
  with antq, and the `shadow-cljs` npm package follows the `thheller/shadow-cljs` jar."
  (:require
   [auto-build.os.cmd       :as build-cmd]
   [auto-build.os.exit-codes]
   [auto-build.project.deps :as pd]
   [babashka.fs             :as fs]
   [clojure.string          :as str]))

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

(defn check-auto-build
  "Returns `nil` if the `auto-build` pin of `app-dir` is the latest commit of auto-build `main`,
  an exit code otherwise. A project with no pin, or a local one, is not checked."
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
      :outdated (do (errorln "auto-build is pinned on"
                             (uri-str (get-in pin [:dep :git/sha]))
                             "instead of its latest commit"
                             (uri-str latest)
                             "- run `bb deps`")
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

(defn check-pins
  "Returns `nil` if every hephaistox dependency of `app-dir` is pinned on the latest commit of the `main`
  of its repository, an exit code otherwise."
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
                           :outdated (do (errorln (uri-str dep-alias)
                                                  "is pinned on"
                                                  (uri-str (:git/sha dep))
                                                  "in"
                                                  (uri-str (pin-file pin))
                                                  "instead of its latest commit"
                                                  (uri-str latest)
                                                  "- run `bb deps`")
                                         :failed)
                           nil)))
                      doall)]
    (when (seq failures) auto-build.os.exit-codes/general-errors)))

(defn update-pins
  "Pins each hephaistox dependency of `app-dir` on the latest commit of the `main` of its repository.
  Returns `nil` if it is done or not needed, an exit code otherwise."
  [{:keys [errorln normalln subtitle uri-str]
    :as printers}
   app-dir]
  (subtitle "Pin the hephaistox dependencies on the latest commit of their main")
  (let [failures (->> (pins-with-latest (hephaistox-pins printers app-dir) app-dir)
                      (keep (fn [{:keys [file dir path dep-alias url latest]
                                  :as pin}]
                              (case (pin-status pin latest)
                                :unknown-latest (do (errorln "Can't read the latest commit of"
                                                             (uri-str url))
                                                    :failed)
                                :outdated (do (if (= :bb file)
                                                (pd/update-bb-edn printers dir path latest)
                                                (pd/update-deps-edn printers dir path latest))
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

(defn check
  "Returns `nil` if the dependencies of `app-dir` are up to date as `upgrade` leaves them (hephaistox pins
  and shadow-cljs), an exit code otherwise."
  [printers app-dir]
  (let [pins (check-pins printers app-dir)
        shadow (check-shadow-cljs printers app-dir)]
    (or pins shadow)))

(defn upgrade-clojure-deps
  "Upgrades the clojure dependencies of `app-dir` with antq. Returns `nil` on success, an exit
  code otherwise."
  [{:keys [errorln normalln subtitle]
    :as printers}
   app-dir]
  (subtitle "Upgrade clojure dependencies")
  (let [{:keys [status]} (build-cmd/printing (antq-cmd (hephaistox-deps-symbols printers app-dir))
                                             app-dir
                                             normalln
                                             errorln
                                             10)]
    (when-not (= :success status)
      (errorln "antq failed to upgrade the dependencies")
      auto-build.os.exit-codes/general-errors)))

(defn upgrade
  "Upgrades the dependencies of `app-dir`: the hephaistox pins (`auto-build` included), then the other
  clojure dependencies, then the `shadow-cljs` npm package. Returns an exit code."
  [printers app-dir]
  (or (update-pins printers app-dir)
      (upgrade-clojure-deps printers app-dir)
      (align-shadow-cljs printers app-dir)
      auto-build.os.exit-codes/ok))
