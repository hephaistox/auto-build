(ns auto-build.project.chantier
  "The chantier mode: several projects developed together, each taking the others, and the socle, from their local clone,
  nothing being committed, pushed nor propagated.

  A chantier is declared by a file `chantier.edn`, found by going up from the directory of the project, like the one of
  the monorepo holding the clones; its paths are relative to it:

  ```clojure
  {:projects {com.github.hephaistox/auto-core \"auto_core\"
              com.github.hephaistox/landing \"landing\"}
   :socle \"auto-socle\"}
  ```

  `:branch`, optional, names the branch of the chantier, the same in every clone changed: the monorepo checks it.

  Without that file, as in CI, everything comes from GitHub. The local directories are given to `clojure` on its command
  line, `-Sdeps`: no file of a project is changed, so nothing local can be committed."
  (:require
   [auto-build.os.cmd         :as build-cmd]
   [auto-build.project.shadow :as build-shadow]
   [babashka.fs               :as fs]
   [clojure.edn               :as edn]
   [clojure.string            :as str]))

(def filename "The file declaring a chantier." "chantier.edn")

(def auto-build-lib
  "Taken by the `bb.edn` of a project, before any of its tasks runs: never among the dependencies of its `deps.edn`."
  'com.github.hephaistox/auto-build)

(def local-alias
  "The alias, given by `-Sdeps`, that takes the dependencies locally."
  :chantier/local)

(def outside
  "The environment putting a command, and those it starts, out of any chantier: what is delivered is tried on the versions
  it pins. The auto-build `bb` was made to load instead of the pinned one is left too."
  {"AUTO_BUILD_CHANTIER" "off"
   "BABASHKA_PRELOADS" ""})

(defn- outside? [] (= "off" (System/getenv "AUTO_BUILD_CHANTIER")))

(defn find-file
  "The `chantier.edn` of `dir` or of its nearest parent having one, `nil` when there is none, or [[outside]] of any."
  [dir]
  (when-not (outside?)
    (->> (fs/canonicalize dir)
         (iterate fs/parent)
         (take-while some?)
         (map #(fs/path % filename))
         (filter fs/regular-file?)
         first
         (#(some-> %
                   str)))))

(defn- invalid [file why] (throw (ex-info (str "`" file "` is not valid: " why) {:file file})))

(defn- local-dir
  "The absolute directory `path`, relative to the one of `file`; throws if it does not exist: falling back on GitHub
  would let believe the local code is tried."
  [file path]
  (when-not (string? path) (invalid file (str "a path is expected, not `" (pr-str path) "`")))
  (let [dir (fs/path (fs/parent file) path)]
    (when-not (fs/directory? dir) (invalid file (str "there is no directory `" dir "`")))
    (str (fs/canonicalize dir))))

(defn- branch-name?
  "Is `branch` a name git accepts, with letters, digits and `. _ / -` only?"
  [branch]
  (and (string? branch)
       (re-matches #"[\p{L}\p{N}_][\p{L}\p{N}._/-]*" branch)
       (not (re-find #"\.\.|//|/\.|[./]$|\.lock(/|$)" branch))))

(defn read-file
  "The chantier the file `file` declares: `{:file :projects {lib dir} :socle dir :branch name}`, its directories
  absolute, `:socle` and `:branch` absent when it does not give them. Throws when it is not valid."
  [file]
  (let [{:keys [projects socle branch]
         :as content}
        (try (edn/read-string (slurp file)) (catch Exception e (invalid file (ex-message e))))]
    (when-not (and (map? content) (seq content)) (invalid file "a map is expected"))
    (when-let [unknown (seq (remove #{:branch :projects :socle} (keys content)))]
      (invalid file (str "unknown " (str/join ", " unknown))))
    (when-not (and (or (nil? projects) (map? projects)) (every? qualified-symbol? (keys projects)))
      (invalid file "`:projects` maps the coordinate of each project to its directory"))
    (when-not (or (nil? branch) (branch-name? branch))
      (invalid file (str "`:branch` is the name of a branch, not `" (pr-str branch) "`")))
    (cond-> {:file file
             :projects (update-vals projects #(local-dir file %))}
      socle (assoc :socle (local-dir file socle))
      branch (assoc :branch branch))))

(defn chantier
  "The chantier `app-dir` is in, as [[read-file]] gives it, `nil` when it is in none."
  [app-dir]
  (some-> (find-file app-dir)
          read-file))

(def ^:private told (atom #{}))

(defn tell
  "Tells, once, what the chantier declared in `file` takes locally, `what`. On the error stream: what a task prints may be
  read by another one."
  [{:keys [file]} what]
  (let [text (str "Chantier mode (" file "): " what)]
    (when-not (@told text) (swap! told conj text) (binding [*out* *err*] (println text)))))

(defn- read-deps
  "The content of the `deps.edn` of `dir`, `nil` when it has none."
  [dir]
  (let [f (fs/path dir "deps.edn")] (when (fs/exists? f) (edn/read-string (slurp (str f))))))

(defn- deps-maps
  "The maps of dependencies of `deps-edn`, those of its aliases included."
  [deps-edn]
  (->> (cons deps-edn (vals (:aliases deps-edn)))
       (mapcat (juxt :deps :extra-deps :replace-deps :override-deps :default-deps))
       (remove nil?)))

(defn- exclusions
  "The exclusions `deps-edn` sets on `lib`: an override replaces the whole coordinate, they would be lost."
  [deps-edn lib]
  (->> (deps-maps deps-edn)
       (mapcat #(get-in % [lib :exclusions]))
       distinct
       vec))

(defn- reachable
  "The libs of `projects` the project in `app-dir` depends on, directly or through another of them. All of them when it
  meets a hephaistox lib out of the chantier: what that one depends on is not known here."
  [app-dir projects]
  (loop [[dir & dirs] [app-dir]
         found #{}]
    (if (nil? dir)
      found
      (let [libs (->> (deps-maps (read-deps dir))
                      (mapcat keys)
                      (filter #(= (namespace auto-build-lib) (namespace %)))
                      (remove (conj found auto-build-lib))
                      distinct)]
        (if (every? projects libs)
          (recur (into (vec dirs) (map projects) libs) (into found libs))
          (set (keys projects)))))))

(defn overrides
  "The local coordinate of each project of the chantier `app-dir` depends on (see [[reachable]]), `nil` when there is
  none: its commands are then unchanged."
  [app-dir {:keys [projects]}]
  (let [app-dir (str (fs/canonicalize app-dir))
        projects (dissoc projects auto-build-lib)
        deps-edn (read-deps app-dir)]
    (->> (select-keys projects (reachable app-dir projects))
         (remove (fn [[_ dir]] (= app-dir dir)))
         (map (fn [[lib dir]]
                (let [excluded (exclusions deps-edn lib)]
                  [lib
                   (cond-> {:local/root dir}
                     (seq excluded) (assoc :exclusions excluded))])))
         (into (sorted-map))
         not-empty)))

(defn- with-overrides
  "`cmd`, a `clojure` command whose first argument is `-M`, `-X` or `-A`, with or without aliases, taking `overrides`."
  [[clojure option & args] overrides]
  (when-not (re-find #"^-[MXA](:|$)" (str option))
    (throw (ex-info (str "The first argument of clojure must be -M, -X or -A, not `" option "`")
                    {:option option})))
  (into [clojure
         "-Sdeps"
         (pr-str {:aliases {local-alias {:override-deps overrides}}})
         (str option local-alias)]
        args))

(defn- used
  "The overrides of the chantier `app-dir` is in, told; `nil` when there is none."
  [app-dir]
  (when-let [c (chantier app-dir)]
    (when-let [libs (overrides app-dir c)]
      (tell c (str "dependencies in local among " (str/join ", " (map name (keys libs)))))
      libs)))

(defn clojure-cmd
  "The `clojure` command `cmd`, e.g. `[\"clojure\" \"-M:test\"]`, to run in `app-dir`: in a chantier, with its projects
  taken from their local clone; `cmd` itself otherwise. Each element is one argument: `(apply shell (clojure-cmd …))`,
  or [[tokenizable]] for `auto-build.os.cmd`."
  [app-dir cmd]
  (if-let [libs (used app-dir)]
    (with-overrides cmd libs)
    cmd))

(defn shadow-cmd
  "The command `[\"npx\" \"shadow-cljs\" & args]`, to run in `app-dir`: in a chantier, the `clojure` command npx would end
  up running, with the projects taken from their local clone; `cmd` itself otherwise. The npm launcher has no
  option for a local directory, and would hand the work to a server already started, with other dependencies."
  [app-dir [_ _ & args :as cmd]]
  (if-let [libs (used app-dir)]
    (let [aliases (get-in (edn/read-string (slurp (build-shadow/shadow-cljs-edn-filename app-dir)))
                          [:deps :aliases])
          option (str/join (cons "-A" aliases))]
      (-> ["clojure" option "-M" "-m" "shadow.cljs.devtools.cli"]
          (with-overrides libs)
          (into args)))
    cmd))

(defn tokenizable
  "`cmd` with the edn of its `-Sdeps` quoted, for `auto-build.os.cmd`, which splits the command again on its spaces."
  [cmd]
  (vec (mapcat (fn [[previous arg]] [(if (= "-Sdeps" previous) (build-cmd/quote-arg arg) arg)])
        (map vector (cons nil cmd) cmd))))

(defn socle-dir
  "The local clone of the socle in the chantier `app-dir` is in, told; `nil` when the socle is to be read on GitHub."
  [app-dir]
  (when-let [{:keys [socle]
              :as c}
             (chantier app-dir)]
    (when socle (tell c "socle in local") socle)))
