(ns auto-build.tasks.steps
  "The third-party steps a project's chain calls (`uses: owner/repo@<commit> # v1.2.3`), in its workflows and its
  composite actions, and the advisories of the ecosystem « GitHub Actions » of OSV.dev that reach their version.

  A forge may not alert for a step fixed by a commit: its version is the one its comment gives. OSV.dev does not compare
  the versions of this ecosystem, it is asked for all the advisories of a step, compared here. A step whose version can't
  be read is told as not covered."
  (:require
   [auto-build.os.cmd :as build-cmd]
   [auto-build.os.git :as git]
   [babashka.fs       :as fs]
   [clojure.string    :as str]))

(def ecosystem "The steps in OSV.dev." "GitHub Actions")

(def prefix "What precedes the name of a step among the dependencies OSV.dev is asked for." "step:")

;; ********************************************************************************
;; *** Steps
;; ********************************************************************************

(def ^:private uses-re
  #"(?m)^[ \t]*(?:-[ \t]+)?uses:[ \t]*['\"]?([^\s'\"#]+)['\"]?[ \t]*(?:#[ \t]*(v\d+(?:\.\d+)*|\d+(?:\.\d+)+))?")

(defn occurrences
  "The third-party steps `text` calls: `{:step :version :uses}` each, `:step` being `owner/repo`, `:version` the one of
  its comment, else the one of its tag, `nil` when none is given. A local step is not a third party's; an image of
  Docker has no `:step`."
  [text]
  (for [[_ uses comment-version] (re-seq uses-re text)
        :when (not (str/starts-with? uses "./"))
        :let [[_ step ref] (re-matches #"([\w.-]+/[\w.-]+)(?:/[^@]*)?@(.+)" uses)
              version (or comment-version (when ref (re-matches #"v?\d{1,9}(?:\.\d+)*" ref)))]]
    {:step step
     :version (some-> version
                      (str/replace #"^v" ""))
     :uses uses}))

(defn real-dir
  "`dir`, or the directory it is a symbolic link to: a search in a link finds nothing."
  [dir]
  (if (fs/sym-link? dir) (str (fs/canonicalize dir)) dir))

(defn project-steps
  "The distinct third-party steps of the workflows and of the composite actions of `app-dir`."
  [app-dir]
  (->> [".github/workflows/*.{yml,yaml}" ".github/actions/**/action.{yml,yaml}" "action.{yml,yaml}"]
       (mapcat #(fs/glob (real-dir app-dir) %))
       (mapcat #(occurrences (slurp (str %))))
       distinct
       (sort-by :uses)))

;; ********************************************************************************
;; *** Versions
;; ********************************************************************************

(defn compare-versions
  "Compares two versions number by number, a missing number being 0: a moving tag, `4`, is the first version it names."
  [a b]
  (let [numbers #(mapv parse-long (re-seq #"\d+" %))
        [a b] [(numbers a) (numbers b)]
        size (max (count a) (count b))
        pad #(into % (repeat (- size (count %)) 0))]
    (compare (pad a) (pad b))))

(defn- in-range?
  "Is `version` reached by `events`, those of a range of an advisory? `bound`, `< 3.0.0` or `<= 3.0.0`, ends a range
  without fix."
  [version events bound]
  (let [version>= #(not (neg? (compare-versions version %)))
        events (sort-by (comp val first) compare-versions events)
        reached? (reduce (fn [reached? {:strs [introduced fixed last_affected]}]
                           (cond
                             introduced (or reached? (version>= introduced))
                             fixed (and reached? (not (version>= fixed)))
                             last_affected
                             (and reached? (not (pos? (compare-versions version last_affected))))
                             :else reached?))
                         false
                         events)
        [_ op limit] (re-matches #"\s*(<=?)\s*(\S+)\s*" (str bound))]
    (boolean (and reached?
                  (or (nil? limit)
                      (some #(contains? % "fixed") events)
                      ((if (= "<" op) neg? (complement pos?)) (compare-versions version limit)))))))

(defn affected?
  "Does `advisory`, of OSV.dev, reach the `step` at `version`?"
  [advisory step version]
  (boolean (some (fn [{:strs [package ranges versions database_specific]}]
                   (and (= ecosystem (get package "ecosystem"))
                        (= (str/lower-case step) (str/lower-case (str (get package "name"))))
                        (or (some #(zero? (compare-versions version %)) versions)
                            (some #(in-range? version
                                              (get % "events")
                                              (get database_specific
                                                   "last_known_affected_version_range"))
                                  ranges))))
                 (get advisory "affected"))))

;; ********************************************************************************
;; *** Fixes
;; ********************************************************************************

(defn tag-commits
  "The commit of each full version among the tags of `lines`, the output of `git ls-remote --tags`: `{version sha}`."
  [lines]
  (reduce (fn [acc line]
            (if-let [[_ sha version peeled]
                     (re-matches #"([0-9a-f]{40})\s+refs/tags/v?(\d+\.\d+\.\d+)(\^\{\})?" line)]
              ;; An annotated tag has a commit of its own: the peeled one is the code
              (if (or peeled (not (contains? acc version))) (assoc acc version sha) acc)
              acc))
          {}
          lines))

(defn- remote-tags
  [step]
  (let [{:keys [status out-stream]}
        (build-cmd/as-string (git/cmd "ls-remote" "--tags" (str "https://github.com/" step)) ".")]
    (when (= :success status) (tag-commits out-stream))))

(defn fixed-version
  "The first version above `version` that none of the `advisories` of the `step` reaches, among `tags`: `[version sha]`,
  `nil` when none."
  [step version advisories tags]
  (->> tags
       (filter (fn [[v]]
                 (and (pos? (compare-versions v version))
                      (not-any? #(affected? % step v) advisories))))
       (sort-by first compare-versions)
       first))

(defn fixes-markdown
  "The change each vulnerable step among `found`, `{:step [name version] :id :advisory}` each, needs, as markdown, empty
  when none; `used` are the steps of the project, `tags-of` gives the versions of a step."
  ([found used] (fixes-markdown found used remote-tags))
  ([found used tags-of]
   (str/join
    "\n"
    (for [[[step version] advisories] (sort-by key (group-by :step found))
          :let [[fixed sha] (fixed-version step version (map :advisory advisories) (tags-of step))]
          {:keys [uses]} (filter #(= [step version] [(:step %) (:version %)]) used)]
      (str "- [ ] `" uses
           "` (" version
           ") : " (str/join ", "
                            (map #(str "[" (:id %) "](https://osv.dev/vulnerability/" (:id %) ")")
                                 advisories))
           ". "
           (if fixed
             (str "À remplacer par `" (first (str/split uses #"@" 2)) "@" sha " # v" fixed "`.")
             "Aucune version corrigée n'est publiée."))))))
