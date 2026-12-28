(ns auto-build.tasks.socle
  "The socle (hephaistox/auto-socle) holds the policies and requirements common to the projects. The specs of a
  project cite them qualified, `socle:REQ-CHD-011`, with no copy of the socle in the project. The check reads the
  `main` of the socle: each id the specs cite must be defined there (auto-build:REQ-MNT-013)."
  (:require
   [auto-build.os.cmd           :as build-cmd]
   [auto-build.os.exit-codes]
   [auto-build.project.chantier :as build-chantier]
   [babashka.fs                 :as fs]
   [clojure.string              :as str]))

(def socle-url
  "The repository of the socle, public, cloned with ssh; the CI, without key, reads it over https."
  "git@github.com:hephaistox/auto-socle.git")

(def ^:private id "[A-Z]+(?:-[A-Z]+)*-\\d+(?:-\\d+)?")

(def ^:private reference-re (re-pattern (str "socle:(" id ")")))

(def ^:private definition-re
  "An id opening a line, alone (`REQ-AFF-001 \"…\"`, `AC-901-01 \"…\"`) or after its keyword
  (`feature FEAT-901 \"…\"`)."
  (re-pattern (str "(?m)^[ \\t]*(?:[a-z-]+[ \\t]+)?(" id ")[ \\t]+\"")))

(defn references
  "The ids `text` cites as `socle:<id>`."
  [text]
  (set (map second (re-seq reference-re text))))

(defn definitions "The ids `text` defines." [text] (set (map second (re-seq definition-re text))))

(defn cited-ids
  "The ids of the socle the specs of `app-dir` cite, each with the sorted files citing it."
  [app-dir]
  (let [specs (fs/path app-dir "specs")]
    (if-not (fs/directory? specs)
      {}
      (->> (fs/glob specs "**")
           (filter fs/regular-file?)
           (mapcat (fn [f]
                     (let [file (str (fs/relativize app-dir f))]
                       (map (fn [id] [id file]) (references (slurp (str f)))))))
           (reduce (fn [acc [id file]] (update acc id (fnil conj (sorted-set)) file))
                   (sorted-map))))))

(defn socle-definitions
  "The ids the Specy files of the socle in `dir` define."
  [dir]
  (->> (fs/glob dir "**.{prd,sysreq,domain,arch,synth}")
       (mapcat #(definitions (slurp (str %))))
       set))

(defn git-lines
  [args dir]
  (let [{:keys [status out-stream]}
        (build-cmd/as-string (into ["git"] (map build-cmd/quote-arg) args) dir)]
    (when (= :success status) (vec out-stream))))

(defn clone!
  "Clones the socle at `url` in `tmp`; returns `{:dir :sha}`, `nil` if it can't be read. In a chantier holding the socle
  (`auto-build.project.chantier`), its local clone is read in place, as it is, instead of the one of [[socle-url]]."
  [url tmp app-dir]
  (let [local (when (= socle-url url) (build-chantier/socle-dir app-dir))
        dir (or local (str (fs/path tmp "socle")))]
    (when (or local (git-lines ["clone" "--quiet" url dir] app-dir))
      (when-let [sha (first (git-lines ["rev-parse" "HEAD"] dir))]
        {:dir dir
         :sha (str/trim sha)}))))

(defn warn
  "Tells `texts`, also as a warning annotation when it runs in GitHub Actions."
  [{:keys [normalln]} & texts]
  (apply normalln texts)
  ;; On a line of its own: the printers end their lines with a color reset, GitHub reads an annotation only at the
  ;; start of a line
  (when (= "true" (System/getenv "GITHUB_ACTIONS"))
    (println (str "\n::warning::" (str/join " " texts)))))

(defn check
  "Returns an exit code if an id the specs of `app-dir` cite as `socle:<id>` is not defined in the `main` of the
  socle, or if the socle can't be read, nothing being then checked; `nil` otherwise. A project
  citing nothing does not read the socle."
  ([printers app-dir] (check printers app-dir socle-url))
  ([{:keys [errorln normalln subtitle uri-str]} app-dir url]
   (subtitle "Check the socle: the requirements cited are in its main")
   (let [cited (cited-ids app-dir)]
     (if (empty? cited)
       (do (normalln "No reference to the socle") nil)
       (let [tmp (fs/create-temp-dir)]
         (try (if-let [socle (clone! url tmp app-dir)]
                (let [defined (socle-definitions (:dir socle))
                      missing (remove (comp defined key) cited)]
                  (if (seq missing)
                    (do (doseq [[id files] missing]
                          (errorln (uri-str (str "socle:" id))
                                   "is cited in" (str/join ", " files)
                                   "but is not in the main of the socle" (uri-str (:sha socle))))
                        auto-build.os.exit-codes/general-errors)
                    (do (normalln (count cited)
                                  "requirement(s) of the socle cited, all in its main")
                        nil)))
                (do (errorln "Can't read" (uri-str url) "- the socle is not checked")
                    auto-build.os.exit-codes/general-errors))
              (finally (fs/delete-tree tmp))))))))
