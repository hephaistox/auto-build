(ns auto-build.tasks.socle
  "The socle (hephaistox/auto-socle) holds the policies and requirements common to the applications. The specs of a
  project cite them qualified, `socle:REQ-CHD-011`; an application also takes the socle as a git submodule in
  `socle/`, pinned on a commit. The check reads the `main` of the socle: each id the specs cite must be defined there
  (auto-build:REQ-MNT-013), and a submodule behind it is told, without failing (auto-build:REQ-MNT-014)."
  (:require
   [auto-build.os.cmd :as build-cmd]
   [auto-build.os.exit-codes]
   [babashka.fs       :as fs]
   [clojure.string    :as str]))

(def socle-url
  "The repository of the socle, public, cloned with ssh; the CI, without key, reads it over https."
  "git@github.com:hephaistox/auto-socle.git")

(def submodule-path "The directory an application takes the socle in." "socle")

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

(defn- git-lines
  [args dir]
  (let [{:keys [status out-stream]}
        (build-cmd/as-string (into ["git"] (map build-cmd/quote-arg) args) dir)]
    (when (= :success status) (vec out-stream))))

(defn submodule-pin
  "The commit `app-dir` pins the socle submodule on, `nil` if it has no such submodule."
  [app-dir]
  (let [gitmodules (fs/path app-dir ".gitmodules")]
    (when (and (fs/exists? gitmodules)
               (re-find (re-pattern (str "(?m)^\\s*path\\s*=\\s*" submodule-path "\\s*$"))
                        (slurp (str gitmodules))))
      (some->> (git-lines ["ls-tree" "HEAD" submodule-path] app-dir)
               first
               (re-find #"^160000 commit ([0-9a-f]+)\t")
               second))))

(defn- clone!
  "Clones the socle at `url` in `tmp`; returns `{:dir :sha}`, `nil` if it can't be read."
  [url tmp app-dir]
  (let [dir (str (fs/path tmp "socle"))]
    (when (git-lines ["clone" "--quiet" url dir] app-dir)
      (when-let [sha (first (git-lines ["rev-parse" "HEAD"] dir))]
        {:dir dir
         :sha (str/trim sha)}))))

(defn- warn
  "Tells `texts`, also as a warning annotation when it runs in GitHub Actions."
  [{:keys [normalln]} & texts]
  (apply normalln texts)
  ;; On a line of its own: the printers end their lines with a color reset, GitHub reads an annotation only at the
  ;; start of a line
  (when (= "true" (System/getenv "GITHUB_ACTIONS"))
    (println (str "\n::warning::" (str/join " " texts)))))

(defn- check-pin
  "Tells whether the submodule pin `pin` is the `main` of the socle cloned in `socle`."
  [{:keys [normalln uri-str]
    :as printers}
   pin
   {:keys [dir sha]}]
  (if (= pin sha)
    (normalln "The socle submodule is on the main of the socle" (uri-str sha))
    (let [commits (git-lines ["log" "--format=%h %s" (str pin "..HEAD")] dir)]
      (if (nil? commits)
        (warn printers "The socle submodule is on" pin "which is not on the main of the socle," sha)
        (do
          (warn
           printers
           "The socle submodule is"
           (count commits)
           "commit(s) behind the main of the socle - read them, then `git submodule update --remote socle`:")
          (doseq [c commits] (normalln "  " c)))))))

(defn check
  "Returns an exit code if an id the specs of `app-dir` cite as `socle:<id>` is not defined in the `main` of the
  socle, `nil` otherwise. A socle submodule behind that `main` is told without failing, as is a socle that can't be
  read: nothing is then checked. A project citing nothing and with no submodule does not read the socle."
  ([printers app-dir] (check printers app-dir socle-url))
  ([{:keys [errorln normalln subtitle uri-str]
     :as printers}
    app-dir
    url]
   (subtitle "Check the socle: the requirements cited are in its main, its submodule is on it")
   (let [cited (cited-ids app-dir)
         pin (submodule-pin app-dir)]
     (if (and (empty? cited) (nil? pin))
       (do (normalln "No reference to the socle, no socle submodule") nil)
       (let [tmp (fs/create-temp-dir)]
         (try (if-let [socle (clone! url tmp app-dir)]
                (let [defined (socle-definitions (:dir socle))
                      missing (remove (comp defined key) cited)]
                  (when pin (check-pin printers pin socle))
                  (if (seq missing)
                    (do (doseq [[id files] missing]
                          (errorln (uri-str (str "socle:" id))
                                   "is cited in" (str/join ", " files)
                                   "but is not in the main of the socle" (uri-str (:sha socle))))
                        auto-build.os.exit-codes/general-errors)
                    (do (when (seq cited)
                          (normalln (count cited)
                                    "requirement(s) of the socle cited, all in its main"))
                        nil)))
                (do (warn printers "Can't read" url "- the socle is not checked") nil))
              (finally (fs/delete-tree tmp))))))))
