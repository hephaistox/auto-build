(ns auto-build.tasks.socle-proof
  "The proof (`:preuve`) of a requirement held, in the registry of a project to the socle: a test, a step of the
  chain, a setting or a file that exists and shows it, or the date of a rereading and what it covered
  (socle:REQ-DPT-012).

  A proof is a text: the files and the tests it names are recognized by their form, `src/a/b.clj`, `release.yml`,
  `a-test/b-test`, `a_test.clj:b-test`. A file may be named by the end of its path. They are looked for in the
  project, in the socle, and in the version of auto-build that runs, whose tests prove what its tasks do."
  (:require
   [auto-build.tasks.socle :as socle]
   [babashka.fs            :as fs]
   [clojure.java.io        :as io]
   [clojure.string         :as str])
  (:import (java.util.regex Pattern)))

;; ********************************************************************************
;; *** Form
;; ********************************************************************************

(defn flaw
  "Why `proof` does not prove a requirement held, whatever it names, `nil` when it may."
  [proof]
  (cond
    (or (not (string? proof)) (str/blank? proof)) "a :tenue gives its :preuve"
    (and (re-find #"(?iu)\brelecture" proof) (not (re-find #"\b\d{4}-\d{2}-\d{2}\b" proof)))
    "its :preuve is a rereading without its date (yyyy-mm-dd)"))

;; ********************************************************************************
;; *** What a proof names
;; ********************************************************************************

(def ^:private file-re
  "A file, not one of a pattern (`*_test.clj`, `footer.{fr,en}.html`), not a host (`w3.org`)."
  (re-pattern
   (str
    "(?<![\\w./*{}<>@-])"
    "((?:\\./)?[\\w.][\\w./-]*\\.(?:clj[cs]?|bb|edn|ya?ml|sh|env|md|html|m?js|json|css|sql|png|svg"
    "|sysreq|prd|domain|arch|synth|toml|xml|txt)"
    "|(?:[\\w.-]+/)*[A-Z][\\w-]*\\.org)" "(?![\\w*{-]|\\.\\w)")))

(def ^:private var-chars "[\\w?!*<>=+'-]+")

(def ^:private test-re
  "A test, by its namespace (`a.b-test/c`) or by its file (`a/b_test.clj:c`, `a/b_test.clj/c`)."
  (re-pattern (str "(?<![\\w./*-])(?:([\\w.-]+-test)/|([\\w./-]*_test\\.clj[cs]?)[:/])("
                   var-chars
                   ")(?!\\.\\w|/)")))

(def ^:private not-files "What has the form of a file and is not one." #{"Node.js"})

(defn cited
  "The files and the tests `proof` names: `{:files [path] :tests [{:cited :file :var}]}`; the `:file` of a test named
  by its namespace has no extension."
  [proof]
  (let [text (str/replace proof #"https?://\S+" " ")]
    {:files (->> (re-seq file-re text)
                 (map (comp #(str/replace % #"^\./" "") second))
                 (remove not-files)
                 distinct
                 vec)
     :tests (->> (re-seq test-re text)
                 (map (fn [[whole ns-name file var-name]]
                        {:cited whole
                         :file (or file
                                   (-> ns-name
                                       (str/replace "." "/")
                                       (str/replace "-" "_")))
                         :var var-name}))
                 distinct
                 vec)}))

(defn names-another-project?
  "Whether `proof` names a project other than `project` whose files are not at hand: what it names may be there."
  [project proof]
  (let [normalize #(str/replace (str/lower-case %) "_" "-")]
    (->> (re-seq #"(?i)(?<![\w./-])(?:hephaistox/([\w-]+)|(auto-[a-z]+(?:-[a-z]+)*|vigie))" proof)
         (map (fn [[_ repository named]] (normalize (or repository named))))
         (remove (hash-set "auto-build" (normalize project)))
         seq
         boolean)))

;; ********************************************************************************
;; *** What exists
;; ********************************************************************************

(def ^:private auto-build-dir
  "The directory of the version of auto-build that runs, `nil` when it is not read from a directory."
  (delay (when-let [url (io/resource "auto_build/tasks/socle_proof.clj")]
           (when (= "file" (.getProtocol url))
             ;; <dir>/src/auto_build/tasks/socle_proof.clj
             (str (nth (iterate fs/parent (fs/absolutize (fs/path (io/file url)))) 4))))))

(defn- kept-files
  "The files of the repository `dir`, ignored ones excluded, `nil` when git does not read it."
  [dir]
  (socle/git-lines ["-c" "core.quotePath=false" "ls-files" "-co" "--exclude-standard"] dir))

(defn- walked-files
  "The files under `dir`, without git: a dependency has no repository of its own."
  [dir]
  (->> (fs/glob dir "**" {:hidden true})
       (filter fs/regular-file?)
       (map #(str (fs/relativize dir %)))
       (remove #(str/starts-with? % ".git/"))))

(defn sources
  "Where what a proof of `app-dir` names is looked for, as `[dir files]` pairs: the project, the socle in
  `socle-dir`, auto-build. `nil` when the files of the project can't be read: nothing can then be said missing."
  [app-dir socle-dir]
  (when-let [files (kept-files app-dir)]
    (let [auto-build @auto-build-dir]
      (cond-> [[(str app-dir) files] [(str socle-dir) (kept-files socle-dir)]]
        (and auto-build (not= (str (fs/canonicalize app-dir)) (str (fs/canonicalize auto-build))))
        (conj [auto-build (walked-files auto-build)])))))

(defn- ends-with-path? [file path] (or (= file path) (str/ends-with? file (str "/" path))))

(defn- file-exists?
  [sources path]
  (some (fn [[_ files]] (some #(ends-with-path? % path) files)) sources))

(defn- test-exists?
  [sources
   {:keys [file]
    var-name :var}]
  (let [paths (if (re-find #"\.clj[cs]?$" file) [file] (map #(str file %) [".clj" ".cljc" ".cljs"]))
        definition (re-pattern (str "\\([^\\s()]*(?:def|test)[^\\s()]*\\s+(?:\\^\\S+\\s+)*"
                                    (Pattern/quote var-name)
                                    "(?=[\\s)])"))]
    (some (fn [[dir files]]
            (some (fn [f]
                    (and (some #(ends-with-path? f %) paths)
                         (fs/regular-file? (fs/path dir f))
                         (re-find definition (slurp (str (fs/path dir f))))))
                  files))
          sources)))

(defn- built?
  "Whether git ignores `path` in `app-dir`: a file built, that the repository does not keep."
  [app-dir path]
  (boolean (seq (socle/git-lines ["check-ignore" path] app-dir))))

(defn missing
  "What `proof`, in the registry of `app-dir`, names and none of `sources` has: files, then tests. A proof naming
  another project is not told: its files are not at hand."
  [app-dir sources proof]
  (if (or (nil? sources)
          (not (string? proof))
          (names-another-project? (str (fs/file-name (fs/canonicalize app-dir))) proof))
    []
    (let [{:keys [files tests]} (cited proof)]
      (vec (concat (remove #(or (file-exists? sources %) (built? app-dir %)) files)
                   (map :cited (remove #(test-exists? sources %) tests)))))))
