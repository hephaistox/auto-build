(ns auto-build.tasks.copy
  "Copy files from a reference.

  Assume the repository is copied locally, at the right expected commit, under `..` directory."
  (:require
   [auto-build.os.cli-opts     :as build-cli-opts]
   [auto-build.os.cmd          :refer [muted]]
   [auto-build.project.cfg-mgt :refer [extract-project project-dir]]
   [babashka.fs                :as fs]
   [clojure.edn                :as edn]
   [clojure.string             :as str]))

(def cli-opts
  (-> build-cli-opts/help-options
      build-cli-opts/parse-cli-args))

(defn- env-key
  "The variable the `line` of an env file sets, `nil` when none."
  [line]
  (second (re-find #"^\s*([A-Za-z_][A-Za-z0-9_]*)=" line)))

(defn own-lines
  "The lines of the env file `text` setting a variable that `source` does not, each after the comments just above it."
  [source text]
  (let [shared (set (str/split-lines source))
        shared-keys (set (keep env-key shared))]
    (loop [[line & more :as lines] (str/split-lines text)
           comments []
           own []]
      (if (empty? lines)
        own
        (let [k (env-key line)]
          (cond
            (and k (not (shared-keys k))) (recur more
                                                 []
                                                 (-> own
                                                     (into comments)
                                                     (conj line)))
            (and (str/starts-with? (str/triml line) "#") (not (shared line)))
            (recur more (conj comments line) own)
            :else (recur more [] own)))))))

(defn merge-env
  "The env file `source`, followed by what only the present one, `text`, sets."
  [source text]
  (let [own (own-lines source text)]
    (if (empty? own) source (str (str/trimr source) "\n" (str/join "\n" own) "\n"))))

(defn- copy-file
  "Copies `src` into `dst`: an env file already there keeps the variables only it sets. Returns whether it did."
  [src dst]
  (some-> (fs/parent dst)
          fs/create-dirs)
  (if (and (str/ends-with? dst ".env") (fs/regular-file? dst))
    (do (spit dst (merge-env (slurp src) (slurp dst))) true)
    (= :success (:status (muted ["cp" "-fr" src dst] ".")))))

(defn run
  "Task copying files as defined in `copy-filename`; an env file (`.github/tool-versions.env`) keeps the variables that
  only the project sets. Returns an exit code when the options are wrong or the help is
  asked."
  [{:keys [title normalln errorln uri-str subtitle]
    :as _printers}
   copy-filename]
  (if-let [exit-code (build-cli-opts/enter cli-opts (build-cli-opts/current-task))]
    exit-code
    (when-let [raw-content
               (try (slurp copy-filename)
                    (catch Exception _ (errorln "File" (uri-str copy-filename) "not found") nil))]
      (when-let [content (try (edn/read-string raw-content)
                              (catch Exception e
                                (errorln "File" (uri-str copy-filename) "is not a valid edn")
                                (normalln e)
                                nil))]
        (title "Read" (uri-str copy-filename))
        (doseq [[alias {:keys [files]}] content]
          (let [app-dir (str "../"
                             (-> alias
                                 str
                                 extract-project
                                 project-dir))]
            (subtitle "Copy from alias" alias "in dir" (uri-str app-dir))
            (doseq [file files]
              (let [src-filename (str app-dir "/" (if (string? file) file (first file)))
                    dst (if (string? file) file (second file))]
                (if (and (fs/exists? src-filename) (copy-file src-filename dst))
                  (normalln "Copy file" (uri-str src-filename) "into" (uri-str dst))
                  (errorln "Error when copying file" (uri-str src-filename)
                           "into" (uri-str dst)))))))))))
