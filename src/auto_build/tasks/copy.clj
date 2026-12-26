(ns auto-build.tasks.copy
  "Copy files from a reference.

  Assume the repository is copied locally, at the right expected commit, under `..` directory."
  (:require
   [auto-build.os.cli-opts     :as build-cli-opts]
   [auto-build.os.cmd          :refer [muted]]
   [auto-build.os.exit-codes   :as build-exit-codes]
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

(defn- fail!
  "Ends the task in failure, telling `texts`. Thrown, not returned as an exit code: the tasks of the projects do not read
  what [[run]] returns, and a copy that did nothing would look done."
  [& texts]
  (throw (ex-info (str/join " " texts) {:babashka/exit build-exit-codes/general-errors})))

(defn- read-copy-file
  "The content of `copy-filename`; ends the task when it is missing or invalid."
  [{:keys [errorln normalln uri-str]} copy-filename]
  (let [raw-content (try (slurp copy-filename)
                         (catch Exception _
                           (errorln "File" (uri-str copy-filename) "not found")
                           (fail! "Nothing copied:" copy-filename "not found")))]
    (try (edn/read-string raw-content)
         (catch Exception e
           (errorln "File" (uri-str copy-filename) "is not a valid edn")
           (normalln e)
           (fail! "Nothing copied:" copy-filename "is not a valid edn")))))

(defn run
  "Task copying files as defined in `copy-filename`; an env file (`.github/tool-versions.env`) keeps the variables that
  only the project sets. Every file is tried, then the task fails when one is not copied. Returns an exit code when the
  options are wrong or the help is asked."
  [{:keys [title normalln errorln uri-str subtitle]
    :as printers}
   copy-filename]
  (if-let [exit-code (build-cli-opts/enter cli-opts (build-cli-opts/current-task))]
    exit-code
    (let [content (read-copy-file printers copy-filename)
          failed (atom [])]
      (title "Read" (uri-str copy-filename))
      (doseq [[alias {:keys [files]}] content]
        (let [app-dir (str "../"
                           (-> alias
                               str
                               extract-project
                               project-dir))]
          (subtitle "Copy from alias" alias "in dir" (uri-str app-dir))
          (when-not (fs/directory? app-dir) (errorln "No directory" (uri-str app-dir)))
          (doseq [file files]
            (let [src-filename (str app-dir "/" (if (string? file) file (first file)))
                  dst (if (string? file) file (second file))]
              (if (and (fs/exists? src-filename) (copy-file src-filename dst))
                (normalln "Copy file" (uri-str src-filename) "into" (uri-str dst))
                (do (swap! failed conj src-filename)
                    (errorln "Error when copying file" (uri-str src-filename)
                             "into" (uri-str dst))))))))
      (when-let [files (seq @failed)]
        (fail! (count files) "file(s) not copied:" (str/join ", " files))))))
