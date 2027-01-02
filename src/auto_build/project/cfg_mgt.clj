(ns auto-build.project.cfg-mgt
  "Configuration management utilities"
  (:require
   [auto-build.os.cmd :refer [as-string]]
   [auto-build.os.git :as git]
   [babashka.fs       :as fs]
   [clojure.string    :as str]))

(defn is-git-repo?
  "Returns `true` if `dir` is a directory containing a git repo"
  [dir]
  (every? true? ((juxt fs/exists? fs/directory?) (fs/file dir ".git"))))

(defn git-subdir-data
  "Returns a map of `git` informations of `dir`, a directory of a git repo (its root or a subdirectory), `nil` if
  `dir` is not an existing directory:
  - `:git-status` the lines of `git status -s`
  - `:app-dir`
  - `:actual-branch`
  - `:actual-sha`"
  [dir]
  (when (and (fs/exists? dir) (fs/directory? dir))
    (let [first-line #(-> %
                          (as-string dir)
                          :out-stream
                          first)]
      {:git-status (:out-stream (as-string (git/cmd "status" "-s") dir))
       :app-dir dir
       :actual-branch (first-line (git/cmd "rev-parse" "--abbrev-ref" "HEAD"))
       :actual-sha (first-line (git/cmd "rev-parse" "HEAD"))})))

(defn git-data
  "Same as `git-subdir-data`, for `dir` the root of a git repo only: `nil` otherwise."
  [dir]
  (when (is-git-repo? dir) (git-subdir-data dir)))

(comment
  (git-data "auto_build")
  (-> (git/cmd "status" "-s")
      (as-string "landing")
      :out-stream)
  (println "In dir" "landing"
           "These are the status:" (-> (git/cmd "status" "-s")
                                       (as-string "landing")
                                       :out-stream))
  ;
)

(defn local-repos
  "Names of the subdirectories of `dir` containing a git repo (a `.git` folder), sorted."
  [dir]
  (->> (fs/list-dir dir)
       (filter #(and (fs/directory? %) (is-git-repo? (str %))))
       (map fs/file-name)
       sort))


(comment
  (local-repos ".")
  ;
)

;; ********************************************************************************
;;
;; ********************************************************************************

(defn extract-project
  "Extract the project name from the project symbol (or string), e.g. `auto-web` for
  `com.github.hephaistox/auto-web`."
  [app-symbol]
  (->> app-symbol
       str
       (re-find #"(.*)/(.*)")
       last))

(defn project-dir
  "The directory name of the project named `app-name`, e.g. `auto_web` for `auto-web`."
  [app-name]
  (str/replace app-name #"-" "_"))

(comment
  (extract-project "com.github.hephaistox/auto-web")
  (project-dir "auto-web")
  ;;
)
