(ns auto-build.project.cfg-mgt
  "Configuration management utilities"
  (:require
   [auto-build.os.cmd :refer [as-string]]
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
      {:git-status (:out-stream (as-string ["git" "status" "-s"] dir))
       :app-dir dir
       :actual-branch (first-line ["git" "rev-parse" "--abbrev-ref" "HEAD"])
       :actual-sha (first-line ["git" "rev-parse" "HEAD"])})))

(defn git-data
  "Same as `git-subdir-data`, for `dir` the root of a git repo only: `nil` otherwise."
  [dir]
  (when (is-git-repo? dir) (git-subdir-data dir)))

(comment
  (git-data "auto_build")
  (-> ["git" "status" "-s"]
      (as-string "landing")
      :out-stream)
  (println "In dir" "landing"
           "These are the status:" (-> ["git" "status" "-s"]
                                       (as-string "landing")
                                       :out-stream))
  ;
)

(defn local-repos
  "List of project directories containing repos.

  A local repo is a subdirectory, that contains a `.git` folder."
  [dir]
  (->> (fs/list-dir dir)
       (filter fs/directory?)
       (map #(let [dir (-> %
                           fs/components
                           last
                           str)]
               dir))
       (filter is-git-repo?)))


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
