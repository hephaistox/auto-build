(ns auto-build.tasks.web.prod-build
  "Move the web app to production"
  (:require
   [auto-build.os.cli-opts    :as build-cli-opts]
   [auto-build.os.cmd         :as    build-cmd
                              :refer [execute-if-success execute-whateverstatus]]
   [auto-build.os.exit-codes  :as build-exit-codes]
   [auto-build.tasks.delivery :as delivery]))

;; ********************************************************************************
;; *** Task setup
;; ********************************************************************************

(def cli-opts
  (-> (concat build-cli-opts/help-options build-cli-opts/verbose-options)
      build-cli-opts/parse-cli-args))

(def verbose (get-in cli-opts [:options :verbose]))

;; ********************************************************************************
;; *** Task code
;; ********************************************************************************

(defn build*
  "Builds the web application: frontend release of `fe-app-names` (when given), uberjar built with the
  `uberjar-aliases` (called with -T) in `target-dir`, committed in a local repo whose remote is `repo-url`."
  [{:keys [uri-str]
    :as printers}
   app-dir
   uberjar-aliases
   fe-app-names
   repo-url
   target-dir]
  (cond-> {:status :success}
    true (execute-if-success printers
                             app-dir
                             verbose
                             ["rm" "-fr" "resources/public/js/compiled" "target"]
                             "Clean previous frontend build"
                             "Error during target directory cleaning"
                             :clean-dir)
    fe-app-names (execute-whateverstatus
                  printers
                  app-dir
                  verbose
                  (concat ["npx" "shadow-cljs" "release"] fe-app-names)
                  (str "Build " (uri-str fe-app-names) " frontend in production mode")
                  (str "Frontend building of " (uri-str fe-app-names) " has failed")
                  :git-status)
    true (execute-if-success printers
                             app-dir
                             verbose
                             ["rm" "-fr" target-dir]
                             "Clean previous build"
                             "Error during target directory cleaning"
                             :clean-dir)
    true (execute-if-success
          printers
          app-dir
          verbose
          ["clojure" (apply str "-T" uberjar-aliases) :production-dir (str "'\"" target-dir "\"'")]
          "Build uberjar"
          "Error during uberjar creation"
          :create-uberjar)
    true (delivery/local-repo printers target-dir verbose repo-url)))

(defn missing-repo-url
  "Tells the repository url is missing from the environment variable `env-varname`, without printing any url.
  Returns the exit code."
  [errorln env-varname]
  (errorln
   (str "For security reasons, the repo url should be set as a system environment variable named `"
        env-varname
        "`"))
  build-exit-codes/invalid-state)

(defn build
  "Task building the web application in production mode, ready to be pushed, without pushing it.

  `uberjar-aliases` is a string of keywords assembled to build the jar (called with -T), `fe-app-names` the
  frontend builds of `shadow-cljs.edn`, `env-varname` the environment variable holding the production repository
  url. Returns an exit code."
  [{:keys [title errorln]
    :as printers}
   app-dir
   current-task
   uberjar-aliases
   fe-app-names
   env-varname
   target-dir]
  (if-let [exit-code (build-cli-opts/enter cli-opts current-task)]
    exit-code
    (if-let [repo-url (System/getenv env-varname)]
      (let [title-msg "Generate uberjar"]
        (title title-msg)
        (-> (build* printers app-dir uberjar-aliases fe-app-names repo-url target-dir)
            (build-cmd/status-to-exit-code printers title-msg)))
      (missing-repo-url errorln env-varname))))

(defn build-and-push
  "Task building the web application in production mode, as `build`, then pushing it to the production
  repository. Returns an exit code."
  [{:keys [title errorln]
    :as printers}
   app-dir
   current-task
   uberjar-aliases
   fe-app-names
   env-varname
   target-dir]
  (if-let [exit-code (build-cli-opts/enter cli-opts current-task)]
    exit-code
    (if-let [repo-url (System/getenv env-varname)]
      (let [title-msg "Generate and push uberjar"]
        (title title-msg)
        (-> (build* printers app-dir uberjar-aliases fe-app-names repo-url target-dir)
            (delivery/push printers target-dir verbose)
            (build-cmd/status-to-exit-code printers title-msg)))
      (missing-repo-url errorln env-varname))))
