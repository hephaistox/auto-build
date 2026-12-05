(ns auto-build.tasks.frontend
  (:require
   [auto-build.os.cli-opts    :as build-cli-opts]
   [auto-build.os.cmd         :as    build-cmd
                              :refer [execute-if-success]]
   [auto-build.project.shadow :as build-shadow]
   [auto-build.tasks.delivery :as delivery]))

;; ********************************************************************************
;; *** Task setup
;; ********************************************************************************

(def cli-opts
  (-> []
      (concat build-cli-opts/help-options build-cli-opts/verbose-options)
      build-cli-opts/parse-cli-args))

(def verbose (get-in cli-opts [:options :verbose]))

;; ********************************************************************************
;; *** Task code
;; ********************************************************************************

(defn uberjar*
  "Builds the uberjar of the web application in `target-dir`: npm packages, release of the shadow-cljs build
  `app-alias`, `clojure -T:uberjar`. With `repo-url`, commits it in a local repo whose remote is `repo-url`."
  ([printers app-dir app-alias target-dir] (uberjar* printers app-dir app-alias target-dir nil))
  ([printers app-dir app-alias target-dir repo-url]
   (let [shadow-cljs (build-shadow/read printers app-dir)
         shadow-output-dir (get-in shadow-cljs [:edn :builds (keyword app-alias) :output-dir])]
     (cond-> {:status :success}
       true (execute-if-success printers
                                app-dir
                                verbose
                                ["rm" "-fr" target-dir]
                                "Delete previous build"
                                "Error when deleting previous build"
                                :build-installation)
       true (execute-if-success printers
                                app-dir
                                verbose
                                ["rm" "-fr" shadow-output-dir]
                                "Delete previous js build"
                                "Error when deleting previous js build"
                                :cljs-release-clean)
       true (execute-if-success printers
                                app-dir
                                verbose
                                ["npm" "install"]
                                "Install npm packages"
                                "Error during npm packages installation"
                                :npm-installation)
       app-alias (execute-if-success printers
                                     app-dir
                                     verbose
                                     ["npx" "shadow-cljs" "release" app-alias]
                                     "Create a cljs release"
                                     "Error during creation of a cljs release"
                                     :cljs-release)
       true (execute-if-success printers
                                app-dir
                                verbose
                                ["clojure" "-T:uberjar" ":target-dir" target-dir]
                                "Build the uberjar"
                                "Error during uberjar creation"
                                :uberjar)
       repo-url (delivery/local-repo printers target-dir verbose repo-url)))))

;; ********************************************************************************
;; *** Task
;; ********************************************************************************

(defn deploy
  "Task building the uberjar of the web application and pushing it to `repo-url`. Returns an exit code."
  [{:keys [title]
    :as printers}
   app-dir
   target-dir
   app-alias
   repo-url]
  (if-let [exit-code (build-cli-opts/enter cli-opts (build-cli-opts/current-task))]
    exit-code
    (let [title-msg "Deploy to production"]
      (title title-msg)
      (-> (uberjar* printers app-dir app-alias target-dir repo-url)
          (delivery/push printers target-dir verbose)
          (build-cmd/status-to-exit-code printers title-msg)))))

(defn repl-cljs
  "Task watching the shadow-cljs build `app-alias`. Returns an exit code."
  [{:keys [title]
    :as printers}
   app-dir
   app-alias]
  (if-let [exit-code (build-cli-opts/enter cli-opts (build-cli-opts/current-task))]
    exit-code
    (let [title-msg "Local development mode building"]
      (title title-msg)
      (-> {:status :success}
          (build-cmd/execute-if-success printers
                                        app-dir
                                        verbose
                                        (build-shadow/watch-cmd [app-alias])
                                        "Watch clojurescript"
                                        "Watch of clojurescript has failed"
                                        :watch-cljs)
          (build-cmd/status-to-exit-code printers title-msg)))))

(defn uberjar
  "Task building the uberjar of the web application in `target-dir`, left locally. Returns an exit code."
  [{:keys [title]
    :as printers}
   app-dir
   target-dir
   app-alias]
  (if-let [exit-code (build-cli-opts/enter cli-opts (build-cli-opts/current-task))]
    exit-code
    (let [title-msg "Production mode building"]
      (title title-msg)
      (-> (uberjar* printers app-dir app-alias target-dir)
          (build-cmd/status-to-exit-code printers title-msg)))))
