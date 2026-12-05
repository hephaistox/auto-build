(ns auto-build.tasks.uberjar
  (:require
   [auto-build.os.cli-opts    :as build-cli-opts]
   [auto-build.os.cmd         :as    build-cmd
                              :refer [execute-if-success]]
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
  "Builds the uberjar in `target-dir` with `clojure -T:build compile-jar`, committed in a local repo."
  [printers app-dir target-dir]
  (-> {:status :success}
      (execute-if-success printers
                          app-dir
                          verbose
                          ["rm" "-fr" target-dir]
                          "Delete previous build"
                          "Error when deleting previous build"
                          :build-installation)
      (execute-if-success printers
                          app-dir
                          verbose
                          ["clojure" "-T:build" "compile-jar" ":target-dir" target-dir]
                          "Build the uberjar"
                          "Error during uberjar creation"
                          :uberjar)
      (delivery/local-repo printers target-dir verbose nil)))

;; ********************************************************************************
;; *** Task
;; ********************************************************************************

(defn uberjar
  "Task building the uberjar in `target-dir`, committed in a local repo, ready to be pushed. Returns an exit code."
  [{:keys [title]
    :as printers}
   app-dir
   target-dir]
  (if-let [exit-code (build-cli-opts/enter cli-opts (build-cli-opts/current-task))]
    exit-code
    (let [title-msg "Production mode building"]
      (title title-msg)
      (-> (uberjar* printers app-dir target-dir)
          (build-cmd/status-to-exit-code printers title-msg)))))
