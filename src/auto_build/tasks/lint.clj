(ns auto-build.tasks.lint
  (:require
   [auto-build.code.web    :as build-web]
   [auto-build.os.cli-opts :as build-cli-opts]
   [auto-build.os.cmd      :as    build-cmd
                           :refer [execute-if-success]]
   [clojure.string         :as str]))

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

(defn lint-cmd
  "Lint command in `paths`. If `debug?` is set, that informations are displayed."
  [debug? paths]
  (when-not (empty? paths)
    (-> (concat ["clj-kondo" "--parallel"]
                (when debug? ["--debug"])
                ["--lint"]
                (mapv #(if (string? %) % (.getFile %)) paths))
        vec)))

(defn lint*
  "Lints the `subdirs` of `app-dir` with clj-kondo, then what `web` declares, see `auto-build.code.web`, even when
  clj-kondo fails, so every defect is told at once."
  [{:keys [uri-str]
    :as printers}
   app-dir
   subdirs
   web]
  (-> {:status :success}
      (execute-if-success printers
                          app-dir
                          verbose
                          (lint-cmd verbose subdirs)
                          (->> subdirs
                               (mapv uri-str)
                               (str/join ", ")
                               (str "Lint subdirs: "))
                          "Linting has failed"
                          nil)
      (build-web/run printers app-dir verbose web build-web/lint-cmds)))

(defn lint
  "Lints the Clojure code in `subdirs`, with details in verbose mode.

  `web`, optional, declares the JavaScript, style sheets, html pages and shell scripts to lint too:
  `{:paths [\"src\" \"tools\"] :exclude [\"src/vendor/**\"]}`, see `auto-build.code.web`."
  ([printers subdirs app-dir current-task] (lint printers subdirs app-dir current-task nil))
  ([{:keys [title]
     :as printers}
    subdirs
    app-dir
    current-task
    web]
   (if-let [exit-code (build-cli-opts/enter cli-opts current-task)]
     exit-code
     (let [title-msg "Linting"]
       (title title-msg)
       (-> (lint* printers app-dir subdirs web)
           (build-cmd/status-to-exit-code printers title-msg))))))
