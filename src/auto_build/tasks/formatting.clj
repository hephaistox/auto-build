(ns auto-build.tasks.formatting
  (:refer-clojure :exclude [format])
  (:require
   [auto-build.code.formatter :as build-formatter]
   [auto-build.code.web       :as build-web]
   [auto-build.os.cli-opts    :as build-cli-opts]
   [auto-build.os.cmd         :as    build-cmd
                              :refer [execute-if-success]]))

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

(defn format*
  "Formats the Clojure code of `app-dir`, then what `web` declares, see `auto-build.code.web`."
  [printers app-dir web]
  (let [formatter-setup (build-formatter/formatter-setup printers)]
    (when (= (:status formatter-setup) :success)
      (-> {:status :success}
          (execute-if-success
           printers
           app-dir
           verbose
           ["fd" "-e" "clj" "-e" "cljc" "-e" "cljs" "-e" "edn" "-x" "zprint" "-w"]
           "Format all files"
           "Error during formatting"
           nil)
          (build-web/run printers app-dir verbose web build-web/format-cmds)))))

(defn format
  "Formats the Clojure code of the project.

  `web`, optional, declares the JavaScript, style sheets, html pages and shell scripts to format too:
  `{:paths [\"src\" \"tools\"] :exclude [\"src/vendor/**\"]}`, see `auto-build.code.web`."
  ([printers app-dir current-task] (format printers app-dir current-task nil))
  ([{:keys [title]
     :as printers}
    app-dir
    current-task
    web]
   (if-let [exit-code (build-cli-opts/enter cli-opts current-task)]
     exit-code
     (let [title-msg "Formatting"]
       (title title-msg)
       (-> (format* printers app-dir web)
           (build-cmd/status-to-exit-code printers title-msg))))))
