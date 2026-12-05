(ns auto-build.tasks.repl-fe
  (:require
   [auto-build.os.cli-opts    :as build-cli-opts]
   [auto-build.os.cmd         :as build-cmd]
   [auto-build.project.shadow :as build-shadow]
   [babashka.process          :as p]))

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

(defn repl-fe*
  [{:keys [normalln]} app-dir repl-aliases]
  (let [cmd (build-shadow/watch-cmd repl-aliases)]
    (normalln "Execute" (build-cmd/to-str cmd))
    (-> (apply p/shell
               {:continue true
                :dir app-dir}
               cmd)
        :exit)))

(defn repl-fe
  [{:keys [title]
    :as printers}
   app-dir
   current-task
   repl-aliases]
  (if-let [exit-code (build-cli-opts/enter cli-opts current-task)]
    exit-code
    (let [title-msg (str "Start cljs repl - aliases " repl-aliases)]
      (title title-msg)
      (repl-fe* printers app-dir repl-aliases))))
