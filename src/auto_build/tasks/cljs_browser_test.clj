(ns auto-build.tasks.cljs-browser-test
  (:require
   [auto-build.os.cli-opts      :as build-cli-opts]
   [auto-build.os.cmd           :as    build-cmd
                                :refer [execute-if-success]]
   [auto-build.os.exit-codes    :as build-exit-codes]
   [auto-build.project.chantier :as build-chantier]
   [auto-build.project.shadow   :as build-shadow]
   [clojure.string              :as str]))

; ********************************************************************************
; *** Task code
; ********************************************************************************

(defn watch-cmd
  "Watches the test builds `aliases`, each one an argument of shadow-cljs."
  [aliases]
  (into ["npx" "shadow-cljs" "watch"] aliases))

(defn cljs-browser-test*
  "Watches the browser test builds of `valid-args` with shadow-cljs, their tests being run in the browser."
  [{:keys [uri-str]
    :as printers}
   app-dir
   {:keys [valid-args]
    :as _cli-opts}
   verbose]
  (let [aliases valid-args
        text-aliases (->> aliases
                          (mapv uri-str)
                          (str/join ", "))]
    (-> {:status :success}
        (execute-if-success printers
                            app-dir
                            ;; A watch never ends: its output is always shown, `-v` adds the command
                            (or verbose 1)
                            (->> (watch-cmd aliases)
                                 (build-chantier/shadow-cmd app-dir)
                                 build-chantier/tokenizable)
                            (str "Watch cljs test of aliases " text-aliases)
                            (str "Watch cljs test of aliases " text-aliases " has failed")
                            :watch-cljs-aliases))))


(defn cljs-browser-test
  "Task watching the shadow-cljs builds of target `:browser-test` chosen on the command line among
  `test-definitions`. Returns an exit code."
  [{:keys [title]
    :as printers}
   app-dir
   current-task
   test-definitions]
  (if-let [aliases-in-deps-edn (build-shadow/builds-of-target printers app-dir :browser-test)]
    (let [cli-opts (build-cli-opts/parse-list-task-args test-definitions (keys aliases-in-deps-edn))
          verbose (get-in cli-opts [:options :verbose])]
      (if-let [exit-code (build-cli-opts/enter-args-in-a-list cli-opts
                                                              current-task
                                                              "TEST-ALIASES"
                                                              test-definitions)]
        exit-code
        (let [title-msg "cljs-test of"]
          (title title-msg)
          (-> (cljs-browser-test* printers app-dir cli-opts verbose)
              (build-cmd/status-to-exit-code printers title-msg)))))
    build-exit-codes/invalid-state))
