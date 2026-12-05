(ns auto-build.tasks.cljs-node-test
  (:require
   [auto-build.os.cli-opts    :as build-cli-opts]
   [auto-build.os.cmd         :as    build-cmd
                              :refer [execute-if-success]]
   [auto-build.os.exit-codes  :as build-exit-codes]
   [auto-build.os.filename    :refer [absolutize]]
   [auto-build.project.shadow :as build-shadow]
   [clojure.string            :as str]))

; ********************************************************************************
; *** Task setup
; ********************************************************************************

(defn cli-opts
  [deps-test-alias aliases-defined]
  (-> []
      (concat build-cli-opts/help-options build-cli-opts/verbose-options)
      build-cli-opts/parse-cli-args
      (build-cli-opts/parse-argument-list deps-test-alias aliases-defined)))

; ********************************************************************************
; *** Private
; ********************************************************************************

(defn- aliases-in-shadow
  [{:keys [errorln uri-str]
    :as printers}
   app-dir
   target-type]
  (let [{:keys [status edn dir]} (build-shadow/read printers app-dir)]
    (if-not (= :success status)
      (do (errorln (uri-str build-shadow/shadow-cljs-edn-filename)
                   "file is invalid in dir"
                   (-> dir
                       absolutize
                       uri-str))
          nil)
      (-> (filter #(= target-type (:target (second %))) (:builds edn))
          (update-keys name)))))

; ********************************************************************************
; *** Task code
; ********************************************************************************

(defn release-cmd
  "Compiles the test builds `aliases`. `:autorun` is switched off: the tests are run by `run-cmd`,
  as shadow-cljs exits with 0 even when the tests it autoruns fail. The option is quoted for the command
  tokenizer and keeps its space, so that npx quotes it in turn for the shell it runs shadow-cljs in."
  [aliases]
  ["npx" "shadow-cljs" "release" (str/join ":" aliases) "--config-merge" "'{:autorun false}'"])

(defn run-cmd
  "Runs the compiled tests of a build: node exits with a non zero code when a test fails."
  [{:keys [output-to]
    :as _build}]
  ["node" output-to])

(defn cljs-node-test*
  "Compiles the test builds of `valid-args`, then runs each of them with node. `builds` maps a build
  name to its shadow-cljs definition."
  [{:keys [uri-str]
    :as printers}
   app-dir
   {:keys [valid-args]
    :as _cli-opts}
   builds
   verbose]
  (let [aliases valid-args
        text-aliases (->> aliases
                          (mapv uri-str)
                          (str/join ", "))]
    (reduce (fn [res alias]
              (execute-if-success res
                                  printers
                                  app-dir
                                  verbose
                                  (run-cmd (get builds alias))
                                  (str "Run cljs tests of " (uri-str alias))
                                  (str "cljs tests of " (uri-str alias) " have failed")
                                  (keyword (str "run-" alias))))
            (execute-if-success {:status :success}
                                printers
                                app-dir
                                verbose
                                (release-cmd aliases)
                                (str "Build cljs release for aliases " text-aliases)
                                (str "Build cljs release for aliases " text-aliases " has failed")
                                :build-cljs-aliases)
            aliases)))


(defn cljs-node-test
  "Remove file from `filepaths` and directories from `dirs`"
  [{:keys [title]
    :as printers}
   app-dir
   current-task
   test-definitions]
  (if-let [aliases-in-deps-edn (aliases-in-shadow printers app-dir :node-test)]
    (let [cli-opts (cli-opts test-definitions (keys aliases-in-deps-edn))
          verbose (get-in cli-opts [:options :verbose])]
      (if-let [exit-code (build-cli-opts/enter-args-in-a-list cli-opts
                                                              current-task
                                                              "TEST-ALIASES"
                                                              test-definitions)]
        exit-code
        (let [title-msg "cljs-test of"]
          (title title-msg)
          (-> (cljs-node-test* printers app-dir cli-opts aliases-in-deps-edn verbose)
              (build-cmd/status-to-exit-code printers title-msg)))))
    build-exit-codes/invalid-state))
