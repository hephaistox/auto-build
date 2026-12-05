(ns auto-build.project.shadow
  (:refer-clojure :exclude [read])
  (:require
   [auto-build.os.edn-utils :as build-edn-utils]
   [auto-build.os.filename  :as build-filename]))

(defn shadow-cljs-edn-filename
  "The path of `shadow-cljs.edn` in `app-dir`."
  [app-dir]
  (build-filename/create-file-path app-dir "shadow-cljs.edn"))

(defn read
  "Returns a map with
  * `:filepath`
  * `:afilepath`
  * `:raw-content` if file can be read.
  * `:invalid?` is boolean
  * `:exception` if something wrong happened.
  * `:edn` if the translation is succesful."
  [printers app-dir]
  (->> app-dir
       shadow-cljs-edn-filename
       (build-edn-utils/read-edn printers)))

(defn watch-cmd
  "Command watching the shadow-cljs `builds`, recompiling them at each change."
  [builds]
  (into ["npx" "shadow-cljs" "watch"] builds))

(defn builds-of-target
  "Returns the builds of `shadow-cljs.edn` in `app-dir` whose target is `target-type` (e.g. `:node-test`), as a map
  from build name (a string) to its definition. Returns `nil` and prints an error if the file can't be read."
  [{:keys [errorln uri-str]
    :as printers}
   app-dir
   target-type]
  (let [{:keys [status edn]} (read printers app-dir)]
    (if-not (= :success status)
      (do (errorln (uri-str (shadow-cljs-edn-filename app-dir)) "file is invalid") nil)
      (->> (:builds edn)
           (filter #(= target-type (:target (second %))))
           (into {})
           (#(update-keys % name))))))

(defn write-edn
  "Returns
  * `:filepath` as given as a parameter
  * `:afilepath` file with absolute path
  * `:status` is `:success` or `:fail`
  * `:raw-content`
  * `:exception` (only if `:status` is `:fail`)"
  [printers app-dir content]
  (build-edn-utils/write-edn (shadow-cljs-edn-filename app-dir) printers content))
