(ns auto-build.project.deps
  "Utilities for `deps.edn` files."
  (:refer-clojure :exclude [read])
  (:require
   [auto-build.os.edn-utils :as build-edn-utils]
   [auto-build.os.filename  :as build-filename]
   [babashka.fs             :as fs]))

;; ********************************************************************************
;; Deps file manipulation
;; ********************************************************************************

(defn deps-edn-filename
  "A `deps.edn` fullname based on the `app-dir` - the directory containing the application"
  [app-dir]
  (build-filename/create-file-path app-dir "deps.edn"))

(defn read
  "Returns a map with:
  * `:filepath`
  * `:afilepath` absolute path to the file
  * `:raw-content` if file can be read
  * `:invalid?` is boolean
  * `:exception` if something wrong happened
  * `:edn` if the translation is successful"
  [printers app-dir]
  (->> app-dir
       deps-edn-filename
       (build-edn-utils/read-edn printers)))

(comment
  (deps-edn-filename ".")
  ;
  (read {:errorln println
         :uri-str #(format "`%s`" %)
         :exception-msg #(println "Error: " %)}
        ".")
  ;
)

(defn write-edn
  "Returns a map with:
  * `:filepath` as given as a parameter
  * `:afilepath` absolute path to the file
  * `:status` is `:success` or `:fail`
  * `:raw-content`
  * `:exception` (only if `:status` is `:fail`)"
  [printers app-dir content]
  (build-edn-utils/write-edn (deps-edn-filename app-dir) printers content))

(comment
  (write-edn {:errorln println
              :uri-str #(format "`%s`" %)
              :exception-msg #(println "Error: " %)}
             "monorepo"
             {:a :b})
  ;
)

;; ********************************************************************************
;; bb.edn file manipulation
;;
;; Note: `bb pins-local`/`bb pins-latest` rewrite `deps.edn` deps (discovered through the
;; dependency graph). The `auto-build` tooling is declared only in each project's
;; `bb.edn` and is not part of that graph, hence these dedicated helpers.
;; ********************************************************************************

(defn bb-edn-filename
  "A `bb.edn` fullname based on the `app-dir` - the directory containing the application"
  [app-dir]
  (build-filename/create-file-path app-dir "bb.edn"))

(defn read-bb
  "Reads the `bb.edn` of `app-dir`. Same return map as `read`."
  [printers app-dir]
  (->> app-dir
       bb-edn-filename
       (build-edn-utils/read-edn printers)))

(defn write-bb-edn
  "Writes `content` to the `bb.edn` of `app-dir`. Same return map as `write-edn`."
  [printers app-dir content]
  (build-edn-utils/write-edn (bb-edn-filename app-dir) printers content))

(defn- updated
  "What to write in the file `filedesc`, as [[read]] returns it, to assign `value` at `path`: its text where only what
  changes is written again, or its whole content when the text can't be edited; `nil` when nothing changes."
  [{:keys [status edn filedesc]} path value]
  (let [content (assoc-in edn path value)]
    (when-not (and (= :success status) (= edn content))
      (or (when (= :success status) (build-edn-utils/edit-text (:raw-content filedesc) edn content))
          content))))

(defn update-bb-edn
  "Assign `value` at path `path` for the `bb.edn` in `app-dir`, its comments and metadata kept"
  [printers app-dir path value]
  (some->> (updated (read-bb printers app-dir) path value)
           (write-bb-edn printers app-dir)))

;; ********************************************************************************
;; Manipulate dependencies
;; ********************************************************************************

(defn extract-paths-to-deps
  "List of dependencies found in the `deps` map, is a list of pair :
  * The path to the deps
  * The dependency description"
  [deps]
  (->> (map (fn [[dep-alias {:keys [extra-deps]}]] [[:aliases dep-alias :extra-deps] extra-deps])
            (:aliases deps))
       (concat {[:deps] (:deps deps)})
       vec))

(defn is-hephaistox-project?
  "Is `project-symbol` a `com.github.hephaistox` dependency?"
  [project-symbol]
  (re-find (re-pattern "com.github.hephaistox") (str project-symbol)))

(defn bb-hephaistox-deps
  "Returns the hephaistox dependencies declared in the `:deps` of the `bb.edn` of
  `app-dir` (typically the `auto-build` tooling). Each item is a map with:
  * `:dep-alias` the dependency symbol
  * `:dep` the dependency description
  * `:path` the path to the dependency in the `bb.edn`
  * `:is-local?` whether it currently targets a `:local/root`"
  [printers app-dir]
  (->> (:deps (:edn (read-bb printers app-dir)))
       (keep (fn [[dep-alias dep]]
               (when (is-hephaistox-project? dep-alias)
                 {:dep-alias dep-alias
                  :dep dep
                  :path [:deps dep-alias]
                  :is-local? (some? (:local/root dep))})))
       vec))

(defn flatten-deps
  "Returns a map for each hephaistox dependency: its `:path`, `:dep-alias`, `:dep` and `:is-local?`, and its `:dir`,
  read from `:hephaistox/dir` (plus `:hephaistox/root`) relative to `local-app-dir`, `nil` when it is not declared."
  [path-to-deps local-app-dir]
  (->> path-to-deps
       (mapcat (fn [[path dep-map]]
                 (keep (fn [[dep-alias dep]]
                         (when (is-hephaistox-project? dep-alias)
                           (let [{:hephaistox/keys [dir root]} dep]
                             {:is-local? (some? (:local/root dep))
                              :dir (when dir
                                     (-> (str (format "%s/%s" local-app-dir dir)
                                              (when root (str "/" root)))
                                         fs/normalize
                                         str))
                              :dep dep
                              :path (conj path dep-alias)
                              :dep-alias dep-alias})))
                       dep-map)))
       vec))

(comment
  (-> (read {:errorln println
             :uri-str #(format "`%s`" %)
             :exception-msg #(println "Error: " %)}
            "../auto_web/auto_web_cljc")
      :edn
      extract-paths-to-deps
      (flatten-deps "../auto_web/auto_web_cljc"))
  ;;
)

;; ********************************************************************************
;; Update dependnecies
;; ********************************************************************************

(defn update-deps-edn
  "Assign `value` at path `path` for the app in `app-dir`, its comments and metadata kept"
  [printers app-dir path value]
  (some->> (updated (read printers app-dir) path value)
           (write-edn printers app-dir)))

(comment
  (update-deps-edn {:errorln println
                    :uri-str #(format "`%s`" %)
                    :exception-msg #(println "Error: " %)}
                   "landing"
                   [:deps 'com.github.hephaistox/auto-web]
                   {:local/root "../auto_web"})
  ;
)
