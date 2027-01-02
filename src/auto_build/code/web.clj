(ns auto-build.code.web
  "Formats and lints what zprint and clj-kondo do not read: the JavaScript, the style sheets, the html pages and the shell
  scripts of a project.

  The project says where they are, `{:paths [\"src\" \"tools\"] :exclude [\"src/vendor/**\"]}`, and chooses no tool:
  Biome, html-validate and shfmt, npm packages, are fixed by the `package-lock.json` in `auto_build/code/web`, and
  installed in the cache of the user at their first use. shellcheck is installed on the computer, as clj-kondo is.

  The rules are the ones of `auto_build/code/web` too. A project that needs others has its own `biome.json`, taken
  instead, or a `.htmlvalidate.json`, that completes them."
  (:require
   [auto-build.os.cmd :as build-cmd]
   [babashka.fs       :as fs]
   [clojure.java.io   :as io]
   [clojure.string    :as str]))

(def bundle-dir
  "The npm packages and the rules, in the resources of auto-build."
  "auto_build/code/web")

(def ^:private bundle-files
  ["package.json" "package-lock.json" "biome.json" "html-validate.json" "shfmt.mjs"])

(def ^:private kinds
  {"js" :script
   "mjs" :script
   "css" :style
   "html" :page
   "sh" :shell})

(defn files
  "The files of `app-dir` under `paths`, directories or files, by kind: `{:script :style :page :shell}`, relative to
  `app-dir`. Those matching a glob of `exclude`, and the npm packages, are left out."
  [app-dir {:keys [paths exclude]}]
  (let [excluded (into #{} (mapcat #(map str (fs/glob app-dir % {:hidden true}))) exclude)]
    (->> paths
         (mapcat #(let [path (fs/path app-dir %)]
                    (if (fs/directory? path) (fs/glob path "**" {:hidden true}) [path])))
         (remove fs/directory?)
         (remove #(excluded (str %)))
         (map #(str (fs/relativize app-dir %)))
         (remove #(re-find #"(^|/)(node_modules|\.git)/" %))
         distinct
         sort
         (group-by #(kinds (fs/extension %)))
         (#(dissoc % nil)))))

(defn missing-paths
  "The `:paths` of `web` that are not in `app-dir`: what they hold would not be checked, and nothing would tell it."
  [app-dir {:keys [paths]}]
  (remove #(fs/exists? (fs/path app-dir %)) paths))

(defn- bundle
  "The content of each file of [[bundle-dir]]."
  []
  (into {} (map (fn [f] [f (slurp (io/resource (str bundle-dir "/" f)))])) bundle-files))

(defn- sha256
  [text]
  (->> (.digest (java.security.MessageDigest/getInstance "SHA-256")
                (.getBytes ^String text "UTF-8"))
       (map #(format "%02x" %))
       (apply str)))

(defn install!
  "Installs the npm packages in `cache-dir`, the cache of the user by default, unless they are there already: a directory
  per content of [[bundle-dir]], so each version of auto-build finds its own. Returns `{:status :dir}`."
  ([printers] (install! printers (str (fs/xdg-cache-home "auto-build"))))
  ([printers cache-dir]
   (let [content (bundle)
         dir (fs/path cache-dir (str "web-" (subs (sha256 (pr-str (sort content))) 0 16)))]
     (if (fs/exists? dir)
       {:status :success
        :dir (str dir)}
       (let [building (do (fs/create-dirs cache-dir)
                          (fs/create-temp-dir {:dir cache-dir
                                               :prefix "web-new-"}))]
         (try (doseq [[f text] content] (spit (str (fs/path building f)) text))
              (let [{:keys [status]}
                    (build-cmd/execute-if-success
                     {:status :success}
                     printers
                     (str building)
                     false
                     ;; a refused or failed download is tried again by npm (REQ-NFR-009)
                     ["npm" "ci" "--ignore-scripts" "--no-audit" "--no-fund" "--fetch-retries=5"]
                     "Install the tools for JavaScript, style sheets, pages and shell scripts"
                     "npm could not install them"
                     :install)]
                ;; moved once complete: a run stopped in the middle, or two at once, leave no half installation
                (when (= :success status)
                  (try (fs/move building dir {:atomic-move true})
                       (catch java.io.IOException e (when-not (fs/exists? dir) (throw e)))))
                {:status status
                 :dir (str dir)})
              (finally (when (fs/exists? building) (fs/delete-tree building)))))))))

(defn- biome
  [app-dir tools-dir args files]
  (when (seq files)
    (let [own (fs/path app-dir "biome.json")]
      (-> [(build-cmd/quote-arg (str (fs/path tools-dir "node_modules/.bin/biome")))]
          (into args)
          (conj "--no-errors-on-unmatched"
                (str "--config-path="
                     (build-cmd/quote-arg
                      (str (fs/absolutize
                            (if (fs/exists? own) own (fs/path tools-dir "biome.json")))))))
          (into (map build-cmd/quote-arg) files)))))

(defn format-cmds
  "The commands formatting the `files` of `app-dir`, with the tools in `tools-dir`: `[title cmd]` each."
  [app-dir tools-dir {:keys [script style page shell]}]
  (filter second
          [["Format the JavaScript, the style sheets and the pages"
            (biome app-dir tools-dir ["format" "--write"] (concat script style page))]
           ["Format the shell scripts"
            (when (seq shell)
              (into ["node" (build-cmd/quote-arg (str (fs/path tools-dir "shfmt.mjs")))]
                    (map build-cmd/quote-arg)
                    shell))]]))

(defn lint-cmds
  "The commands linting the `files` of `app-dir`, with the tools in `tools-dir`: `[title cmd]` each. A warning fails, as
  nobody reads those of a check that succeeds."
  [app-dir tools-dir {:keys [script style page shell]}]
  (filter second
          [["Lint the JavaScript and the style sheets"
            (biome app-dir tools-dir ["lint" "--error-on-warnings"] (concat script style))]
           ["Lint the pages"
            (when (seq page)
              (into [(build-cmd/quote-arg (str (fs/path tools-dir
                                                        "node_modules/.bin/html-validate")))
                     "--max-warnings=0"
                     (str "--config="
                          (build-cmd/quote-arg (str (fs/path tools-dir "html-validate.json"))))]
                    (map build-cmd/quote-arg)
                    page))]
           ["Lint the shell scripts"
            (when (seq shell) (into ["shellcheck"] (map build-cmd/quote-arg) shell))]]))

(defn run
  "Runs the commands `cmds-fn`, [[format-cmds]] or [[lint-cmds]], gives for the files `web` declares, all of them even
  when one fails, after `previous-res`, whose `:status` stays when it failed. Nothing is installed when no file is
  found, nor run when a path is missing."
  [previous-res
   {:keys [errorln]
    :as printers}
   app-dir
   verbose
   web
   cmds-fn]
  (let [found (files app-dir web)
        missing (missing-paths app-dir web)]
    (cond
      (seq missing) (do (errorln "Not found, so it can't be read:" (str/join ", " missing))
                        (assoc previous-res :status :missing-path))
      (empty? found) previous-res
      :else (let [{:keys [status dir]} (install! printers)]
              (if (= :success status)
                (reduce (fn [res [title cmd]]
                          (build-cmd/execute-whateverstatus res
                                                            printers
                                                            app-dir
                                                            verbose
                                                            cmd
                                                            title
                                                            (str title ": failed")
                                                            :web))
                        previous-res
                        (cmds-fn app-dir dir found))
                (assoc previous-res :status status))))))
