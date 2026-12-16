(ns auto-build.tasks.docs
  "Publishes the documentation of a version: codox API documentation and specy pages, on GitHub Pages and in
  the project wiki."
  (:refer-clojure :exclude [format])
  (:require
   [auto-build.os.cli-opts   :as build-cli-opts]
   [auto-build.os.cmd        :as    build-cmd
                             :refer [analyze-if-success
                                     analyze-res
                                     execute-if-success
                                     execute-whateverstatus]]
   [auto-build.os.exit-codes :as build-exit-codes]
   [auto-build.os.file       :as build-file]
   [auto-build.os.filename   :as build-filename]
   [babashka.fs              :as fs]
   [clojure.string           :as str]))

;; ********************************************************************************
;; *** Task setup
;; ********************************************************************************

(def cli-opts
  (-> []
      (concat build-cli-opts/help-options
              build-cli-opts/verbose-options
              [["-t" "--tag TAG" "Tag name, e.g. 1.3.2"]
               ["-m" "--message MESSAGE" "Message for tag"]])
      build-cli-opts/parse-cli-args))

(def verbose (get-in cli-opts [:options :verbose]))

(def tag (get-in cli-opts [:options :tag]))

(def message (get-in cli-opts [:options :message]))

;; ********************************************************************************
;; *** Task code
;; ********************************************************************************

(def doc-dir
  "Markdown pages written by hand, as declared in the `:doc-paths` of the codox alias of every project."
  "docs/codox")

(def specy-dir "Specy models of the project, in every hephaistox project." "specs")

(def specy-kinds
  "Specy model extensions, in reading order, with the title of their page."
  [["prd" "fiche produit"]
   ["sysreq" "exigences système"]
   ["domain" "modèle de domaine"]
   ["arch" "architecture"]])

(defn specy-files
  "Returns the specy models of `app-dir`, as `[file title]`, in the order of `specy-kinds`."
  [app-dir]
  (let [dir (build-filename/create-dir-path app-dir specy-dir)]
    (when (fs/directory? dir)
      (for [[ext title] specy-kinds
            file (sort (map str (fs/glob dir (str "*." ext))))]
        [file title]))))

(defn specy-page-name
  "The page name of the specy model `file`, e.g. `auto_build-prd.md`: codox reads the format of a page
  from all that follows the first dot of its name."
  [file]
  (str (str/replace (fs/file-name file) "." "-") ".md"))

(def wiki-dir "Clone of the project wiki, made by the `init` task." "docs/wiki")

(defn wiki-page-name
  "The wiki page name of the specy model `file` titled `title`, e.g. `Fiche-produit.md`. The model name is added
  when `several?` models share that title."
  [title file several?]
  (str (str/capitalize (str/replace title " " "-"))
       (when several? (str "-" (first (str/split (fs/file-name file) #"\."))))
       ".md"))

(defn wiki-pages
  "The wiki pages of `specy-files`, as `[file wiki-page-name]`."
  [specy-files]
  (let [titles (frequencies (map second specy-files))]
    (map (fn [[file title]] [file (wiki-page-name title file (< 1 (titles title)))]) specy-files)))

(defn specy-md-cmd
  "Converts the specy model `file` to markdown in `md-file`."
  [file md-file]
  ["specy" "convert" "--strict" "-t" "md" "-o" md-file file])

(defn specy-page
  "Turns the markdown `md` of `specy convert` into a codox page: the front matter is removed and a title
  naming the model `file` is added, as codox titles a page with its first heading."
  [title file md]
  (str "# Spécification : " title
       " (" (fs/file-name file)
       ")\n\n" (str/replace-first md #"(?s)\A---\n.*?\n---\n" "")))

(defn copy-version-cmd
  "Copies the content of `from-dir` into `to-dir`. The trailing `/.` copies the content, not the directory itself,
  alike with GNU (Linux) and BSD (macOS) `cp`."
  [from-dir to-dir]
  ["cp" "-fR" (str (str/replace from-dir #"/+$" "") "/.") to-dir])

(defn doc-files-arg
  "The codox `:doc-files` value listing `files`, quoted for the command tokenizer."
  [files]
  (str "'[" (str/join " " (map #(str "\"" % "\"") files)) "]'"))

(defn specy-pages
  "Converts the specy models of `app-dir` into codox pages in `dir`. Returns the result map, with the
  pages in `:specy-pages`."
  [res
   {:keys [uri-str]
    :as printers}
   app-dir
   dir]
  (reduce
   (fn [res [[file title] wiki-page]]
     (let [md-file (str (fs/path dir (specy-page-name file)))
           res (execute-if-success
                res
                printers
                app-dir
                verbose
                (specy-md-cmd file md-file)
                (str "Convert " (uri-str (fs/file-name file)) " to markdown")
                (str "Error when converting " (uri-str file) " to markdown, is `specy` installed?")
                :specy-convert)]
       (if (= :success (:status res))
         (do (spit md-file (specy-page title file (slurp md-file)))
             (-> res
                 (update :specy-pages (fnil conj []) md-file)
                 (update :wiki-pages (fnil conj []) [md-file wiki-page])))
         res)))
   res
   (let [files (specy-files app-dir)] (map vector files (map second (wiki-pages files))))))

(defn publish-wiki-pages
  "Publishes the specification pages of `res` in the project wiki, cloned in `docs/wiki` by the `init` task: the
  wiki is updated, the pages written, then committed with `message` and pushed when they changed. Without a wiki
  clone, tells how to get one and goes on."
  [{:keys [wiki-pages]
    :as res}
   {:keys [normalln uri-str]
    :as printers}
   app-dir
   message]
  (let [dir (str (fs/path app-dir wiki-dir))]
    (cond
      (or (not= :success (:status res)) (empty? wiki-pages)) res
      (not (fs/exists? (fs/path dir ".git")))
      (do (normalln "No wiki clone in"
                    (uri-str wiki-dir)
                    "- run `bb init` to publish the specifications in the wiki")
          res)
      :else (let [res (execute-if-success res
                                          printers
                                          dir
                                          verbose
                                          ["git" "pull" "--ff-only"]
                                          "Update the wiki clone"
                                          "Error when updating the wiki clone"
                                          :wiki-pull)]
              (when (= :success (:status res))
                (doseq [[md-file page] wiki-pages]
                  (fs/copy md-file (fs/path dir page) {:replace-existing true})))
              (-> res
                  (analyze-if-success printers
                                      dir
                                      verbose
                                      ["git" "status" "--porcelain"]
                                      "Specification pages written in the wiki"
                                      "Error when reading the wiki status"
                                      :wiki-status
                                      (fn [{:keys [out-stream]}]
                                        {:status :success
                                         :changed? (boolean (seq (remove str/blank? out-stream)))}))
                  (as-> res
                    (if (get-in res [:wiki-status :changed?])
                      (-> res
                          (execute-if-success printers
                                              dir
                                              verbose
                                              ["git" "add" "."]
                                              "Add the wiki pages to index"
                                              "Error when adding the wiki pages"
                                              :wiki-add)
                          (execute-if-success printers
                                              dir
                                              verbose
                                              ["git" "commit" "-m" (build-cmd/quote-arg message)]
                                              "Commit the wiki pages"
                                              "Error when committing the wiki pages"
                                              :wiki-commit)
                          (execute-if-success printers
                                              dir
                                              verbose
                                              ["git" "push"]
                                              "Push the wiki"
                                              "Error when pushing the wiki"
                                              :wiki-push))
                      res)))))))

(defn docs*
  "Publishes the documentation of the version given with `--tag`: specy pages, codox API documentation, wiki
  pages, then the version directory on the branch `doc-branch`, which `index.html` points to."
  [{:keys [uri-str]
    :as printers}
   app-dir
   doc-branch
   doc-alias]
  (let [version tag
        pversion (build-cmd/parameterize version)
        ;; Without dots: codox reads the format of a page from what follows the first dot of its path
        tmp-dir (build-file/create-temp-dir "api")
        specy-tmp-dir (build-file/create-temp-dir "specy")
        version-target-dir (build-filename/create-dir-path app-dir version)]
    (-> {:status :success}
        (analyze-res printers
                     app-dir
                     verbose
                     ["git" "status" "-s"]
                     "Is repo is clean?" "Repo is not clean, stop"
                     :git-status (fn [{:keys [out-stream status]
                                       :as res}]
                                   {:status (cond
                                              (not= status :success) res
                                              (seq out-stream) :dirty-state
                                              :else :success)}))
        (specy-pages printers app-dir specy-tmp-dir)
        (as-> res
          (execute-if-success
           res
           printers
           app-dir
           verbose
           (let [doc-files (concat (->> (fs/glob (build-filename/create-dir-path app-dir doc-dir)
                                                 "*.{md,markdown}")
                                        (map str)
                                        sort)
                                   (:specy-pages res))]
             (cond-> ["clojure"
                      (str "-X" doc-alias)
                      ":version"
                      pversion
                      :output-path
                      (build-cmd/parameterize tmp-dir)]
               (seq doc-files) (conj :doc-files (doc-files-arg doc-files))))
           (str "Documentation version " (uri-str version) " is created")
           (str "Error during creation of documentation version " pversion)
           :version-creation))
        (publish-wiki-pages printers app-dir message)
        (execute-if-success printers
                            app-dir
                            verbose
                            ["git" "switch" doc-branch]
                            (str "Switch to branch " (uri-str doc-branch))
                            "Error during branch switch"
                            :git-branch-switch)
        (execute-if-success printers
                            app-dir
                            verbose
                            ["mkdir" "-p" version-target-dir]
                            (str "Creates directory " (uri-str version-target-dir))
                            "Error during directory creation"
                            :version-dir-creation)
        (execute-if-success printers
                            app-dir
                            verbose
                            (copy-version-cmd tmp-dir version-target-dir)
                            (str "Copy version " (uri-str tmp-dir)
                                 " to " (uri-str version-target-dir))
                            "Error during file copy"
                            :cp-new-version-files)
        (execute-if-success printers
                            app-dir
                            verbose
                            ["rm" "-f" "index.html"]
                            "Remove index.html file"
                            "Error during `index.html` removal"
                            :git-remove-previous)
        (execute-if-success printers
                            app-dir
                            verbose
                            ["ln" "-s" version "index.html"]
                            (str "Update latest to version " (uri-str version))
                            (str "Error when updating latest to version " (uri-str version))
                            :git-latest-updated)
        (execute-if-success printers
                            app-dir
                            verbose
                            ["git" "add" "."]
                            "Add all modifications to index"
                            "Error when adding all modifications to index"
                            :git-add-to-index)
        (execute-if-success printers
                            app-dir
                            verbose
                            ["git" "commit" "-m" (build-cmd/quote-arg message) "--allow-empty"]
                            "Commit"
                            "Error during commit"
                            :git-commit)
        (execute-if-success printers
                            app-dir
                            verbose
                            ["git" "push"]
                            "Push to github"
                            "Error during push"
                            :git-push)
        (execute-whateverstatus printers
                                app-dir
                                verbose
                                ["git" "switch" "-"]
                                "Back to the previous branch"
                                "Error during branch switching"
                                :git-branch-switch-back))))

(defn docs
  "Generate docs on branch `doc-branch`.

  - `printers` is a map with `title` and `errorln`
  - `app-dir` where the application root
  - `current-task`
  - `doc-branch` branch used to store documentation
  - `doc-alias` alias in `deps.edn` for documentation"
  [{:keys [title errorln]
    :as printers}
   app-dir
   current-task
   doc-branch
   doc-alias]
  (if-let [exit-code (build-cli-opts/enter cli-opts current-task)]
    exit-code
    (do (when (nil? tag) (errorln "Tag is mandatory"))
        (when (nil? message) (errorln "Message is mandatory"))
        (if (every? some? [tag message])
          (let [title-msg "Generate docs"]
            (title title-msg)
            (-> (docs* printers app-dir doc-branch doc-alias)
                (build-cmd/status-to-exit-code printers title-msg)))
          (do (build-cli-opts/print-help-message cli-opts current-task) build-exit-codes/misuse)))))
