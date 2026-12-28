(ns auto-build.tasks.contents
  "Fails when the copy of a site to put online has a development file, or a file nothing in it uses (socle:REQ-LIV-001,
  socle:REQ-LIV-002). The copy itself is read, not the repository: it is what visitors get.

  A file is used when another text file of the copy cites it, by its path from the root or from the file citing it. Those a
  browser, a search engine or the server asks by themselves are not to be cited (`asked-by-name`). An application whose code writes the pages gives its
  directory of sources too: the files they cite are used."
  (:require
   [auto-build.os.exit-codes :as build-exit-codes]
   [babashka.fs              :as fs]
   [clojure.string           :as str]))

(def development-re
  "The files that serve to make a site, and never to visit it."
  #"(?i)(^|/)(\.git|\.github|\.clj-kondo|\.lsp|\.DS_Store|Thumbs\.db|node_modules|package(-lock)?\.json|deps\.edn|bb\.edn|\.env)(/|$)|\.(md|org|map|ts|tsx|scss|less|clj|cljs|cljc|sh|log|orig|bak|tmp|psd|ai|xcf|sketch)$")

(def asked-by-name
  "The files asked by their name, that no page has to cite: the home page is served at the address `/`."
  #{".htaccess" "favicon.ico" "index.html" "robots.txt" "sitemap.xml"})

(def ^:private text-re
  #"(?i)\.(html|css|js|mjs|json|xml|svg|txt|webmanifest|edn|clj[cs]?)$|(^|/)\.htaccess$")

(defn cites?
  "Is the path `file` written in `text`, whole and not as the end of another name?"
  [text file]
  (boolean (re-find (re-pattern
                     (str "(?<![\\w-])" (java.util.regex.Pattern/quote file) "(?![\\w-]|\\.\\w)"))
                    text)))

(defn- delivered-uncited?
  "Is `file` one of `unreferenced`, or in one of them ending with `/`, a directory?"
  [unreferenced file]
  (boolean (some #(if (str/ends-with? % "/") (str/starts-with? file %) (= file %)) unreferenced)))

(defn- from
  "The path of `file` for a file of the same copy, `citing`."
  [citing file]
  (let [dir (fs/parent citing)]
    (str/replace (str (if dir (fs/relativize dir file) file)) "\\" "/")))

(defn refused
  "The files not to put online, `[reason file]`, sorted by file. `files` are the paths of the copy, `texts` the content of
  those that are text, by path, and `unreferenced` the paths the project delivers without citing them,
  a whole directory when one ends with `/`."
  [files texts unreferenced]
  (->> (sort files)
       (keep (fn [file]
               (cond
                 (re-find development-re file) [:development file]
                 (or (asked-by-name file) (delivered-uncited? unreferenced file)) nil
                 (some (fn [[citing text]]
                         (and (not= citing file)
                              (or (cites? text file)
                                  (and (not (str/starts-with? citing "/"))
                                       (cites? text (from citing file))))))
                       texts)
                 nil
                 :else [:unused file])))))

(defn- files-in
  "The files under `root`, by their path from it."
  [root]
  (when (fs/directory? root)
    (->> (file-seq (fs/file root))
         (filter fs/regular-file?)
         (map #(str/replace (str (fs/relativize root %)) "\\" "/")))))

(defn- texts-in
  "The content of the text `files` of `root`, by their path after `prefix`."
  [root files prefix]
  (into {}
        (comp (filter #(re-find text-re %))
              (map (fn [f] [(str prefix f) (slurp (str (fs/path root f)))])))
        files))

(defn contents
  "Checks the copy of a site to put online, the directory `:dir` of `app-dir`: no development file, no unused one.
  `:unreferenced` lists the files, or the directories, ending with `/`, delivered without being cited, a licence for
  instance; `:cited-in`, the directories of `app-dir` whose code cites files of the site. Returns an exit code."
  [{:keys [title normalln errorln uri-str]} app-dir {:keys [dir unreferenced cited-in]}]
  (title "Files to put online")
  (let [root (fs/path app-dir dir)
        files (files-in root)
        texts (into (texts-in root files "")
                    (map (fn [d]
                           (let [code (fs/path app-dir d)]
                             ;; an absolute prefix: this code is not a file of the site
                             (texts-in code (files-in code) (str "/" d "/")))))
                    cited-in)
        faults (refused files texts unreferenced)]
    (when (empty? files) (errorln "Nothing to put online in" (uri-str (str root))))
    (doseq [[reason file] faults]
      (errorln (uri-str (str (fs/path dir file)))
               (case reason
                 :development "is a development file, not to be put online"
                 :unused "is used by no file of the site")))
    (if (or (empty? files) (seq faults))
      build-exit-codes/general-errors
      (do (normalln (count files) "files, all used") build-exit-codes/ok))))
