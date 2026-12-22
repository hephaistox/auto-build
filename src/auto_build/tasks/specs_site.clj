(ns auto-build.tasks.specs-site
  "Builds the web pages of the Specy models of a project which has no API documentation to put them in
  (`auto-build.tasks.docs` does it for a library): one html page per model and an index, readable with no tool.
  They are only written on the disk, the chain of the project publishes them.

  Markdown is read with nextjournal.markdown and html written with hiccup, both built in babashka."
  (:require
   [auto-build.os.cli-opts :as build-cli-opts]
   [auto-build.os.cmd      :as build-cmd]
   [auto-build.os.file     :as build-file]
   [auto-build.tasks.docs  :as build-docs]
   [babashka.fs            :as fs]
   [clojure.string         :as str]
   [hiccup2.core           :as hiccup]
   [nextjournal.markdown   :as md]))

;; ********************************************************************************
;; *** Task setup
;; ********************************************************************************

(def cli-opts
  (-> []
      (concat build-cli-opts/help-options build-cli-opts/verbose-options)
      build-cli-opts/parse-cli-args))

;; ********************************************************************************
;; *** Task code
;; ********************************************************************************

(def id-pattern
  "The identifier of a requirement, a feature, a story…"
  #"\b[A-Z]+(?:-[A-Z]+)?-\d+\b")

(def style
  ":root{color-scheme:light dark}
body{font:1rem/1.6 system-ui,sans-serif;max-width:50rem;margin:0 auto;padding:1rem;overflow-wrap:break-word}
h1,h2,h3,h4{line-height:1.25;margin-top:2em}
pre,.table{overflow-x:auto}
pre{border:1px solid;padding:.75rem}
table{border-collapse:collapse}
th,td{border:1px solid;padding:.25rem .5rem;text-align:left;vertical-align:top}
blockquote{border-left:.25rem solid;margin-left:0;padding-left:1rem}
nav li{margin:.25rem 0}")

(defn- headings [doc] (filter #(= :heading (:type %)) (:content doc)))

(defn- anchor
  "The anchor of a heading: the identifier it starts with or names (`feature FEAT-901 …`), which other documents can
  link to and which a new title does not change, else the one made from its text."
  [heading]
  (or (re-find id-pattern (md/node->text heading)) (get-in heading [:attrs :id])))

(defn page-ids
  "The identifiers the headings of `doc`, published as `page`, define: `{id page}`."
  [page doc]
  (into {} (keep #(when-let [id (re-find id-pattern (md/node->text %))] [id page])) (headings doc)))

(defn- linked
  "`text` where each identifier of `ids` is a link to its definition."
  [ids text]
  (let [matcher (re-matcher id-pattern text)]
    (loop [from 0
           res []]
      (if (.find matcher)
        (let [id (.group matcher)]
          (recur (.end matcher)
                 (conj res
                       (subs text from (.start matcher))
                       (if-let [page (get ids id)]
                         [:a {:href (str page "#" id)}
                          id]
                         id))))
        (seq (conj res (subs text from)))))))

(defn- renderers
  [ids]
  (assoc md/default-hiccup-renderers
         :text (fn [_ {:keys [text]}] (linked ids text))
         ;; An identifier in a title is the definition itself, or would nest a link in the table of contents
         :heading (fn [ctx
                       {:keys [heading-level]
                        :as node}]
                    (md/into-hiccup [(keyword (str "h" (min 6 (inc heading-level))))
                                     {:id (anchor node)}]
                                    (assoc ctx :text (fn [_ {:keys [text]}] text))
                                    node))
         ;; specy writes the fields of a requirement one per line
         :softbreak (constantly [:br])
         :table (fn [ctx node] [:div.table {:tabindex 0}
                                (md/into-hiccup [:table] ctx node)])
         ;; `test/<kind>/` in the text of a model is text, not html
         :html-inline (fn [_ node] (md/node->text node))
         :html-block (fn [_ node] [:p (md/node->text node)])))

(defn- html
  [lang title & body]
  (str "<!DOCTYPE html>\n"
       (hiccup/html {:mode :html}
                    [:html {:lang lang}
                     [:head
                      [:meta {:charset "utf-8"}]
                      [:meta {:name "viewport"
                              :content "width=device-width, initial-scale=1"}]
                      [:title title]
                      [:style (hiccup/raw style)]]
                     (into [:body] body)])
       "\n"))

(defn model-page
  "The html page of a model: its `title`, its table of contents, then its markdown `doc`. `ids` are those of every
  model, `{id page}`."
  [{:keys [lang site-title]} ids title doc]
  (html lang
        (str title " — " site-title)
        [:header
         [:a {:href "index.html"}
          site-title]
         [:h1 title]]
        (into [:nav {:aria-label title}]
              [(into [:ul]
                     (for [heading (headings doc)
                           :when (<= (:heading-level heading) 2)]
                       [:li
                        [:a {:href (str "#" (anchor heading))}
                         (md/node->text heading)]]))])
        [:main (md/->hiccup (renderers ids) doc)]))

(defn index-page
  "The html page leading to `pages`, `[{:page :title}]`."
  [{:keys [lang site-title]} pages]
  (html lang
        site-title
        [:main
         [:h1 site-title]
         [:nav {:aria-label site-title}
          (into [:ul]
                (for [{:keys [page title]} pages]
                  [:li
                   [:a {:href page}
                    title]]))]]))

(defn- read-page
  "The title and the content of the markdown file `md-file`, written by `docs/specy-pages`."
  [md-file]
  (let [[title body] (str/split (slurp md-file) #"\n" 2)]
    {:page (str/replace (fs/file-name md-file) #"\.md$" ".html")
     :title (str/replace title #"^# " "")
     :doc (md/parse body)}))

(defn write-site
  "Writes in `target-dir`, emptied first, the pages of the markdown files `md-files` and their index."
  [opts target-dir md-files]
  (let [pages (mapv read-page md-files)
        ids (into {} (map #(page-ids (:page %) (:doc %))) pages)]
    (fs/delete-tree target-dir)
    (fs/create-dirs target-dir)
    (doseq [{:keys [page title doc]} pages]
      (spit (fs/file target-dir page) (model-page opts ids title doc)))
    (spit (fs/file target-dir "index.html") (index-page opts pages))))

(defn specs-site*
  "Converts the models, then writes the site. Nothing is written when a model can't be converted, or when there is
  none."
  [{:keys [errorln normalln uri-str]
    :as printers}
   app-dir
   {:keys [specs-dir target-dir]
    :or {specs-dir build-docs/specy-dir}
    :as opts}]
  (let [{:keys [status specy-pages]
         :as res}
        (build-docs/specy-pages {:status :success}
                                printers
                                app-dir
                                (build-file/create-temp-dir "specs-site")
                                specs-dir)]
    (cond
      (not= :success status) res
      (empty? specy-pages) (do (errorln "No Specy model in " (uri-str specs-dir))
                               (assoc res :status :no-model))
      :else (do (write-site opts (str (fs/path app-dir target-dir)) specy-pages)
                (normalln (count specy-pages) "models written in" (uri-str target-dir))
                res))))

(defn specs-site
  "Task writing the web pages of the Specy models of `app-dir`. Returns an exit code.

  - `:specs-dir` directory of the models, `specs` by default
  - `:target-dir` directory of the pages, deleted first: one the project generates and ignores in git
  - `:site-title` title of the index
  - `:lang` language of the models, as in the `lang` attribute of html"
  [{:keys [title]
    :as printers}
   app-dir
   current-task
   opts]
  (if-let [exit-code (build-cli-opts/enter cli-opts current-task)]
    exit-code
    (let [title-msg "Web pages of the Specy models"]
      (title title-msg)
      (-> (specs-site* printers app-dir opts)
          (build-cmd/status-to-exit-code printers title-msg)))))
