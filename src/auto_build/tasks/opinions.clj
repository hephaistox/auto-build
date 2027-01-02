(ns auto-build.tasks.opinions
  "The opinions of a review written in the project, beside what they judge: `:avis` in the entry of a rule of the socle, in
  `specs/socle.edn`, a comment above a decision of its own specs (`auto-build.tasks.spec-choices`). The project writes them
  by itself, `bb socle --opinions <file>`: `bb decisions --apply`, in the monorepo, only gives the file, in edn
  (auto-build:REQ-MNT-038):

  - `:rules` the opinions on the rules of the socle, `[id avis]` each;
  - `:specs` those on the decisions of its specs, `{file [[id avis] …]}`, an id being the one
    `auto-build.tasks.spec-choices/decisions` gives;
  - `:socle` the directory of the socle that was read, its published one by default.

  An opinion on something changed since it was read is not written. The same decision may come several times, once by text judged, the
  published one and the one of a chantier: the opinion on the present text is written. Nothing is committed."
  (:require
   [auto-build.os.exit-codes        :as build-exit-codes]
   [auto-build.tasks.socle-registry :as registry]
   [auto-build.tasks.spec-choices   :as spec-choices]
   [babashka.fs                     :as fs]
   [clojure.edn                     :as edn]
   [clojure.string                  :as str]
   [rewrite-clj.zip                 :as z]))

(defn write-in-registry
  "The registry `text` with the opinions `by-id` in its entries, and what became of each: `:written`, `:same`, or
  `:changed` when the entry is no longer the one judged, then left alone. `rules` are the requirements of the socle."
  [text rules by-id]
  (reduce
   (fn [[text outcomes] [id avis]]
     (let [[file entry] (some (fn [[file entries]] (when-let [e (get entries id)] [file e]))
                              (:exigences (edn/read-string text)))
           outcome (cond
                     (or (nil? entry)
                         (not= (:lu avis) (registry/digest (:fingerprint (get rules id)) entry)))
                     :changed
                     (= avis (:avis entry)) :same
                     :else :written)]
       [(if (= :written outcome)
          (-> (z/of-string text)
              (z/get :exigences)
              (z/get file)
              (z/get id)
              (z/assoc :avis avis)
              z/root-string)
          text)
        (if (= :changed outcome) (merge {id outcome} outcomes) (assoc outcomes id outcome))]))
   [text {}]
   by-id))

(defn- one-line [s] (str/trim (str/replace s #"\s+" " ")))

(defn write-in-spec
  "The `text` of the spec `file` with the opinions `by-id`, and what became of each: `:written`, `:same`, or `:changed`
  when the decision is no longer the one judged, then left alone."
  [file text by-id]
  (let [found (into {} (map (juxt :id identity)) (spec-choices/decisions file text))]
    ;; From the last one of the file to the first: those still to write stay where they were read
    (reduce (fn [[text outcomes] [id {:keys [verdict le lu commentaire]}]]
              (let [{:keys [start fingerprint]} (get found id)]
                (if (or (nil? start) (not= lu fingerprint))
                  [text (merge {id :changed} outcomes)]
                  (let [{:keys [from to]} (spec-choices/opinion-above text start)
                        line-start (inc (or (str/last-index-of text "\n" (dec start)) -1))
                        written (str (subs text 0 (or from line-start))
                                     (subs text line-start start)
                                     "// avis : "
                                     (name verdict)
                                     " "
                                     le
                                     " "
                                     lu
                                     (when-not (str/blank? commentaire)
                                       (str " — " (one-line commentaire)))
                                     "\n"
                                     (subs text (or to line-start)))]
                    [written (assoc outcomes id (if (= written text) :same :written))]))))
            [text {}]
            (sort-by (fn [[id]] (- (get-in found [id :start] 0))) by-id))))

(defn- spec-file?
  "Is `file` a spec of a project, at its root or in `specs`? Nothing is written anywhere else."
  [file]
  (boolean (re-matches #"(?:specs/)?[^/\\]+\.(?:prd|sysreq|arch|domain)" file)))

(defn- write-file!
  "Writes in `file` of the project `app-dir` what `(write text)` makes of it, and tells what became of each opinion, `names`
  giving the one of an id in its text. Are all of them written?"
  [{:keys [normalln errorln uri-str]} app-dir file write names]
  (let [f (fs/path app-dir file)]
    (if-not (fs/exists? f)
      (do (errorln "No" (uri-str file) "here") false)
      (let [before (slurp (str f))
            [after outcomes] (write before)
            {:keys [written same changed]} (group-by val outcomes)
            name-of (names before)]
        (when (not= before after) (spit (str f) after))
        (normalln (uri-str file) (count written) "written," (count same) "already there")
        (when changed
          (errorln (uri-str file)
                   "not written, what is here is not what was judged:"
                   (str/join ", " (sort (map (comp name-of key) changed)))))
        (empty? changed)))))

(defn write!
  "Writes in the project `app-dir` the `opinions` of the file, see the namespace, on the rules of the socle in `socle-dir`.
  Returns an exit code, a failure when one could not be written: the others are."
  [{:keys [errorln uri-str]
    :as printers}
   app-dir
   socle-dir
   {:keys [rules specs]}]
  (let [in-registry (or (empty? rules)
                        (let [requirements (registry/socle-requirements socle-dir [])]
                          (write-file! printers
                                       app-dir
                                       registry/registry-path
                                       #(write-in-registry % requirements rules)
                                       (constantly identity))))
        in-specs (mapv (fn [[file by-id]]
                         (if (spec-file? file)
                           (write-file! printers
                                        app-dir
                                        file
                                        #(write-in-spec file % by-id)
                                        (fn [text]
                                          (let [names (into {}
                                                            (map (juxt :id :name))
                                                            (spec-choices/decisions file text))]
                                            #(get names % "a decision gone"))))
                           (do (errorln (uri-str file) "is not a spec of a project") false)))
                       (sort-by key specs))]
    (if (and in-registry (every? true? in-specs))
      build-exit-codes/ok
      build-exit-codes/general-errors)))
