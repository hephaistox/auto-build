(ns auto-build.tasks.socle-registry
  "The conformity registry of a project to the socle, `specs/socle.edn`: each requirement of the socle that applies
  to the project, by the files of the socle it adopts (`:adopte`) and those they include, is
  classified there, under the file of the socle defining it, with its title (`:titre`) - `:tenue` with its proof (`:preuve`, see `auto-build.tasks.socle-proof`), `:ecart` with the `:issue` following it, or
  `:derogation` with why (`:raison`) and the requirement of the project (`:par`) that sets it aside, or `:sans-objet`
  with why (`:raison`) when the project has nothing it bears on -, with the date it was classified on
  (`:le`) and the fingerprint of the text read (`:lu`). An entry is found by its id, whatever the file it is under: a
  requirement moved to another file of the socle keeps its classification.

  Each requirement of the socle applies by default; the registry makes each one explicit. The check tells the
  requirements to classify, those changed since they were read, those gone from the socle, with their dates, and
  fails on a malformed entry (auto-build:REQ-MNT-016 to auto-build:REQ-MNT-019). It tells the proofs naming a file or
  a test that does not exist (auto-build:REQ-MNT-033). The list of the requirements to
  classify gives for each the entry to write, with its fingerprint and the date of the day.

  An entry may rest on a document that changes without its requirement, `:document {:url \"…\" :lu \"…\"}`: its `:lu` is
  the fingerprint of the text compared with the project; a document changed since is told (auto-build:REQ-MNT-037).

  An entry also keeps the opinion given on it, `:avis {:verdict :accord :le \"2026-12-26\" :lu \"…\"}`, or `:refus` with
  its `:commentaire`. Its `:lu` is the [[digest]] of what was judged: an opinion on something changed since no longer
  holds (auto-build:REQ-MNT-034)."
  (:require
   [auto-build.os.cli-opts       :as build-cli-opts]
   [auto-build.os.exit-codes     :as build-exit-codes]
   [auto-build.tasks.socle       :as socle]
   [auto-build.tasks.socle-proof :as socle-proof]
   [babashka.fs                  :as fs]
   [babashka.process             :as p]
   [clojure.edn                  :as edn]
   [clojure.string               :as str])
  (:import (java.security MessageDigest)
           (java.time LocalDate)))

(def registry-path "The registry, in the project." "specs/socle.edn")

(def statuses #{:tenue :ecart :derogation :sans-objet})

;; ********************************************************************************
;; *** The socle
;; ********************************************************************************

(defn fingerprint
  "The fingerprint of a requirement `text`: blanks are not part of it."
  [text]
  (let [digest (.digest (MessageDigest/getInstance "SHA-256")
                        (.getBytes (str/trim (str/replace text #"\s+" " ")) "UTF-8"))]
    (subs (apply str (map #(format "%02x" (bit-and % 0xff)) digest)) 0 12)))

(defn requirements
  "The requirements a sysreq `text` defines: `{id {:title :text :fingerprint}}`."
  [text]
  (->> (str/split text #"(?m)^(?=  REQ-[A-Z]+-\d+ \")")
       (keep (fn [chunk]
               (when-let [[_ id title] (re-find #"^  (REQ-[A-Z]+-\d+) \"([^\"]*)\"" chunk)]
                 (let [block (or (re-find #"(?s)^.*?\n    priority [^\n]*" chunk)
                                 (first (str/split chunk #"(?m)^\}")))]
                   [id {:title title
                        :text block
                        :fingerprint (fingerprint block)}]))))
       (into (sorted-map))))

(defn includes
  "The files of the socle that `text`, a file of the socle, includes, from its line `// Inclut : ...`; `nil` when it
  has no such line."
  [text]
  (when-let [[_ line] (re-find #"(?m)^// Inclut : (.*)$" text)]
    (vec (re-seq #"socle_[a-z0-9_]+\.sysreq" line))))

(defn applicable-files
  "The files of the socle in `socle-dir` that apply to a project adopting `adopted`: those, and the files they include,
  each once, an included one before the one including it. Tells the files adopted or included that the socle does not
  have, and its files without line `// Inclut : ...`."
  [socle-dir adopted]
  (let [path #(fs/path socle-dir %)
        state (atom {:files []
                     :seen #{}
                     :missing []
                     :without-includes []})
        visit (fn visit [file]
                (when-not (contains? (:seen @state) file)
                  (swap! state update :seen conj file)
                  (if (fs/exists? (path file))
                    (let [included (includes (slurp (str (path file))))]
                      (when (nil? included) (swap! state update :without-includes conj file))
                      (run! visit included)
                      (swap! state update :files conj file))
                    (swap! state update :missing conj file))))]
    (run! visit adopted)
    (select-keys @state [:files :missing :without-includes])))

(defn socle-requirements
  "The requirements of the socle in `socle-dir`, each with the `:file` defining it; `:applicable?` when it is in
  `files`."
  [socle-dir files]
  (let [files (set files)]
    (->> (fs/glob socle-dir "*.sysreq")
         (mapcat (fn [f]
                   (let [file (str (fs/file-name f))]
                     (map (fn [[id req]]
                            [id (assoc req :file file :applicable? (contains? files file))])
                          (requirements (slurp (str f)))))))
         (into (sorted-map)))))

(defn created-on
  "The date `id` appeared in the socle in `socle-dir`."
  [socle-dir id]
  (last (socle/git-lines ["log" "--format=%cs" (str "-S" id " \"") "--" "*.sysreq"] socle-dir)))

(defn changed-on
  "The date the text of `id` last changed in `file` of the socle in `socle-dir`."
  [socle-dir file id]
  (first (socle/git-lines
          ["log" "-1" "--format=%cs" "-s" "-L" (str "/^  " id " \"/,/^    priority/:" file)]
          socle-dir)))

(defn removed-on
  "The date `id` was last touched in the socle in `socle-dir`: when it is gone, the date it left."
  [socle-dir id]
  (first (socle/git-lines ["log" "-1" "--format=%cs" (str "-S" id " \"") "--" "*.sysreq"]
                          socle-dir)))

;; ********************************************************************************
;; *** The registry
;; ********************************************************************************

(defn read-registry
  "The registry of `app-dir`, `nil` when it has none."
  [app-dir]
  (let [f (fs/path app-dir registry-path)] (when (fs/exists? f) (edn/read-string (slurp (str f))))))

(defn entries
  "The entries of `registry` by id, each with the file of the socle it is under (`:under`)."
  [registry]
  (into (sorted-map)
        (for [[file by-id] (:exigences registry) [id entry] by-id] [id (assoc entry :under file)])))

(defn project-requirements
  "The ids of the requirements the sysreq files of `app-dir` define."
  [app-dir]
  (let [specs (fs/path app-dir "specs")]
    (if (fs/directory? specs)
      (->> (fs/glob specs "*.sysreq")
           (mapcat #(keys (requirements (slurp (str %)))))
           set)
      #{})))

(defn free-gap?
  "Does the `text` of a requirement of the socle admit a gap that nothing follows nor justifies? It is the socle that
  says so, in these words."
  [text]
  (str/includes? (str/replace (str text) #"\s+" " ") "Écart admis sans issue ni raison"))

(defn- followed-gap?
  "Is the `classified` requirement in a gap an issue is to follow?"
  [{:keys [statut text]}]
  (and (= :ecart statut) (not (free-gap? text))))

(defn malformation
  "Why `entry` of the registry, with the `:text` of its requirement, is malformed, `nil` when it is not. `own-ids` are
  the requirements of the project."
  [own-ids
   {:keys [statut issue par raison preuve le lu]
    :as entry}]
  (cond
    (not (contains? statuses statut)) (str "its :statut is not one of "
                                           (str/join ", " (sort statuses)))
    (not (and (string? le) (re-matches #"\d{4}-\d{2}-\d{2}" le)))
    "its :le is not a date (yyyy-mm-dd)"
    (not (string? lu)) "it has no :lu"
    (= :tenue statut) (socle-proof/flaw preuve)
    (and (followed-gap? entry) (not (pos-int? issue))) "an :ecart names the :issue following it"
    (and (= :derogation statut) (not (contains? own-ids par)))
    (str "a :derogation names in :par a requirement of the project, " par " is not one")
    (and (#{:derogation :sans-objet} statut) (str/blank? raison))
    (str "a " statut " gives its :raison")))

(defn review
  "Compares the `registry` to the requirements of the socle `socle-reqs`, as `socle-requirements` returns them.
  `own-ids` are the requirements of the project."
  [socle-reqs registry own-ids]
  (let [entries (entries registry)
        applicable (into (sorted-map) (filter (comp :applicable? val)) socle-reqs)]
    {:to-classify (vec (remove (comp (set (keys entries)) key) applicable))
     :changed (vec (keep (fn [[id
                               {:keys [lu]
                                :as entry}]]
                           (when-let [req (get applicable id)]
                             (when (not= lu (:fingerprint req)) [id (merge req entry)])))
                         (sort entries)))
     :gone (vec (remove (comp applicable key) (sort entries)))
     :misplaced (vec (keep (fn [[id {:keys [under]}]]
                             (when-let [{:keys [file]} (get applicable id)]
                               (when (not= under file)
                                 [id {:under under
                                      :file file}])))
                           (sort entries)))
     :malformed (vec (keep (fn [[id entry]]
                             (when-let [why (malformation own-ids
                                                          (merge (get applicable id) entry))]
                               [id why]))
                           (sort entries)))
     :classified (vec (keep (fn [[id entry]]
                              (when-let [req (get applicable id)] [id (merge req entry)]))
                            (sort entries)))}))

;; ********************************************************************************
;; *** Opinions
;; ********************************************************************************

(defn digest
  "The fingerprint of what is judged: the requirement, of fingerprint `rule-fingerprint`, and the `entry` classifying it.
  A requirement held is judged on its reason (`:raison`), shared by the projects, and on its proof only without one: a
  proof that changes leaves the opinion as it is."
  [rule-fingerprint {:keys [statut preuve raison issue par]}]
  (fingerprint (pr-str (if (= :tenue statut)
                         [rule-fingerprint statut (or raison preuve) nil issue par]
                         [rule-fingerprint statut preuve raison issue par]))))

(defn- few
  "The `labels` counted, only the first ones named: the review page shows them all."
  [labels]
  (let [shown 5
        others (- (count labels) shown)]
    (str (count labels)
         " - "
         (str/join ", " (take shown labels))
         (when (pos? others) (str " and " others " more")))))

(defn opinion-findings
  "What is left to review among `judged`, `{:label :short :fingerprint :opinion}` each, a `what`, as `[kind detail]`
  pairs: those without an opinion and those changed since theirs, counted, and each one refused, with why."
  [what judged]
  (let [state (fn [{:keys [fingerprint opinion]}]
                (cond
                  (nil? opinion) :none
                  (not= fingerprint (:lu opinion)) :changed
                  :else (:verdict opinion)))
        {:keys [none changed refus]} (group-by state judged)]
    (concat (when none [[(str what " never reviewed") (few (map :short none))]])
            (when changed [[(str what " changed since its review") (few (map :short changed))]])
            (for [{:keys [label opinion]} refus]
              [(str what " refused")
               (str label
                    (some->> (:commentaire opinion)
                             str/trim
                             not-empty
                             (str ": ")))]))))

(defn- socle-opinions
  "What [[opinion-findings]] tells of the requirements `classified`. One changed since it was read is left out: it is to
  read again first, and told so."
  [classified]
  (opinion-findings "socle requirement"
                    (for [[id
                           {:keys [title fingerprint lu avis]
                            :as entry}]
                          classified
                          :when (= lu fingerprint)]
                      {:label (str id " « " title " »")
                       :short id
                       :fingerprint (digest fingerprint entry)
                       :opinion avis})))

(defn dead-proofs
  "The requirements held among `classified` whose proof names what does not exist, each with what it names, in the
  project `app-dir`, the socle in `socle-dir` nor auto-build."
  [app-dir socle-dir classified]
  (let [sources (socle-proof/sources app-dir socle-dir)]
    (vec (for [[id {:keys [statut preuve title]}] classified
               :when (= :tenue statut)
               :let [missing (socle-proof/missing app-dir sources preuve)]
               :when (seq missing)]
           [id {:title title
                :missing missing}]))))

;; ********************************************************************************
;; *** Check
;; ********************************************************************************

(defn- tell-classified
  [{:keys [normalln uri-str]} classified]
  (let [by-status (group-by (comp :statut second) classified)]
    (normalln (count classified)
              "requirement(s) of the socle classified:"
              (count (:tenue by-status))
              "held,"
              (count (:ecart by-status))
              "in gap,"
              (count (:derogation by-status))
              "set aside,"
              (count (:sans-objet by-status))
              "without object")
    (doseq [[id {:keys [title issue le]}] (filter (comp followed-gap? second) (:ecart by-status))]
      (normalln "  Gap:" (uri-str id) (str "« " title " »") "since" le "- issue" (str "#" issue)))
    (doseq [[id {:keys [title par raison le]}] (:derogation by-status)]
      (normalln "  Set aside:"
                (uri-str id)
                (str "« " title " »")
                "since" le
                "by" (uri-str par)
                "-" raison))
    (doseq [[id {:keys [title raison le]}] (:sans-objet by-status)]
      (normalln "  Without object:" (uri-str id) (str "« " title " »") "since" le "-" raison))))

(defn issue-state
  "The state on GitHub of the issue `n` of `app-dir`: `:open`, `:closed`, `:missing`, or `:unknown` when GitHub can't
  be read."
  [app-dir n]
  (let [{:keys [exit out err]} (try (p/shell {:dir (str app-dir)
                                              :out :string
                                              :err :string
                                              :continue true}
                                             "gh" "issue"
                                             "view" (str n)
                                             "--json" "state"
                                             "-q" ".state")
                                    (catch java.io.IOException e
                                      {:exit 1
                                       :out ""
                                       :err (ex-message e)}))]
    (cond
      (and (zero? exit) (= "OPEN" (str/trim out))) :open
      (zero? exit) :closed
      (str/includes? err "Could not resolve to an issue") :missing
      :else :unknown)))

(defn- untreated-gaps
  "The requirements in gap among `classified` whose issue does not follow them any more, each with why. Tells those
  followed, and those whose issue can't be read."
  [printers app-dir classified]
  (let [gaps (filter (comp followed-gap? second) classified)
        states (into {}
                     (pmap (fn [n] [n (issue-state app-dir n)])
                           (distinct (map (comp :issue second) gaps))))]
    (vec (for [[id {:keys [title issue]}] gaps
               :let [state (get states issue)
                     why (case state
                           :closed (str "its issue #" issue " is closed")
                           :missing (str "its issue #" issue " does not exist")
                           (do (socle/warn printers
                                           "Gap with the socle:"
                                           id
                                           (str "« " title " »,")
                                           (str "issue #" issue)
                                           (if (= :open state) "open" "not readable on GitHub"))
                               nil))]
               :when why]
           [id why]))))

(defn- tell-pending
  [{:keys [uri-str]
    :as printers}
   socle-dir
   {:keys [to-classify changed gone misplaced]}]
  (doseq [[id {:keys [title file]}] to-classify]
    (socle/warn printers
                "To classify:"
                (uri-str id)
                (str "« " title " »")
                (str "(" file "),")
                "in the socle since"
                (created-on socle-dir id)))
  (doseq [[id {:keys [title file statut le]}] changed]
    (socle/warn printers
                "Changed since read:"
                (uri-str id)
                (str "« " title " »,")
                "classified" (name statut)
                "on" le
                "- changed on" (changed-on socle-dir file id)))
  (doseq [[id {:keys [statut le]}] gone]
    (socle/warn printers
                "No longer applies:" (uri-str id)
                "classified" (name statut)
                "on" le
                "- last changed in the socle on" (removed-on socle-dir id)
                "- remove it from" (uri-str registry-path)))
  (doseq [[id {:keys [under file]}] misplaced]
    (socle/warn printers
                "Moved in the socle:" (uri-str id)
                "is now in" (uri-str file)
                "- move its entry from under" (uri-str under))))

(defn read-document
  "The text at `url`, `nil` when it can't be read."
  [url]
  (let [{:keys [exit out]} (p/shell {:out :string
                                     :err :string
                                     :continue true}
                                    "curl"
                                    "-fsSL" "--retry"
                                    "3" "--max-time"
                                    "30" url)]
    (when (zero? exit) out)))

(defn changed-documents
  "The `classified` entries whose `:document` is not the one read: `[id {:title :url :now}]`, `:now` its fingerprint, `nil`
  when it can't be read."
  [classified]
  (vec (for [[id
              {:keys [title]
               {:keys [url lu]} :document}]
             classified
             :when url
             :let [now (some-> (read-document url)
                               fingerprint)]
             :when (or (nil? now) (not= now lu))]
         [id {:title title
              :url url
              :now now}])))

(defn check
  "Checks the registry of `app-dir` against the `main` of the socle: tells the requirements changed since read or no
  longer applying, and the proofs naming what does not exist, without failing; returns an exit code when a requirement is not classified, a gap not followed by an
  open issue, an entry malformed, a file unknown to the socle or without its line `// Inclut : ...`, or
  a socle that can't be read. A project without registry is told so."
  ([printers app-dir] (check printers app-dir socle/socle-url))
  ([{:keys [errorln normalln subtitle uri-str]
     :as printers}
    app-dir
    url]
   (subtitle "Check the conformity registry to the socle" (uri-str registry-path))
   (if-let [registry (read-registry app-dir)]
     (let [tmp (fs/create-temp-dir)]
       (try
         (if-let [{:keys [dir]} (socle/clone! url tmp app-dir)]
           (let [{:keys [files missing without-includes]} (applicable-files dir (:adopte registry))
                 {:keys [malformed classified to-classify]
                  :as reviewed}
                 (review (socle-requirements dir files) registry (project-requirements app-dir))
                 malformed-ids (set (map first malformed))
                 untreated
                 (untreated-gaps printers app-dir (remove (comp malformed-ids first) classified))]
             (normalln "Adopted" (str/join ", " (map uri-str (:adopte registry)))
                       "- applies" (str/join " → " files))
             (tell-classified printers classified)
             (tell-pending printers dir reviewed)
             (doseq [[id {:keys [title missing]}] (dead-proofs app-dir dir classified)]
               (socle/warn printers
                           "Proof to review:"
                           (uri-str id)
                           (str "« " title " »")
                           "names"
                           (str/join ", " (map uri-str missing))
                           "- not found; if it is in another project, name that project"))
             (doseq [[id {:keys [title url now]}] (changed-documents classified)]
               (if now
                 (socle/warn printers
                             "Document changed since read:"
                             (uri-str id)
                             (str "« " title " »")
                             "rests on" (uri-str url)
                             "- compare again, then write its `:lu`:" now)
                 (socle/warn printers
                             "Can't read" (uri-str url)
                             "- not compared for" (uri-str id))))
             (doseq [f missing] (errorln (uri-str f) "is not a file of the socle"))
             (doseq [f without-includes]
               (errorln "The file" (uri-str f) "of the socle has no line `// Inclut : ...`"))
             (doseq [[id why] malformed] (errorln "The entry" (uri-str id) "is malformed:" why))
             (doseq [[id why] untreated]
               (errorln "The gap"
                        (uri-str id)
                        "is not followed:"
                        why
                        "- open an issue, or classify it again"))
             (when (seq to-classify)
               (errorln (count to-classify)
                        "requirement(s) of the socle to classify in"
                        (uri-str registry-path)
                        "- `bb socle` gives the entries to write"))
             (when (or (seq malformed)
                       (seq missing)
                       (seq without-includes)
                       (seq untreated)
                       (seq to-classify))
               build-exit-codes/general-errors))
           (do (errorln "Can't read" (uri-str url) "- the registry is not checked")
               build-exit-codes/general-errors))
         (finally (fs/delete-tree tmp))))
     (do (normalln "No conformity registry: the requirements of the socle are not followed") nil))))

;; ********************************************************************************
;; *** Conformity
;; ********************************************************************************

(defn- review-findings
  "What keeps a project from conforming to the socle, as `[kind detail]` pairs, given its `reviewed` registry."
  [{:keys [to-classify changed gone misplaced malformed classified]}]
  (let [titled (fn [id title] (str id " « " title " »"))]
    (concat
     (for [[id {:keys [title]}] to-classify] ["socle requirement to classify" (titled id title)])
     (for [[id {:keys [title]}] changed] ["socle requirement changed since read" (titled id title)])
     (for [[id] gone] ["socle requirement no longer applying" id])
     (for [[id {:keys [file]}] misplaced] ["socle requirement moved" (str id " is now in " file)])
     (for [[id why] malformed] ["malformed entry of the socle registry" (str id ": " why)])
     (for [[id
            {:keys [title issue]
             :as requirement}]
           classified
           :when (followed-gap? requirement)]
       ["socle requirement in gap" (str (titled id title) " - issue #" issue)]))))

(defn findings
  "What keeps `app-dir` from conforming to the `main` of the socle, as `[kind detail]` pairs, empty when it does: no
  registry, a requirement not classified as it is now, in gap, malformed, whose proof names what does not exist, or
  cited and not in the socle, or without an agreement that still holds. A socle that
  can't be read is told too: the project is not known to conform."
  ([app-dir] (findings app-dir socle/socle-url))
  ([app-dir url]
   (if-let [registry (read-registry app-dir)]
     (let [tmp (fs/create-temp-dir)]
       (try (if-let [{:keys [dir]} (socle/clone! url tmp app-dir)]
              (let [{:keys [files missing without-includes]} (applicable-files dir
                                                                               (:adopte registry))
                    defined (socle/socle-definitions dir)
                    reviewed
                    (review (socle-requirements dir files) registry (project-requirements app-dir))]
                ;; Realized before the clone is deleted
                (vec (concat (for [f missing] ["not a file of the socle" f])
                             (for [f without-includes] ["file of the socle without its includes" f])
                             (for [[id cited-in] (socle/cited-ids app-dir)
                                   :when (not (contains? defined id))]
                               ["cited, not in the socle" (str id " in " (str/join ", " cited-in))])
                             (review-findings reviewed)
                             (socle-opinions (:classified reviewed))
                             (for [[id {:keys [title url now]}] (changed-documents (:classified
                                                                                    reviewed))]
                               [(if now "document changed since read" "document not readable")
                                (str id " « " title " »: " url)])
                             (for [[id {:keys [title missing]}]
                                   (dead-proofs app-dir dir (:classified reviewed))]
                               ["proof of a socle requirement naming what does not exist"
                                (str id " « " title " »: " (str/join ", " missing))]))))
              [["socle not readable" url]])
            (finally (fs/delete-tree tmp))))
     [["no conformity registry to the socle" registry-path]])))

;; ********************************************************************************
;; *** Tasks
;; ********************************************************************************

(defn entry-to-write
  "The entry of `id` to write under the file of the socle defining it, read on `today`: `statut` and its
  justification are kept when the requirement is reclassified, to choose otherwise."
  [id {:keys [title fingerprint statut issue par raison preuve]} today]
  (str
   "\""
   id
   "\" {:titre "
   (pr-str title)
   " :statut "
   (if statut (str statut) ":?")
   (when preuve (str " :preuve " (pr-str preuve)))
   (when issue (str " :issue " issue))
   (when par (str " :par \"" par "\""))
   (when raison (str " :raison " (pr-str raison)))
   " :le \""
   today
   "\" :lu \""
   fingerprint
   "\"}"
   (when (and (= :tenue statut) (not preuve)) " ; :preuve \"…\" à donner")
   (when-not statut
     " ; :tenue avec :preuve \"…\", :ecart avec :issue <n>, :derogation avec :par \"REQ-…\" et :raison \"…\", ou :sans-objet avec :raison \"…\"")))

(defn pending-markdown
  "The requirements to classify, changed or no longer applying, as markdown with their text and the entry to write,
  `nil` when none."
  [socle-dir today {:keys [to-classify changed gone]}]
  (let [section (fn [heading reqs line]
                  (when (seq reqs) (str "## " heading "\n\n" (str/join "\n" (map line reqs)) "\n")))
        with-text (fn [dated]
                    (fn [[id
                          {:keys [title file text]
                           :as req}]]
                      (str "- [ ] **"
                           id
                           "** « "
                           title
                           " » (`"
                           file
                           "`), "
                           (dated id req)
                           "\n\n  ```\n"
                           (str/replace (str/trimr text) #"(?m)^" "  ")
                           "\n  ```\n\n  Sous `\""
                           file
                           "\"` dans `"
                           registry-path
                           "` :\n\n  ```clojure\n  "
                           (entry-to-write id req today)
                           "\n  ```\n")))]
    (some->> [(section "À classer"
                       to-classify
                       (with-text (fn [id _]
                                    (str "dans le socle depuis le " (created-on socle-dir id)))))
              (section "Modifiées depuis leur lecture"
                       changed
                       (with-text (fn [id {:keys [file statut le]}]
                                    (str "classée " (name statut)
                                         " le " le
                                         ", modifiée le " (changed-on socle-dir file id)))))
              (section "Plus applicables"
                       gone
                       (fn [[id {:keys [statut le]}]]
                         (str "- [ ] **"
                              id
                              "**, classée "
                              (name statut)
                              " le "
                              le
                              ", à retirer du registre (dernière modification dans le socle le "
                              (removed-on socle-dir id)
                              ")")))]
             (remove nil?)
             seq
             (str/join "\n"))))

(def ^:private pending-cli-opts
  (concat
   build-cli-opts/help-options
   build-cli-opts/verbose-options
   [["-m" "--markdown" "Print the list as markdown, nothing else"]
    ["-o" "--opinions FILE" "Write the opinions of a review, given by `bb decisions --apply`"]]))

(defn- write-opinions!
  "Writes in the project `app-dir` the opinions of the edn `file` (`auto-build.tasks.opinions`). Returns an exit code."
  [{:keys [errorln uri-str]
    :as printers}
   app-dir
   file]
  (let [tmp (fs/create-temp-dir)]
    (try (let [opinions (edn/read-string (slurp file))]
           (if-let [dir (or (:socle opinions) (:dir (socle/clone! socle/socle-url tmp app-dir)))]
             ;; it reads this namespace, and only this option needs it
             ((requiring-resolve 'auto-build.tasks.opinions/write!) printers app-dir dir opinions)
             (do (errorln "Can't read" (uri-str socle/socle-url)) build-exit-codes/general-errors)))
         (catch java.io.FileNotFoundException _
           (errorln "No file" (uri-str file))
           build-exit-codes/general-errors)
         (finally (fs/delete-tree tmp)))))

(defn pending
  "Task listing the requirements of the socle the project has to classify, with their text; with
  `--opinions <file>`, it writes the opinions of a review instead. Returns an exit code."
  [{:keys [errorln normalln title uri-str]
    :as printers}
   app-dir
   current-task]
  (let [cli-opts (build-cli-opts/parse-cli-args pending-cli-opts)
        {:keys [markdown opinions]} (:options cli-opts)
        markdown? markdown]
    (or (build-cli-opts/enter cli-opts current-task)
        (when opinions (write-opinions! printers app-dir opinions))
        (if-let [registry (read-registry app-dir)]
          (let [tmp (fs/create-temp-dir)]
            (try (if-let [{:keys [dir]} (socle/clone! socle/socle-url tmp app-dir)]
                   (let [reviewed (review (socle-requirements
                                           dir
                                           (:files (applicable-files dir (:adopte registry))))
                                          registry
                                          (project-requirements app-dir))
                         text (pending-markdown dir (str (LocalDate/now)) reviewed)]
                     (cond
                       markdown? (some-> text
                                         println)
                       text (do (title "Requirements of the socle to classify") (println text))
                       :else (normalln "Every requirement of the socle is classified"))
                     build-exit-codes/ok)
                   (do (errorln "Can't read" (uri-str socle/socle-url))
                       build-exit-codes/general-errors))
                 (finally (fs/delete-tree tmp))))
          (do (errorln "No conformity registry" (uri-str registry-path))
              build-exit-codes/general-errors)))))
