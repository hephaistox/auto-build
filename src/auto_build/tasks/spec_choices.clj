(ns auto-build.tasks.spec-choices
  "The choices the specs of a project make by themselves, and the opinion given on each: a constraint or an open question
  of its PRD, a requirement naming who decided it, or when. The opinion is a comment above the choice, in its file:

  `// avis : accord 2026-12-26 0123456789ab — comment`

  The hexadecimal is the fingerprint of the choice judged, opinions left out: once the choice changes, the opinion no
  longer holds. `bb decisions`, in the monorepo, reads the specs with the functions here, and `auto-build.tasks.opinions`
  writes the opinions: what is judged, written and checked have the same fingerprints."
  (:require
   [auto-build.tasks.socle-registry :as registry]
   [babashka.fs                     :as fs]
   [clojure.string                  :as str]))

(def ^:private containers
  "The elements judged by their heading only: what they hold is judged by itself."
  #{"architecture" "container" "context" "module" "organization" "subdomain" "system"})

(def ^:private opinion-re
  #"(?m)^[ \t]*// avis : (accord|refus) (\d{4}-\d{2}-\d{2}) ([0-9a-f]{12})(?: — (.*))?\n")

(defn- one-line
  [s]
  (some-> s
          (str/replace #"\s+" " ")
          str/trim))

(defn- element-end
  "The offset in `text` where the element starting at `start` ends: after its closing brace, or at a blank line or the
  brace of its parent when it has none of its own. With `heading?`, before its opening brace."
  [text start heading?]
  (let [n (count text)]
    (loop [i start
           depth 0]
      (if (>= i n)
        n
        (let [c (.charAt ^String text i)]
          (cond
            (= \" c) (recur (loop [j (inc i)]
                              (cond
                                (>= j n) n
                                (= \\ (.charAt ^String text j)) (recur (+ 2 j))
                                (= \" (.charAt ^String text j)) (inc j)
                                :else (recur (inc j))))
                            depth)
            (str/starts-with? (subs text i (min n (+ 2 i))) "//")
            (recur (let [eol (str/index-of text "\n" i)] (or eol n)) depth)
            (= \{ c) (if (and heading? (zero? depth)) i (recur (inc i) (inc depth)))
            (= \} c) (cond
                       (zero? depth) i
                       (= 1 depth) (inc i)
                       :else (recur (inc i) (dec depth)))
            (and (zero? depth) (re-find #"^\n[ \t]*\n" (subs text i (min n (+ 200 i))))) i
            :else (recur (inc i) depth)))))))

(defn- element-line-end
  "The offset in `text` where the element starting at `start` ends, when it may have no brace and be followed at once by the
  next one: after its closing brace, or at the end of its last line, those indented more than its first one being its own."
  [text start]
  (let [indent (- start (inc (or (str/last-index-of text "\n" start) -1)))
        end (element-end text start false)
        brace (element-end text start true)]
    (loop [from start]
      (let [eol (str/index-of text "\n" from)]
        (cond
          (or (nil? eol) (>= eol end)) end
          ;; the brace is opened on this line: the element ends with it
          (< start brace eol) end
          (let [following (re-find #"^[ \t]*(?=\S)" (subs text (inc eol) end))]
            (or (nil? following) (<= (count following) indent)))
          eol
          :else (recur (inc eol)))))))

(defn- matches
  "What `f` tells of each match of `re` in `text`, given its groups, with where the first one starts."
  [text re f]
  (let [m (re-matcher re text)]
    (loop [found []]
      (if (.find m)
        (recur (conj found (assoc (f #(.group m (int %))) :start (.start m 1))))
        found))))

(defn- own-headings
  "Where the elements judged by themselves wherever they are start, in a text of extension `ext`."
  [ext text]
  (let [named (fn [g]
                {:kind (g 2)
                 :nom (g 3)
                 :titre (g 3)})]
    (case ext
      "sysreq" (matches text
                        #"(?m)^ +((REQ-[A-Z]+-\d+) \"([^\"]*)\")"
                        (fn [g]
                          {:kind "requirement"
                           :nom (g 2)
                           :titre (g 3)}))
      "prd"
      (matches
       text
       #"(?m)^ +((goal|feature|constraint|open-question|assumption|hypothesis|risk) (?:(FEAT-\d+) )?\"([^\"]*)\" \{)"
       (fn [g]
         {:kind (g 2)
          :nom (or (g 3) (g 4))
          :titre (one-line (g 4))}))
      "arch" (matches
              text
              #"(?m)^ *((architecture|system|externalSystem|container|component|environment) (\w+))"
              named)
      "domain"
      (concat
       (matches
        text
        #"(?m)^ *((organization|context|subdomain|module|entity|aggregate|invariant|reaction) (\w+))"
        named)
       ;; a rule named in the `invariants` of an element
       (matches text
                #"(?m)^ +((\w+) :: \"[^\"]*\" \{)"
                (fn [g]
                  {:kind "invariant"
                   :nom (g 2)
                   :titre (g 2)})))
      [])))

(def ^:private other-headings-re
  "By extension, where the elements judged by themselves only out of another one start: in an aggregate, a command is
  judged with it."
  {"prd"
   #"(?m)^ +((persona|job|journey|release|evidence|problem|vision|scope|non-goals)\b(?: \"([^\"]*)\"[^\"\n]*\{| \{| (?=\")))"
   "arch"
   #"(?m)^ +((person|boundedContext|interface|struct|typedef|enum|union|exception|channel|import|connect|provides|requires|consumes) +([^\n{:=]+))"
   "domain"
   #"(?m)^ +((command|query|event|value|enum|type|repository|service|interface|map|exposes|requires|depends on|(?:error|temporal|external|domain|application|infrastructure|spi|api) \w+)(?: +(\w[^\n{:]*)| (?=\{)))"})

(defn- spans
  "Where each of the `headings` starts and ends."
  [text headings]
  (for [{:keys [start kind]} headings]
    [start (element-end text start (contains? containers kind))]))

(defn headings
  "Where the elements of a text of extension `ext` start: `{:start :kind :nom :titre}` each, in order. Those of
  [[other-headings-re]] have `:line? true`, and are left out when another element holds them."
  [ext text]
  (let [own (own-headings ext text)]
    (->> (when-let [re (other-headings-re ext)]
           (matches text
                    re
                    (fn [g]
                      (let [nom (or (one-line (g 3)) (g 2))]
                        {:kind (g 2)
                         :nom nom
                         :titre nom
                         :line? true}))))
         (reduce (fn [[found held]
                      {:keys [start]
                       :as heading}]
                   (if (some (fn [[from to]] (< from start to)) held)
                     [found held]
                     [(conj found heading) (conj held [start (element-line-end text start)])]))
                 [[] (vec (spans text own))])
         first
         (concat own)
         (sort-by :start))))

(defn element-text
  "The text of the element of a `heading`, in a `text` of extension `ext`, without the opinions in it: what is judged."
  [ext text {:keys [start kind nom line?]}]
  (-> (cond
        ;; the text the registry of a project would read
        (= "sysreq" ext) (get-in (registry/requirements (str "  " (subs text start))) [nom :text])
        line? (subs text start (element-line-end text start))
        :else (subs text start (element-end text start (contains? containers kind))))
      (str/replace opinion-re "")
      str/trimr))

(defn choice?
  "Does the spec tell this element as a choice made, rather than describe the project? The constraints and the questions
  of a PRD are; a requirement is when it names who decided it, or when."
  [kind block]
  (or
   (contains? #{"constraint" "open-question"} kind)
   (and
    (= "requirement" kind)
    (some?
     (re-find
      #"[Dd]écisions? (?:d'\p{Lu}|de l'(?:éditeur|exploitant)|du mainteneur)|[Dd]écidée? (?:le \d|par )"
      (one-line block))))))

(defn opinion-above
  "The opinion written just above the offset `start` of `text`, with where its comment starts and ends."
  [text start]
  (let [line-start (inc (or (str/last-index-of text "\n" (dec start)) -1))
        before (when (pos? line-start)
                 (inc (or (str/last-index-of text "\n" (- line-start 2)) -1)))]
    (when before
      (when-let [[_ verdict le lu comment] (re-matches opinion-re (subs text before line-start))]
        {:from before
         :to line-start
         :avis (cond-> {:verdict verdict
                        :le le
                        :lu lu}
                 comment (assoc :commentaire comment))}))))

(defn decisions
  "The elements of the spec `file`, whose text is `text`, in order, with what tells one apart in a review:
  `{:id :start :kind :name :title :n :text :fingerprint}` each. `:n` tells apart those of the same kind and name, and
  `:id` stays the same when the text changes."
  [file text]
  (let [ext (fs/extension file)]
    (first
     (reduce (fn [[found seen]
                  {:keys [start kind nom titre]
                   :as heading}]
               (let [block (element-text ext text heading)
                     n (get seen [kind nom] 0)]
                 [(conj found
                        {:id (registry/fingerprint (pr-str [file kind nom n]))
                         :start start
                         :kind kind
                         :name nom
                         :title titre
                         :n n
                         :text block
                         :fingerprint (registry/fingerprint block)})
                  (update seen [kind nom] (fnil inc 0))]))
             [[] {}]
             (headings ext text)))))

(defn read-choices
  "The choices of the spec `file`, whose text is `text`, in order: `{:file :name :title :fingerprint :opinion}` each. A
  requirement of `judged`, setting a rule of the socle aside, is judged with that rule: it is not one."
  [file text judged]
  (for [{:keys [start kind name title fingerprint]
         block :text}
        (decisions file text)
        :when (and (choice? kind block) (not (contains? judged name)))]
    {:file file
     :name name
     :title title
     :fingerprint fingerprint
     :opinion (some-> (opinion-above text start)
                      :avis
                      (update :verdict keyword))}))

(def policies
  "The policies of the organisation, in the socle: each is judged by the rules of the socle coming from it."
  "organisation.prd")

(defn- spec-files
  "The specs of the project `app-dir`, by their path in it: the files of the socle are not choices of a project."
  [app-dir]
  (->> ["" "specs"]
       (mapcat (fn [dir]
                 (let [path (fs/path app-dir dir)]
                   (when (fs/directory? path) (fs/glob path "*.{prd,sysreq,arch,domain}")))))
       (remove #(or (= policies (fs/file-name %)) (str/starts-with? (fs/file-name %) "socle_")))
       (map #(str (fs/relativize app-dir %)))
       sort))

(defn choices
  "The choices of all the specs of the project `app-dir`."
  [app-dir]
  (let [judged (into #{} (keep :par) (vals (registry/entries (registry/read-registry app-dir))))]
    (mapcat #(read-choices % (slurp (str (fs/path app-dir %))) judged) (spec-files app-dir))))

(defn findings
  "The choices of the project `app-dir` left to review, changed since, or refused, as `[kind detail]` pairs."
  [app-dir]
  (registry/opinion-findings
   "choice of the project"
   (for [{:keys [name title]
          :as choice}
         (choices app-dir)]
     (assoc choice
            :label (if (= name title) (str "« " name " »") (str name " « " title " »"))
            :short name))))
