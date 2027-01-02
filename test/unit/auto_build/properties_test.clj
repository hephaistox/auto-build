(ns auto-build.properties-test
  "Properties checked on generated inputs (socle:REQ-STR-001): the invariants of the domain model, the requirements
  that hold for any input, and the round trips."
  (:require
   [auto-build.code.formatter        :as formatter]
   [auto-build.data.fixed-size-queue :as queue]
   [auto-build.echo.headers          :as headers]
   [auto-build.os.cli-opts           :as cli-opts]
   [auto-build.os.edn-utils          :as edn-utils]
   [auto-build.project.deps          :as deps]
   [auto-build.tasks.contents        :as contents]
   [auto-build.tasks.cooldown        :as cooldown]
   [auto-build.tasks.copy            :as copy]
   [auto-build.tasks.deploy          :as deploy]
   [auto-build.tasks.deps-used       :as deps-used]
   [auto-build.tasks.examples        :as examples]
   [auto-build.tasks.maintenance     :as maintenance]
   [auto-build.tasks.opinions        :as opinions]
   [auto-build.tasks.repo-state      :as repo-state]
   [auto-build.tasks.resources       :as resources]
   [auto-build.tasks.socle-registry  :as socle-registry]
   [auto-build.tasks.spec-agreement  :as spec-agreement]
   [auto-build.tasks.spec-choices    :as spec-choices]
   [auto-build.tasks.steps           :as steps]
   [auto-build.tasks.tool-versions   :as tool-versions]
   [auto-build.tasks.vulns           :as vulns]
   [babashka.fs                      :as fs]
   [clojure.string                   :as str]
   [clojure.test                     :refer [deftest is testing]]
   [clojure.test.check               :as tc]
   [clojure.test.check.generators    :as gen]
   [clojure.test.check.properties    :as prop]))

(defn- passes?
  "Does `property` hold on `n` generated inputs? The failing case is printed when not."
  [n property]
  (let [{:keys [pass?]
         :as res}
        (tc/quick-check n property)]
    (when-not pass? (prn (select-keys res [:shrunk :fail])))
    pass?))

(def word (gen/not-empty (gen/fmap str/join (gen/vector gen/char-alphanumeric 1 8))))

(def blank (gen/fmap str/join (gen/not-empty (gen/vector (gen/elements [" " "\t" "\n" "  "])))))

(deftest fingerprint-property
  (testing "REQ-MNT-016 the fingerprint of a requirement ignores its blanks, whatever the text"
    (is (passes? 100
                 (prop/for-all
                  [words (gen/not-empty (gen/vector word)) blanks (gen/vector blank 20)]
                  (= (socle-registry/fingerprint (str/join " " words))
                     (socle-registry/fingerprint
                      (str (first blanks)
                           (str/join ""
                                     (interleave words (concat (rest blanks) (repeat " "))))))))))))

(def socle-graph
  "A socle of 1 to 6 files, each including some of the files before it: `{file [included...]}`."
  (gen/let [n (gen/choose 1 6)
            includes (apply gen/tuple
                            (for [i (range n)] (gen/vector (gen/choose 0 (max 0 (dec i))) 0 i)))]
    (into (sorted-map)
          (for [i (range n)]
            [(str "socle_f" i ".sysreq")
             (vec (distinct
                   (for [j (nth includes i) :when (< j i)] (str "socle_f" j ".sysreq"))))]))))

(deftest applicable-files-property
  (testing
    "REQ-MNT-016 each file applied once, every file it includes before it, whatever the inclusions"
    (is
     (passes?
      30
      (prop/for-all
       [graph socle-graph adopted-idx (gen/vector gen/nat 1 3)]
       (let [dir (fs/create-temp-dir)
             files (vec (keys graph))
             adopted (distinct (map #(nth files (mod % (count files))) adopted-idx))]
         (doseq [[f inc] graph]
           (spit
            (str (fs/path dir f))
            (str "// Inclut : " (if (seq inc) (str/join ", " inc) "aucun autre fichier") "\n")))
         (let [{:keys [files missing without-includes]} (socle-registry/applicable-files (str dir)
                                                                                         adopted)
               position (zipmap files (range))]
           (fs/delete-tree dir)
           (and (= files (distinct files))
                (every? (set files) adopted)
                (empty? missing)
                (empty? without-includes)
                (every? (fn [f] (every? #(< (position %) (position f)) (graph f))) files)))))))))

(deftest edn-round-trip-property
  (testing "REQ-PRJ-005 an edn written then read gives back the same value"
    (is (passes? 10
                 (prop/for-all [m
                                (gen/map gen/keyword
                                         (gen/one-of [gen/small-integer word (gen/vector word 0 3)])
                                         {:max-elements 5})]
                               (let [f (str (fs/path (fs/create-temp-dir) "x.edn"))]
                                 (edn-utils/write-edn f nil m)
                                 (= m (:edn (edn-utils/read-edn nil f)))))))))

(def tool-version (gen/fmap #(str/join "." %) (gen/vector (gen/choose 0 30) 3)))

(deftest replace-versions-property
  (testing
    "REQ-MNT-012 every version written takes the latest one, and replacing again changes nothing"
    (is (passes? 100
                 (prop/for-all
                  [current tool-version latest tool-version]
                  (let [text (str "BB_VERSION=" current "\nCLJ_KONDO_VERSION=" current "\n")
                        once (tool-versions/replace-versions text (constantly latest))]
                    (and (= once (tool-versions/replace-versions once (constantly latest)))
                         (every? #(= latest (:version %)) (tool-versions/occurrences once)))))))))

(def instant (gen/fmap #(java.time.Instant/ofEpochSecond %) (gen/choose 0 2000000000)))

(deftest cooldown-property
  (testing "socle:REQ-MAJ-007 a version old enough stays so later, an unknown date never is"
    (is (passes? 200
                 (prop/for-all [published instant now instant later (gen/choose 0 100000000)]
                               (and (not (cooldown/old-enough? nil now))
                                    (or (not (cooldown/old-enough? published now))
                                        (cooldown/old-enough? published
                                                              (.plusSeconds ^java.time.Instant now
                                                                            later))))))))
  (testing "REQ-MNT-022 every version too recent is excluded, the old enough ones are not"
    (is
     (passes? 100
              (prop/for-all [ages (gen/vector (gen/choose 0 20) 1 5)]
                            (let [now (java.time.Instant/parse "2026-12-21T00:00:00Z")
                                  outdated (map-indexed (fn [i _]
                                                          {:name (str "lib/l" i)
                                                           :latest-version "2.0"})
                                                        ages)
                                  published-on (fn [lib _]
                                                 (.minus now
                                                         (java.time.Duration/ofDays
                                                          (nth ages (parse-long (subs lib 5))))))
                                  excluded (maintenance/cooldown-excluded
                                            #{}
                                            (fn [ex] (remove #(ex (str (:name %) "@2.0")) outdated))
                                            published-on
                                            now)]
                              (every? (fn [[i age]]
                                        (= (< age cooldown/days)
                                           (contains? excluded (str "lib/l" i "@2.0"))))
                                      (map-indexed vector ages))))))))

(deftest drift-property
  (testing "REQ-EXM-002 an output equal to the expected one shows no drift, whatever its lines"
    (is (passes? 100
                 (prop/for-all [lines (gen/vector word)] (nil? (examples/drift lines lines)))))))

(deftest no-result-property
  (testing
    "REQ-EXM-004 a block no result follows is read without one, and accepts whatever it prints"
    (is (passes? 100
                 (prop/for-all [code word prose word printed (gen/vector word)]
                               (let [[{:keys [expected]}] (examples/parse-blocks
                                                           (str "#+begin_src clojure\n" code
                                                                "\n#+end_src\n\n" prose))]
                                 (and (empty? expected)
                                      (nil? (examples/drift expected printed)))))))))

(deftest contents-property
  (testing "REQ-MNT-036 each development file and each file nothing cites is refused, and no other"
    (is (passes? 100
                 (prop/for-all
                  [kinds (gen/vector (gen/elements [:cited :unused :development]) 0 8)]
                  (let [named (map-indexed
                               (fn [i kind]
                                 [(str "d" i "/f" i (if (= :development kind) ".map" ".png")) kind])
                               kinds)
                        files (cons "index.html" (map first named))
                        text (str/join " "
                                       (for [[file kind] named :when (not= :unused kind)] file))]
                    (= (sort (for [[file kind] named :when (not= :cited kind)] [kind file]))
                       (sort (contents/refused files {"index.html" text} [])))))))))

(defn- spec
  "A spec of requirements, `texts` by number, `above` giving the comment above each, if any."
  ([texts] (spec texts (constantly nil)))
  ([texts above]
   (str
    "requirements \"R\" scoped-to C {\n"
    (str/join
     "\n"
     (for [[i text] (sort texts)]
       (str (above i) "  REQ-A-" i " \"T\" : ubiquitous\n    \"" text "\"\n    priority must\n")))
    "}\n")))

(defn- spec-fingerprints
  [text]
  (into {} (map (juxt :name :fingerprint)) (spec-choices/decisions "a.sysreq" text)))

(def ^:private texts (gen/map (gen/choose 1 9) word))

(deftest agreement-property
  (testing
    "REQ-MNT-039 each element added, changed or removed without an agreement on its text is named, and no other"
    (is
     (passes? 100
              (prop/for-all
               [before texts now texts agreed (gen/set (gen/choose 1 9))]
               (let [prints (spec-fingerprints (spec now))
                     gone (spec-fingerprints (spec before))
                     above #(when (agreed %)
                              (str "  // avis : accord 2027-01-01 " (prints (str "REQ-A-" %)) "\n"))
                     messages [(str/join "\n"
                                         (for [i agreed
                                               :when (and (before i) (not (now i)))]
                                           (str "Retrait accepté : REQ-A-" i
                                                " 2027-01-01 " (gone (str "REQ-A-" i)))))]]
                 (= (set (for [i (range 1 10)
                               :when (and (not= (before i) (now i)) (not (agreed i)))]
                           (str "REQ-A-" i)))
                    (set (map :name
                              (spec-agreement/findings {"a.sysreq" (spec before)}
                                                       {"a.sysreq" (spec now above)}
                                                       messages))))))))))

(deftest opinions-property
  (testing
    "REQ-MNT-038 each opinion on a text unchanged is read again above it, the others are left out, nothing else changes"
    (is
     (passes? 100
              (prop/for-all
               [now
                texts
                stale
                (gen/set (gen/choose 1 9))
                verdict
                (gen/elements [:accord :refus])
                comment
                word]
               (let [text (spec now)
                     by-id (for [{:keys [id name fingerprint]} (spec-choices/decisions "a.sysreq"
                                                                                       text)]
                             [id {:verdict verdict
                                  :le "2027-01-01"
                                  :lu (if (stale (parse-long (subs name 6))) "old" fingerprint)
                                  :commentaire comment}])
                     [written outcomes] (opinions/write-in-spec "a.sysreq" text by-id)]
                 (and (= text (str/replace written #"(?m)^ *// avis : .*\n" ""))
                      (every? (fn [{:keys [id start name fingerprint]}]
                                (let [{:keys [avis]} (spec-choices/opinion-above written start)]
                                  (if (stale (parse-long (subs name 6)))
                                    (and (nil? avis) (= :changed (outcomes id)))
                                    (and (= :written (outcomes id))
                                         (= {:verdict (clojure.core/name verdict)
                                             :le "2027-01-01"
                                             :lu fingerprint
                                             :commentaire comment}
                                            avis)))))
                              (spec-choices/decisions "a.sysreq" written)))))))))

(deftest example-blocks-property
  (testing
    "auMoinsUnBloc REQ-EXM-001 every clojure block of an example file is read, none when it has no block"
    (is (passes? 100
                 (prop/for-all [codes (gen/vector word 0 4) prose (gen/vector word 0 3)]
                               (let [org (str/join
                                          "\n"
                                          (concat prose
                                                  (mapcat
                                                   (fn [c] ["#+begin_src clojure" c "#+end_src" ""])
                                                   codes)))]
                                 (= codes (map :code (examples/parse-blocks org)))))))))

(deftest formatter-setup-property
  (testing
    "formateurPret REQ-QUA-002 zprint is ready only when its configuration searches the project one"
    (is (passes?
         50
         (prop/for-all
          [search gen/boolean other (gen/map gen/keyword gen/small-integer {:max-elements 3})]
          (let [f (str (fs/path (fs/create-temp-dir) ".zprintrc"))]
            (spit f (pr-str (assoc (dissoc other :search-config?) :search-config? search)))
            (= (if search :success :fail) (:status (formatter/formatter-setup {} f)))))))))

(deftest pinned-shas-property
  (testing "REQ-PUB-011 the sha pinned for a dependency is found wherever it is nested"
    (is (passes? 100
                 (prop/for-all [path (gen/vector gen/keyword 0 4) sha word]
                               (= #{sha}
                                  (deploy/pinned-shas
                                   (assoc-in {} (conj path 'com.github.x/y) {:git/sha sha})
                                   'com.github.x/y)))))))

(deftest namespace-of-path-property
  (testing "REQ-MNT-023 the namespace of a source file is found back from its path"
    (is (passes? 100
                 (prop/for-all
                  [parts
                   (gen/vector (gen/fmap str/lower-case word) 1 4)
                   ext
                   (gen/elements ["clj" "cljc" "cljs"])]
                  (= (str/join "." parts)
                     (deps-used/path->ns
                      (str (str/join "/" (map #(str/replace % "-" "_") parts)) "." ext))))))))

(deftest verbosity-property
  (testing "REQ-CLI-004 the verbosity is the number of -v and --verbose, whatever the other options"
    (is (passes? 100
                 (prop/for-all [args (gen/vector (gen/elements ["-v" "--verbose" "-h"]))]
                               (= (count (remove #{"-h"} args))
                                  (get-in (cli-opts/parse-cli-args
                                           args
                                           (concat cli-opts/help-options cli-opts/verbose-options))
                                          [:options :verbose]
                                          0)))))))

(defn- margin
  "The number of spaces before `text` in `out`, its colors removed."
  [out text]
  (let [line (->> (str/split-lines (str/replace out #"\u001b\[[0-9;]*m" ""))
                  (filter #(str/ends-with? % (str " " text)))
                  last)]
    (count (take-while #{\space} line))))

(deftest indentation-property
  (testing
    "REQ-SOR-001 REQ-SOR-003 each level is one space to the right, a message two more than the last title"
    (is
     (passes? 100
              (prop/for-all [levels
                             (gen/not-empty (gen/vector (gen/elements [1 2 3])))
                             titles
                             (gen/vector (gen/fmap #(str "t" %) word) 100)
                             message
                             (gen/fmap #(str "m" %) word)]
                            (every? (fn [[level title]]
                                      (let [print-title ({1 headers/h1
                                                          2 headers/h2
                                                          3 headers/h3}
                                                         level)
                                            out (with-out-str (print-title title)
                                                              (headers/normalln message))]
                                        (and (str/includes? out (str "* " title))
                                             (= (dec level) (margin out title))
                                             ;; the title starts after its margin and `* `
                                             (= (+ (dec level) 2 2) (margin out message)))))
                                    (map vector levels titles)))))))

(deftest hephaistox-deps-property
  (testing
    "REQ-PRJ-003 REQ-PRJ-011 each hephaistox dependency is given with its path and whether it is local, the others left out"
    (is
     (passes?
      50
      (prop/for-all
       [libs
        (gen/vector-distinct word {:max-elements 6})
        kinds
        (gen/vector (gen/tuple gen/boolean gen/boolean) 6)]
       (let [deps-map (into {}
                            (map (fn [lib [hephaistox? local?]]
                                   [(symbol (if hephaistox? "com.github.hephaistox" "org.other")
                                            (str "l" lib))
                                    (if local?
                                      {:local/root (str "../" lib)
                                       :hephaistox/dir (str "../" lib)}
                                      {:git/sha lib
                                       :hephaistox/dir (str "../" lib)})])
                                 libs
                                 kinds))
             expected (into {}
                            (keep (fn [[lib dep]]
                                    (when (= "com.github.hephaistox" (namespace lib))
                                      [[:deps lib] (contains? dep :local/root)])))
                            deps-map)
             dir (str (fs/create-temp-dir))
             by-path #(into {} (map (juxt :path :is-local?)) %)]
         (spit (str (fs/path dir "bb.edn")) (pr-str {:deps deps-map}))
         (let [flat (deps/flatten-deps (deps/extract-paths-to-deps {:deps deps-map}) ".")
               in-bb (deps/bb-hephaistox-deps {} dir)]
           (fs/delete-tree dir)
           (and (= expected (by-path flat))
                (= expected (by-path in-bb))
                (every? #(= (:hephaistox/dir (:dep %)) (:dir %)) flat)))))))))

(deftest bounded-output-property
  (testing "REQ-NFR-004 a queue keeps the last lines, never more than its size, whatever the output"
    (is (passes? 100
                 (prop/for-all [size (gen/choose 1 20) lines (gen/vector gen/small-integer 0 60)]
                               (= (take-last size lines)
                                  (seq (queue/content
                                        (reduce queue/enqueue (queue/init size) lines)))))))))

(deftest snapshot-round-trip-property
  (testing "REQ-MNT-012 a date of the Ubuntu archive written then read is the same day at midnight"
    (is (passes? 100
                 (prop/for-all [now instant]
                               (let [written
                                     (tool-versions/latest-ubuntu-snapshot "19600101T000000Z" now)]
                                 (= (tool-versions/snapshot-date written)
                                    (-> ^java.time.Instant now
                                        (.minus (java.time.Duration/ofDays cooldown/days))
                                        (.truncatedTo java.time.temporal.ChronoUnit/DAYS)))))))))

(deftest findings-property
  (testing "REQ-MNT-024 each thing left in progress is told once, the kept branches are not"
    (is
     (passes? 100
              (prop/for-all [stashes
                             (gen/vector word 0 4)
                             unpushed
                             (gen/vector word 0 4)
                             branches
                             (gen/vector-distinct word {:max-elements 5})
                             kept
                             (gen/vector word 0 2)
                             numbers
                             (gen/vector gen/nat 0 4)]
                            (let [issues (map (fn [n]
                                                {"number" n
                                                 "title" "t"})
                                              numbers)
                                  found (repo-state/findings {:stashes stashes
                                                              :unpushed unpushed
                                                              :local-branches (concat kept branches)
                                                              :remote-branches branches
                                                              :issues issues
                                                              :prs issues}
                                                             kept)
                                  told (fn [kind] (map second (filter #(= kind (first %)) found)))
                                  others (remove (set kept) branches)]
                              (and (= stashes (told "stash"))
                                   (= unpushed (told "unpushed commit"))
                                   (= others (told "local branch") (told "remote branch"))
                                   (= (count numbers)
                                      (count (told "open issue"))
                                      (count (told "open pull request"))))))))))

(deftest wildcard-property
  (testing "REQ-EXM-003 a line with ... accepts any line, whatever is around it"
    (is (passes? 200
                 (prop/for-all
                  [before gen/string-ascii after gen/string-ascii actual gen/string-ascii]
                  (nil? (examples/drift [(str before "..." after)] [actual])))))))

(def version (gen/fmap #(str/join "." %) (gen/vector (gen/choose 0 30) 1 4)))

(deftest step-versions-property
  (testing
    "REQ-MNT-028 an advisory reaches a version from the one introducing it to the one fixing it, excluded"
    (is (passes? 300
                 (prop/for-all
                  [[introduced fixed]
                   (gen/fmap #(sort steps/compare-versions %) (gen/tuple version version))
                   v
                   version]
                  (= (and (<= 0 (steps/compare-versions v introduced))
                          (neg? (steps/compare-versions v fixed)))
                     (steps/affected? {"affected" [{"package" {"ecosystem" steps/ecosystem
                                                               "name" "a/b"}
                                                    "ranges" [{"events" [{"introduced" introduced}
                                                                         {"fixed" fixed}]}]}]}
                                      "a/b"
                                      v))))))
  (testing "REQ-MNT-028 the order of the versions is one"
    (is (passes? 300
                 (prop/for-all [a version b version]
                               (and (zero? (steps/compare-versions a (str a ".0")))
                                    (= (steps/compare-versions a b)
                                       (- (steps/compare-versions b a)))))))))

(def env-file
  (gen/fmap (fn [m] (str (str/join "\n" (map (fn [[k v]] (str "# " v "\n" k "=" v)) m)) "\n"))
            (gen/map (gen/fmap #(str "K" %) (gen/choose 0 12)) word {:min-elements 1})))

(deftest merge-env-property
  (testing
    "REQ-DEV-007 the copy of an env file gives the values of the source, and keeps the others of the project"
    (let [env #(into {} (map (comp vec rest)) (re-seq #"(?m)^(\w+)=(.*)$" %))]
      (is (passes? 200
                   (prop/for-all [source env-file text env-file]
                                 (let [merged (copy/merge-env source text)]
                                   (and (= (merge (env text) (env source)) (env merged))
                                        (= merged (copy/merge-env source merged))))))))))

(deftest compiled-closure-property
  (testing
    "REQ-MNT-026 a dependency declared compiled is delivered with all it brings, and nothing else"
    (is
     (passes?
      200
      (prop/for-all
       [edges
        (gen/vector (gen/tuple (gen/choose 0 9) (gen/choose 0 9)) 0 20)
        libs
        (gen/not-empty (gen/vector (gen/choose 0 9)))]
       (let [dependents
             (reduce (fn [acc [requiring lib]] (update acc lib (fnil conj #{}) requiring)) {} edges)
             delivered (vulns/with-dependencies libs dependents)]
         (and (every? delivered libs)
              ;; what a delivered one requires is delivered
              (every? (fn [[requiring lib]] (or (not (delivered requiring)) (delivered lib))) edges)
              ;; and is delivered only what one requires, or what is declared
              (every? (fn [lib] (or (some #{lib} libs) (some delivered (dependents lib))))
                      delivered))))))))

(deftest resources-property
  (testing "REQ-MNT-029 a resource is told exactly when the list does not give its path"
    (is (passes? 200
                 (prop/for-all
                  [listed (gen/vector-distinct word) others (gen/vector-distinct word)]
                  (let [path #(str "img/" % ".png")
                        others (remove (set listed) others)
                        text (str/join "\n" (map #(str "| " (path %) " | CC0 |") listed))]
                    (= (sort (map path others))
                       (resources/missing (map path (concat listed others)) ["img"] text))))))))

(deftest undeclared-consumers-property
  (testing "REQ-PUB-013 every repository pinning the library is either declared or told"
    (is (passes? 200
                 (prop/for-all
                  [using (gen/vector-distinct word) declared (gen/vector-distinct word)]
                  (let [repo #(str "o/" %)
                        told (deploy/declaration-gaps {:consumers (map repo declared)}
                                                      (zipmap (map repo (concat using declared))
                                                              (repeat "main"))
                                                      (map repo using))]
                    (= (set (map #(str (repo %) " pins it without being declared")
                                 (remove (set declared) using)))
                       (set told))))))))

(deftest choose-version-property
  (testing
    "REQ-MNT-022 without a security fix, no version too recent is ever adopted, and the latest old enough is"
    (is (passes? 200
                 (prop/for-all
                  [versions (gen/vector-distinct (gen/choose 1 30)) old (gen/set (gen/choose 1 30))]
                  (let [versions (sort > versions)]
                    (= (or (first (filter old versions)) 0)
                       (tool-versions/choose-version 0 versions old (constantly false)))))))))
