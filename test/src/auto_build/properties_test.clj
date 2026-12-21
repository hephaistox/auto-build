(ns auto-build.properties-test
  "Properties checked on generated inputs (socle:REQ-STR-001): the invariants of the domain model, the requirements
  that hold for any input, and the round trips."
  (:require
   [auto-build.code.formatter       :as formatter]
   [auto-build.os.edn-utils         :as edn-utils]
   [auto-build.tasks.cooldown       :as cooldown]
   [auto-build.tasks.deploy         :as deploy]
   [auto-build.tasks.deps-used      :as deps-used]
   [auto-build.tasks.examples       :as examples]
   [auto-build.tasks.maintenance    :as maintenance]
   [auto-build.tasks.socle-registry :as socle-registry]
   [auto-build.tasks.tool-versions  :as tool-versions]
   [babashka.fs                     :as fs]
   [clojure.string                  :as str]
   [clojure.test                    :refer [deftest is testing]]
   [clojure.test.check              :as tc]
   [clojure.test.check.generators   :as gen]
   [clojure.test.check.properties   :as prop]))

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

(deftest version-tags-property
  (testing "REQ-PUB-012 a version is issued from one of its candidates, whatever its number"
    (is (passes? 100
                 (prop/for-all [v tool-version n gen/nat other tool-version]
                               (let [rc (str v "-rc." n)]
                                 (and (deploy/candidate? rc)
                                      (not (deploy/candidate? v))
                                      (= rc (deploy/candidate-of v [rc]))
                                      (or (= v other)
                                          (nil?
                                           (deploy/candidate-of v [(str other "-rc." n)]))))))))))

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
