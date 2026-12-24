(ns auto-build.tasks.steps-test
  (:require
   [auto-build.tasks.steps  :as sut]
   [auto-build.test-helpers :as th]
   [babashka.fs             :as fs]
   [clojure.string          :as str]
   [clojure.test            :refer [deftest is testing]]))

(def sha (str/join (repeat 40 "a")))

(def workflow
  (str "    uses: ./.github/workflows/vulnerabilities.yml\n"
       "      - uses: actions/checkout@"
       sha
       " # v7.0.1\n"
       "        uses: DeLaGuardo/setup-clojure@"
       sha
       " #v13.8.0\n"
       "      - uses: \"github/codeql-action/init@v4\"\n" "      - uses: docker://alpine:3.20\n"
       "      - uses: x/y@" sha
       "\n" "      # uses: old/step@v1\n"))

(deftest occurrences-test
  (testing
    "REQ-MNT-028 each third-party step has the version of its comment, else of its tag; a local one is none"
    (is (= [["actions/checkout" "7.0.1"]
            ["DeLaGuardo/setup-clojure" "13.8.0"]
            ["github/codeql-action" "4"]
            [nil nil]
            ["x/y" nil]]
           (map (juxt :step :version) (sut/occurrences workflow))))))

(deftest project-steps-test
  (testing "REQ-MNT-028 the workflows and the composite actions are read, each step once"
    (let [dir (th/temp-dir)]
      (doseq [f [".github/workflows/a.yml"
                 ".github/actions/tools/action.yml"
                 ".github/workflows/b.yaml"]
              :let [f (fs/path dir f)]]
        (fs/create-dirs (fs/parent f))
        (spit
         (str f)
         (if (str/ends-with? (str f) "action.yml") "    - uses: c/d@v2\n" "  - uses: a/b@v1\n")))
      (is (= ["a/b@v1" "c/d@v2"] (map :uses (sut/project-steps dir))))
      (testing "REQ-MNT-028 through a symbolic link too"
        (let [link (str (fs/path (th/temp-dir) "link"))]
          (fs/create-sym-link link dir)
          (is (= ["a/b@v1" "c/d@v2"] (map :uses (sut/project-steps link)))))))))

(defn- advisory
  [step & [range & more]]
  {"affected" [(merge {"package" {"ecosystem" sut/ecosystem
                                  "name" step}
                       "ranges" [{"type" "ECOSYSTEM"
                                  "events" range}]}
                      (first more))]})

(deftest affected-test
  (testing "REQ-MNT-028 an advisory reaches the versions of its ranges, compared number by number"
    (let [a (advisory "a/b" [{"introduced" "4.0.0"} {"fixed" "4.1.3"}])]
      (is (= {"3.9" false
              "4" true
              "4.1.2" true
              "4.1.3" false
              "4.1.10" false}
             (into {}
                   (map (juxt identity #(sut/affected? a "a/b" %)))
                   ["3.9" "4" "4.1.2" "4.1.3" "4.1.10"])))
      (is (not (sut/affected? a "a/c" "4.1.2")))))
  (testing "REQ-MNT-028 a range without fix ends where the advisory says, else never"
    (let [open [{"introduced" "0"}]
          bounded (advisory "a/b"
                            open
                            {"database_specific" {"last_known_affected_version_range"
                                                  "<= 3.28.2"}})]
      (is (sut/affected? (advisory "a/b" open) "a/b" "99"))
      (is (sut/affected? bounded "a/b" "3.28.2"))
      (is (not (sut/affected? bounded "a/b" "3.28.3")))
      (is (sut/affected? (advisory "a/b" [{"introduced" "0"} {"last_affected" "2"}]) "a/b" "2.0"))
      (is (not (sut/affected? (advisory "a/b" [{"introduced" "0"} {"last_affected" "2"}])
                              "a/b"
                              "2.0.1")))))
  (testing "REQ-MNT-028 a version listed alone is reached"
    (is (sut/affected? (advisory "a/b" [] {"versions" ["1"]}) "a/b" "1.0.0"))))

(deftest fixes-test
  (let [peeled (str/join (repeat 40 "b"))
        tags (sut/tag-commits [(str sha "\trefs/tags/v4")
                               (str sha "\trefs/tags/v4.1.2")
                               (str sha "\trefs/tags/v4.1.3")
                               (str peeled "\trefs/tags/v4.1.3^{}")
                               (str sha "\trefs/tags/v4.2.0")])
        advisory (advisory "a/b" [{"introduced" "4.0.0"} {"fixed" "4.1.3"}])
        found [{:step ["a/b" "4.1.2"]
                :id "GHSA-1"
                :advisory advisory}]
        used [{:step "a/b"
               :version "4.1.2"
               :uses "a/b/sub@x"}]]
    (testing
      "REQ-MNT-028 the first full version none of the advisories reaches, at the commit of its code"
      (is (= ["4.1.3" peeled] (sut/fixed-version "a/b" "4.1.2" [advisory] tags))))
    (testing "REQ-MNT-027 the correction of a step is the line to write"
      (is (str/includes? (sut/fixes-markdown found used (constantly tags))
                         (str "`a/b/sub@" peeled " # v4.1.3`")))
      (is (str/includes? (sut/fixes-markdown found used (constantly {})) "Aucune version corrigée"))
      (is (= "" (sut/fixes-markdown [] used (constantly tags)))))))
