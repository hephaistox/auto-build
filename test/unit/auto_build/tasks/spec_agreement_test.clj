(ns auto-build.tasks.spec-agreement-test
  (:require
   [auto-build.tasks.spec-agreement :as sut]
   [auto-build.test-helpers         :as th]
   [babashka.fs                     :as fs]
   [cheshire.core                   :as json]
   [clojure.string                  :as str]
   [clojure.test                    :refer [deftest is testing]]))

(defn- requirement
  [id text]
  (str "  " id " \"T\" : ubiquitous\n    \"" text "\"\n    priority must\n"))

(defn- sysreq
  [& requirements]
  (str "requirements \"R\" scoped-to C {\n" (str/join "\n" requirements) "}\n"))

(defn- fingerprint [text] (:fingerprint (first (sut/elements {"a.sysreq" (sysreq text)}))))

(defn- judged
  "`text` with the opinion `verdict` above it, on the text `lu`."
  [verdict text lu]
  (str "  // avis : " verdict " 2027-01-01 " (fingerprint lu) "\n" text))

(defn- told
  "The findings from the spec `before` to `now`, as `[name change lacks]`."
  [before now & messages]
  (map (juxt :name :change :lacks) (sut/findings {"a.sysreq" before} {"a.sysreq" now} messages)))

(deftest findings-test
  (let [one (requirement "REQ-A-1" "One.")
        two (requirement "REQ-A-2" "Two.")
        two' (requirement "REQ-A-2" "Two, changed.")]
    (testing "REQ-MNT-039 what is added or changed needs an agreement on its very text"
      (is (= [["REQ-A-2" :added "not agreed"]] (told (sysreq one) (sysreq one two))))
      (is (= [["REQ-A-2" :changed "not agreed"]] (told (sysreq one two) (sysreq one two'))))
      (is (= [["REQ-A-2" :changed "changed since the opinion on it"]]
             (told (sysreq one two) (sysreq one (judged "accord" two' two)))))
      (is (= [["REQ-A-2" :added "refused"]]
             (told (sysreq one) (sysreq one (judged "refus" two two)))))
      (is (empty? (told (sysreq one two) (sysreq one (judged "accord" two' two'))))))
    (testing
      "REQ-MNT-039 what is delivered already, moved or laid out otherwise is not to be agreed"
      (is (empty? (told (sysreq one two)
                        (sysreq two (str/replace one "ubiquitous\n  " "ubiquitous\n      ")))))
      (is (empty? (sut/findings {"a.sysreq" (sysreq one two)}
                                {"a.sysreq" (sysreq one)
                                 "specs/b.sysreq" (sysreq two)}
                                []))
          "in another file")
      (is (empty? (told (sysreq one) (sysreq (judged "refus" one two)))) "an opinion alone"))
    (testing "REQ-MNT-039 a removal is agreed in the message of a commit, on the text removed"
      (let [line #(str "Title\n\nRetrait accepté : " %1 " 2027-01-01 " (fingerprint %2) "\n")]
        (is (= [["REQ-A-2" :removed "its removal is not agreed"]]
               (told (sysreq one two) (sysreq one) "Title" nil)
               (told (sysreq one two) (sysreq one) (line "REQ-A-1" two))))
        (is (= [["REQ-A-2" :removed "its removal was agreed on another text"]]
               (told (sysreq one two) (sysreq one) (line "REQ-A-2" two'))))
        (is (empty? (told (sysreq one two) (sysreq one) "Other" (line "REQ-A-2" two))))))
    (testing "REQ-MNT-039 renamed, an element is removed, then added"
      (is (= [["REQ-A-3" :added "not agreed"] ["REQ-A-2" :removed "its removal is not agreed"]]
             (told (sysreq two) (sysreq (requirement "REQ-A-3" "Two."))))))
    (testing "REQ-MNT-039 the same element twice, removed once"
      (is (= 1 (count (told (sysreq one one) (sysreq one))))))
    (testing "REQ-MNT-039 a product, whose name may hold spaces"
      (let [prd #(str "product \"P\" {\n  constraint \"Two words\" {\n    statement \""
                      %
                      "\"\n  }\n}\n")
            [{:keys [name change fingerprint]}]
            (sut/findings {"p.prd" (prd "A")} {"p.prd" "product \"P\" {\n}\n"} [])]
        (is (= ["Two words" :removed] [name change]))
        (is (empty? (sut/findings {"p.prd" (prd "A")}
                                  {}
                                  [(str "T\n\nRetrait accepté : Two words 2027-01-01 "
                                        fingerprint)])))))))

(defn- commit!
  [dir file text message]
  (fs/create-dirs (fs/parent (fs/path dir file)))
  (spit (str (fs/path dir file)) text)
  (th/git dir "add" "-A")
  (th/git dir "commit" "-q" "-m" message))

(defn- checked
  "What [[sut/check]] answers on `dir`: its exit code, and what it prints."
  [dir & args]
  (let [printed (atom [])]
    [(apply sut/check (th/recording-printers printed) dir args)
     (str/join "\n" (map second @printed))]))

(deftest check-test
  (let [one (requirement "REQ-A-1" "One.")
        two (requirement "REQ-A-2" "Two.")
        dir (th/git-repo true)]
    (commit! dir "specs/a.sysreq" (sysreq one) "delivered")
    (th/git dir "push" "-q" "origin" "main")
    (testing "REQ-MNT-039 a work that leaves the specs as they are is accepted"
      (commit! dir "code" "x" "code")
      (is (= [0 ""] (checked dir))))
    (testing
      "REQ-MNT-039 each element not agreed is named, with its file, from any directory of the project"
      (commit! dir "specs/a.sysreq" (sysreq one two) "spec")
      (let [[code text] (checked (fs/path dir "specs"))]
        (is (= 1 code))
        (is (str/includes? text "specs/a.sysreq - REQ-A-2 « T », added: not agreed"))
        (is (not (str/includes? text "REQ-A-1"))))
      (commit! dir "specs/a.sysreq" (sysreq one (judged "accord" two two)) "agreed")
      (is (= [0 ""] (checked dir))))
    (testing
      "REQ-MNT-039 a removal is agreed by a commit, or by the message they will be gathered under"
      (commit! dir "specs/a.sysreq" (sysreq) "removed")
      (let [line (str "Retrait accepté : REQ-A-1 2027-01-01 " (fingerprint one))
            [code text] (checked dir)]
        (is (= 1 code))
        (is (str/includes? text (str/replace line "2027-01-01" "<date>")))
        (is (= 0 (first (checked dir (str "M\n\n" line)))))
        (commit! dir "code" "y" (str "M\n\n" line))
        (is (= 0 (first (checked dir))))))
    (testing "REQ-MNT-039 what arrived meanwhile on the branch is not a change of the work"
      (let [work (first (th/git dir "rev-parse" "HEAD"))]
        (th/git dir "switch" "-q" "-c" "other" "origin/main")
        (commit! dir "specs/b.sysreq" (sysreq two) "another work")
        (th/git dir "push" "-q" "origin" "other:main")
        (th/git dir "fetch" "-q" "origin")
        (th/git dir "switch" "-q" "--detach" work)
        (is (= 0 (first (checked dir))))))
    (testing "REQ-MNT-039 an application arrives on la"
      (th/git dir "push" "-q" "origin" "HEAD:refs/heads/la")
      (th/git dir "fetch" "-q" "origin")
      (commit! dir "specs/c.sysreq" (sysreq two) "third")
      (let [[code text] (checked dir)]
        (is (= 1 code))
        (is (not (str/includes? text "REQ-A-1")) "removed on la already")))
    (testing "REQ-MNT-039 a clone with its last commit only reads the others first"
      (let [shallow (str (fs/path (th/temp-dir) "clone"))]
        (th/git dir "push" "-q" "origin" "HEAD:refs/heads/work")
        (th/git dir
                "clone"
                "-q"
                "--depth"
                "1"
                "--branch"
                "work"
                (str "file://" (th/remote-of dir))
                shallow)
        (let [[code text] (checked shallow)]
          (is (= 1 code))
          (is (str/includes? text "specs/c.sysreq - REQ-A-2")))))
    (testing "REQ-MNT-039 pushed straight to the branch, the work is what the push brought"
      (let [before (first (th/git dir "rev-parse" "origin/la"))
            event (str (fs/path (th/temp-dir) "event.json"))
            env {"GITHUB_EVENT_NAME" "push"
                 "GITHUB_EVENT_PATH" event}
            added (fn [ref before]
                    (spit event
                          (json/generate-string {:ref ref
                                                 :before before}))
                    (let [{:keys [before now messages]} (sut/read-work dir env)]
                      (map :name (sut/findings before now messages))))]
        (th/git dir "push" "-q" "origin" "HEAD:refs/heads/la")
        (th/git dir "fetch" "-q" "origin")
        (is (= ["REQ-A-2"] (added "refs/heads/la" before)))
        (is (empty? (added "refs/heads/other" before)) "another branch is compared with la")
        (is (empty? (added "refs/heads/la" (apply str (repeat 40 "0")))) "a branch just created")))
    (testing "REQ-MNT-039 without a branch to compare with, nothing is accepted"
      (let [[code text] (checked (th/temp-dir))]
        (is (= 1 code))
        (is (str/includes? text "can't be read"))))))
