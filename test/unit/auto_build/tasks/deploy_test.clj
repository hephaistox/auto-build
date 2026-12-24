(ns auto-build.tasks.deploy-test
  (:require
   [auto-build.tasks.deploy :as sut]
   [auto-build.test-helpers :as th]
   [babashka.fs             :as fs]
   [clojure.test            :refer [deftest is testing]]))

(deftest last-run-status-test
  (testing "The last run of the branch decides"
    (is (= {:run-id "123"
            :status :success}
           (sut/last-run-status
            "completed\tsuccess\tmsg\tCommit validation\tmain\tpush\t123\t1m\t2h")))
    (is (= :run-failed
           (:status (sut/last-run-status
                     "completed\tfailure\tmsg\tCommit validation\tmain\tpush\t123\t1m\t2h"))))
    (is (= :run-failed
           (:status (sut/last-run-status
                     "completed\tcancelled\tmsg\tCommit validation\tmain\tpush\t123\t1m\t2h"))))
    (is (= :wip
           (:status (sut/last-run-status
                     "in_progress\t\tmsg\tCommit validation\tmain\tpush\t123\t1m\t2h")))))
  (testing "No run on the branch"
    (is (= {:status :no-run} (sut/last-run-status nil)))
    (is (= {:status :no-run} (sut/last-run-status "")))))

(def validated
  "A `gh run list` line of a successful run."
  ["printf" "'completed\\tsuccess\\tmsg\\tCommit validation\\tmain\\tpush\\t42\\n'"])

(defn- deploy*
  "Runs the version publication in `dir` with the `tag` and its `message`, the last run of the
  validation workflow being printed by `gh-cmd`. Returns `[res printed]`."
  ([dir gh-cmd] (deploy* dir gh-cmd "v1"))
  ([dir gh-cmd tag]
   (let [printed (atom [])]
     (with-redefs [sut/tag tag
                   sut/message "l'aide \"v1\""
                   sut/gh-run-list-cmd (constantly gh-cmd)]
       [(#'sut/deploy* (th/recording-printers printed) "main" dir) printed]))))

(defn- tags [dir] (th/git dir "tag" "-l"))

(defn- remote-tags [dir] (th/git dir "ls-remote" "--tags" "origin"))

(deftest gh-run-list-cmd-test
  (testing
    "REQ-PUB-002 the validation looked at is the one of the commit to tag, whatever the branch it ran on"
    (is (=
         ["gh" "run" "list" "--commit" "abc123" "--workflow" "commit_validation.yml" "--limit" "1"]
         (sut/gh-run-list-cmd "abc123")))
    (let [dir (th/git-repo true)]
      (is (= (th/git dir "rev-parse" "HEAD") [(sut/head-commit dir)])))))

(deftest deploy-test
  (th/with-no-cli-args
   [sut/cli-opts]
   (testing
     "REQ-PUB-001 Without tag or message, both are asked, the usage printed, and the task ends with 2"
     (let [printed (atom [])]
       (is
        (= 2
           (sut/deploy (th/recording-printers printed) (th/git-repo true) "main" {:name "deploy"})))
       (is (th/printed? printed :errorln "Tag is mandatory"))
       (is (th/printed? printed :errorln "Message is mandatory"))))
   (testing
     "REQ-PUB-002 Out of the target branch, the expected and found branches are printed, nothing published"
     (let [dir (th/git-repo true)]
       (th/git dir "switch" "-q" "-c" "other")
       (let [[res printed] (deploy* dir validated)]
         (is (not= :success (:status res)))
         (is (th/printed? printed :normalln "Expect branch `main` found `other`"))
         (is (empty? (tags dir))))))
   (testing "REQ-PUB-002 A repo with uncommitted changes is not published"
     (let [dir (th/git-repo true)]
       (spit (str (fs/path dir "README.md")) "changed")
       (is (not= :success (:status (first (deploy* dir validated)))))
       (is (empty? (tags dir)))))
   (testing "REQ-PUB-002 A branch not up to date with its remote is not published"
     (let [dir (th/git-repo true)]
       (th/git dir "commit" "-q" "--allow-empty" "-m" "not pushed")
       (is (not= :success (:status (first (deploy* dir validated)))))
       (is (empty? (tags dir)))))
   (testing
     "REQ-PUB-002 A commit whose last validation run is missing, not finished or failed is not published"
     (doseq [gh-cmd [["true"]
                     ["printf" "'in_progress\\t\\tmsg\\n'"]
                     ["printf" "'completed\\tfailure\\tmsg\\n'"]]]
       (let [dir (th/git-repo true)
             [res printed] (deploy* dir gh-cmd)]
         (is (not= :success (:status res)) gh-cmd)
         (is (th/printed? printed :errorln "is not validated on github runners"))
         (is (empty? (tags dir))))))
   (let [dir (th/git-repo true)
         [res _] (deploy* dir validated)]
     (testing
       "REQ-PUB-006 Once all checks pass, an annotated tag is created with the given name and message"
       (is (= :success (:status res)))
       (is (= ["v1"] (tags dir)))
       (is (= ["tag"] (th/git dir "cat-file" "-t" "v1")))
       (is (= ["l'aide \"v1\""] (th/git dir "tag" "-l" "--format=%(contents:subject)" "v1"))))
     (testing "REQ-PUB-009 The tag is pushed to origin"
       (is (= 1 (count (filter #(re-find #"refs/tags/v1$" %) (remote-tags dir))))))
     (testing "REQ-PUB-008 An existing tag fails the publication: a published version never changes"
       (let [[res printed] (deploy* dir validated)]
         (is (not= :success (:status res)))
         (is (th/printed? printed :errorln "Version `v1` exists already"))))
     (testing "REQ-PUB-008 A tag existing only on the remote is not replaced"
       (let [head (first (th/git dir "rev-parse" "v1^{commit}"))]
         (th/git dir "tag" "-d" "v1")
         (th/git dir "commit" "-q" "--allow-empty" "-m" "next")
         (th/git dir "push" "-q")
         (is (not= :success (:status (first (deploy* dir validated)))))
         (is (some #(re-find (re-pattern (str "^" head ".*refs/tags/v1\\^\\{\\}$")) %)
                   (th/git dir "ls-remote" "--tags" "origin"))
             "The remote tag still points to the published commit"))))))

(deftest trial-progress-test
  (let [state (fn [branch pin]
                {:repo "o/x"
                 :branch branch
                 :pins #{pin}
                 :validation :success})
        progress (fn [proof trial]
                   (sut/trial-progress [{:proof proof
                                         :trial trial}]
                                       "abc"))]
    (testing "REQ-PUB-012 an application having it on la only is still to put in production"
      (is (= {:untried []
              :to-promote ["o/x"]}
             (progress (state "main" "old") (state "la" "abc"))))
      (is (= ["o/x does not pin it on its main"]
             (sut/consumer-refusals [(state "main" "old")] "abc"))))
    (testing "REQ-SHP-007 a consumer that did not try it is named with the branch it tries it on"
      (is (= {:untried ["o/x does not pin it on its la"]
              :to-promote []}
             (progress (state "main" "old") (state "la" "old")))))
    (testing "REQ-PUB-012 main proves it, even when la went further"
      (is (= {:untried []
              :to-promote []}
             (progress (state "main" "abc") (state "la" "newer")))))))

(deftest declaration-gaps-test
  (let [branches {"o/lib" "main"
                  "o/app" "la"
                  "o/private" "main"}
        gaps (fn [consumers not-awaited & using]
               (sut/declaration-gaps {:consumers consumers
                                      :not-awaited not-awaited}
                                     branches
                                     using))]
    (testing
      "REQ-PUB-013 every repository pinning the library is declared, an application as a library"
      (is (empty? (gaps ["o/lib" "o/app"] {"o/private" "private"} "o/lib" "o/app" "o/private"))))
    (testing "REQ-PUB-013 each wrong declaration is told"
      (is (= ["o/private pins it without being declared"] (gaps ["o/lib"] {} "o/lib" "o/private")))
      (is (= ["o/app@la is waited for on its main: declare o/app"] (gaps ["o/app@la"] {} "o/app")))
      (is (= ["o/lib is not waited for, without a reason"] (gaps [] {"o/lib" " "})))
      (is (= ["o/lib is declared twice"] (gaps ["o/lib"] {"o/lib" "why"})))
      (is (= ["o/gone can't be read: a final version would wait for it forever"]
             (gaps ["o/gone"] {})))
      (is (re-find #"is not written" (first (gaps ["lib"] {})))))
    (testing "REQ-PUB-013 a consumer not waited for may be out of reach"
      (is (empty? (gaps [] {"o/hidden" "private"}))))))

(deftest version-refusals-test
  (let [ok {:repo "o/a"
            :pins #{"abc"}
            :validation :success}
        not-called #(throw (ex-info "Not to be read" {}))
        candidate (fn [ci? & found]
                    (sut/version-refusals "1.0.0-rc.1"
                                          "abc"
                                          []
                                          ci?
                                          {:repo-findings (constantly found)
                                           :consumer-states not-called}))
        final (fn [tags & states]
                (sut/version-refusals "1.0.0"
                                      "abc" tags
                                      true {:repo-findings not-called
                                            :consumer-states (constantly states)}))]
    (testing "REQ-PUB-013 a final version is refused while a consumer is badly declared"
      (is (= ["consumers, o/b pins it without being declared"]
             (sut/version-refusals "1.0.0"
                                   "abc" ["1.0.0-rc.1"]
                                   true {:consumer-states (constantly [ok])
                                         :declaration (constantly
                                                       ["o/b pins it without being declared"])}))))
    (testing "REQ-PUB-010 a version is published by the chain only"
      (is (= ["a version is published by the chain only: run the Release workflow"]
             (candidate false))))
    (testing
      "REQ-PUB-011 a candidate once nothing blocks it in the repository, without waiting for the consumers"
      (is (empty? (candidate true)))
      (is (= ["blocked in the repository, open issue: #3 Bug"]
             (candidate true ["open issue" "#3 Bug"]))))
    (testing "REQ-PUB-012 a final version only on the commit of one of its candidates"
      (is (empty? (final ["1.0.0-rc.2"] ok)))
      (is (re-find #"publish a candidate first" (first (final ["0.9.0-rc.1"] ok)))))
    (testing
      "REQ-PUB-012 a final version once every internal consumer pins its commit on its validated branch"
      (is (= ["o/b does not pin it on its main" "o/c has not validated its main"]
             (final ["1.0.0-rc.1"]
                    ok
                    {:repo "o/b"
                     :pins #{"old"}
                     :validation :success}
                    {:repo "o/c"
                     :pins #{"abc"}
                     :validation :run-failed}))))))
