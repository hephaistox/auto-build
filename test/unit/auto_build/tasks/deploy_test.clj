(ns auto-build.tasks.deploy-test
  (:require
   [auto-build.os.cmd       :as build-cmd]
   [auto-build.tasks.deploy :as sut]
   [auto-build.test-helpers :as th]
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

(deftest gh-run-list-cmd-test
  (testing
    "REQ-PUB-002 the validation looked at is the one of the commit to tag, whatever the branch it ran on"
    (is (=
         ["gh" "run" "list" "--commit" "abc123" "--workflow" "commit_validation.yml" "--limit" "1"]
         (sut/gh-run-list-cmd "abc123")))))

(defn- told-deploy
  "Publishes `v1`, git and GitHub answering `answers`, by the word telling the commands apart. Returns
  `[status printed asked]`."
  [answers]
  (let [printed (atom [])
        asked (atom [])
        answers (merge {"status" []
                        "fetch" []
                        "merge-base" []
                        "run" ["completed\tsuccess\tmsg\tCommit validation\tmain\tpush\t42"]
                        "tag" []
                        "push" []}
                       answers)]
    (with-redefs [sut/tag "v1"
                  sut/message "l'aide \"v1\""
                  sut/head-commit (constantly "abc")]
      [(:status (th/with-told (fn [[_ cmd :as all] _] (swap! asked conj all) (answers cmd))
                              #(#'sut/deploy* (th/recording-printers printed) "main" ".")))
       printed
       @asked])))

(deftest deploy-test
  (testing "REQ-PUB-001 Without tag or message, both are asked, and the task ends with 2"
    (th/with-no-cli-args
     [sut/cli-opts]
     (let [printed (atom [])]
       (is (= 2 (sut/deploy (th/recording-printers printed) "." "main" {:name "deploy"})))
       (is (th/printed? printed :errorln "Tag is mandatory"))
       (is (th/printed? printed :errorln "Message is mandatory")))))
  (testing
    "REQ-PUB-006 REQ-PUB-009 once all checks pass, an annotated tag is put, then pushed, and nothing else"
    (let [[status _ asked] (told-deploy {})]
      (is (= :success status))
      (is (= [["git" "merge-base" "--is-ancestor" "HEAD" "origin/main"]
              (sut/gh-run-list-cmd "abc")
              ["git" "tag" "-a" "v1" "-m" (build-cmd/quote-arg "l'aide \"v1\"")]
              ["git" "push" "origin" "refs/tags/v1"]]
             (drop 2 asked)))))
  (testing "REQ-PUB-002 a commit that a check refuses gets no tag"
    (doseq [[answers told-text]
            [[{"status" [" M README.md"]} "Status should be clean"]
             [{"fetch" :fail} "can't be read"]
             [{"merge-base" :fail} "is not on the remote branch `main`"]
             [{"run" []} "is not validated on github runners"]
             [{"run" ["in_progress\t\tmsg"]} "is not validated on github runners"]
             [{"run" ["completed\tfailure\tmsg"]} "is not validated on github runners"]]]
      (let [[status printed asked] (told-deploy answers)]
        (is (not= :success status) answers)
        (is (th/printed? printed :errorln told-text) answers)
        (is (not-any? #{"tag" "push"} (map second asked)) answers))))
  (testing "REQ-PUB-008 an existing tag fails the publication, nothing being pushed"
    (let [[status printed asked] (told-deploy {"tag" :fail})]
      (is (not= :success status))
      (is (th/printed? printed :errorln "Version `v1` exists already"))
      (is (not-any? #{"push"} (map second asked)))))
  (testing "REQ-PUB-008 a tag that the remote refuses is not forced"
    (let [[status _ asked] (told-deploy {"push" :fail})]
      (is (not= :success status))
      (is (= ["git" "push" "origin" "refs/tags/v1"] (last asked))))))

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
        refusals (fn [facts & states]
                   (sut/version-refusals "abc"
                                         true
                                         (merge {:repo-findings (constantly [])
                                                 :consumer-states (constantly states)}
                                                facts)))]
    (testing "REQ-PUB-010 a version is published by the chain only, nothing being read elsewhere"
      (let [not-called #(throw (ex-info "Not to be read" {}))]
        (is (= ["a version is published by the chain only: run the Release workflow"]
               (sut/version-refusals "abc"
                                     false
                                     {:repo-findings not-called
                                      :consumer-states not-called})))))
    (testing "REQ-PUB-011 a version is refused while something blocks it in the repository"
      (is (= ["blocked in the repository, open issue: #3 Bug"]
             (refusals {:repo-findings (constantly [["open issue" "#3 Bug"]])} ok))))
    (testing "REQ-PUB-013 a version is refused while a consumer is badly declared"
      (is (= ["consumers, o/b pins it without being declared"]
             (refusals {:declaration (constantly ["o/b pins it without being declared"])} ok))))
    (testing
      "REQ-PUB-012 a version once every internal consumer pins its commit on its validated main"
      (is (empty? (refusals {} ok)))
      (is (empty? (refusals {})) "a library that nobody uses yet")
      (is (= ["o/b does not pin it on its main" "o/c has not validated its main"]
             (refusals {}
                       ok
                       {:repo "o/b"
                        :pins #{"old"}
                        :validation :success}
                       {:repo "o/c"
                        :pins #{"abc"}
                        :validation :run-failed}))))))
