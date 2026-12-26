(ns ^:long auto-build.tasks.deploy-git-test
  "The publication of a version on a real git, `deploy-test` having what it decides."
  (:require
   [auto-build.tasks.deploy :as sut]
   [auto-build.test-helpers :as th]
   [clojure.test            :refer [deftest is testing]]))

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

(deftest deploy-git-test
  (th/with-no-cli-args
   [sut/cli-opts]
   (testing "REQ-PUB-002 A commit of main is published though main went further, from any branch"
     (let [dir (th/git-repo true)
           tried (sut/head-commit dir)]
       (th/git dir "commit" "-q" "--allow-empty" "-m" "next")
       (th/git dir "push" "-q")
       (th/git dir "checkout" "-q" "--detach" tried)
       (is (= :success (:status (first (deploy* dir validated)))))
       (is (= [tried] (th/git (th/remote-of dir) "rev-parse" "v1^{commit}")))))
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
