(ns auto-build.tasks.ship-test
  (:require
   [auto-build.tasks.maintenance  :as maintenance]
   [auto-build.tasks.ship         :as sut]
   [auto-build.tasks.ship-helpers :as    ship-helpers
                                  :refer [facts green pushes run-of told]]
   [auto-build.test-helpers       :as th]
   [babashka.fs                   :as fs]
   [clojure.edn                   :as edn]
   [clojure.string                :as str]
   [clojure.test                  :refer [deftest is testing]]))

(deftest branch-name-test
  (is (= "ship/ecran-d-accueil-refait" (sut/branch-name "Écran d'accueil : refait\n\nsuite"))))

(deftest message-with-authors-test
  (testing "REQ-SHP-002 the co-authors of the gathered commits are kept, once"
    (is (= "M\n\nCo-Authored-By: A <a@x>"
           (sut/message-with-authors "M"
                                     ["1\n\nCo-Authored-By: A <a@x>"
                                      "2\n\nCo-Authored-By: A <a@x>"])))
    (is (= "M" (sut/message-with-authors "M" ["1"]))))
  (testing "REQ-SHP-012 a gathered commit imposed keeps it so"
    (is (= "M\n\nImposed: yes" (sut/message-with-authors "M" ["1\n\nImposed: yes"]))))
  (testing "REQ-SHP-025 the agreements on a removal are kept, once, apart from the trailers"
    (let [line "Retrait accepté : REQ-A-1 2027-01-01 0123456789ab"
          former (str "1\n\n" line "\n\nImposed: yes")]
      (is (= (str "M\n\n" line "\n\nImposed: yes")
             (sut/message-with-authors "M" [former former])
             (sut/message-with-authors "M\n\nImposed: yes" [former])
             (str/replace (sut/message-with-authors former []) #"^1" "M"))
          "whatever the message given"))))

(deftest pins-message-test
  (testing "REQ-SHP-013 the pins moved are named, else the files copied"
    (is (= "Épinglages : auto-core bbbbbbb"
           (sut/pins-message {'com.github.hephaistox/auto-core "aaaaaaaa"
                              'com.github.hephaistox/auto-opti "cccccccc"}
                             {'com.github.hephaistox/auto-core "bbbbbbbb"
                              'com.github.hephaistox/auto-opti "cccccccc"})))
    (is (= "Fichiers partagés recopiés" (sut/pins-message {} {})))))

(deftest take-pins-test
  (let [lib 'com.github.hephaistox/auto-build
        content (fn [sha tasks]
                  (pr-str {:deps {lib {:git/sha sha}}
                           :tasks tasks}))
        ;; the main of every dependency is on `new`
        deliver (fn [bb-edn below facts & args]
                  (let [dir (th/temp-dir)
                        f (fs/path dir "bb.edn")
                        g (fs/path dir "outils" "bb.edn")]
                    (spit (str f) bb-edn)
                    (when below (fs/create-dirs (fs/parent g)) (spit (str g) below))
                    (with-redefs [maintenance/latest-sha (constantly (:latest facts))
                                  maintenance/pins-in-delivery (constantly [])]
                      (assoc (apply told
                                    sut/ship
                                    {:kind :tool}
                                    (merge ship-helpers/facts {:dir dir} facts)
                                    green
                                    "--keep"
                                    args)
                             :pinned
                             (map #(get-in (edn/read-string (slurp (str %))) [:deps lib :git/sha])
                                  (if below [f g] [f]))))))
        old "0000000000"
        new "1111111111"]
    (testing "REQ-SHP-013 the dependencies are moved, and that is committed before the tests"
      (let [{:keys [exit asked pinned]} (deliver (content old {})
                                                 (content old {})
                                                 {:latest new
                                                  :changes-after " M bb.edn"}
                                                 "--pins")]
        (is (= 0 exit))
        (is (= [new new] pinned) "in the bb.edn just below too")
        (is (= [["git" "commit" "-q" "-m" "Épinglages : auto-build 1111111"] ["bb" "bp"]]
               (filter #(or (= "bb" (first %)) (= "commit" (second %)))
                       (remove #{["bb" "deps-check"] ["git" "commit" "-q" "--amend" "--no-edit"]}
                               asked))))))
    (testing "REQ-SHP-013 a repository cloned just below keeps its pins"
      (let [dir (th/temp-dir)
            clone (fs/path dir "clone")]
        (spit (str (fs/path dir "bb.edn")) (content old {}))
        (fs/create-dirs (fs/path clone ".git"))
        (spit (str (fs/path clone "bb.edn")) (content old {}))
        (with-redefs [maintenance/latest-sha (constantly new)
                      maintenance/pins-in-delivery (constantly [])]
          (told sut/ship {:kind :tool} (assoc facts :dir dir) green "--keep" "--pins"))
        (is (= [(content new {}) (content old {})]
               (map #(slurp (str (fs/path % "bb.edn"))) [dir clone])))))
    (testing
      "REQ-SHP-013 nothing moves without the option, and nothing is committed when all is up to date"
      (is (= [old] (:pinned (deliver (content old {}) nil {:latest new}))))
      (is (not-any? #{"commit"}
                    (map second (:asked (deliver (content new {}) nil {:latest new} "--pins"))))))
    (testing "REQ-SHP-013 a version that can't be read stops the delivery"
      (let [{:keys [exit asked]} (deliver (content old {}) nil {:latest nil} "--pins")]
        (is (= 1 exit))
        (is (empty? (pushes asked)))))))

(deftest pins-only-options-test
  (testing "REQ-SHP-018 it delivers no work, and its own options are not given without it"
    (doseq [args [["--pins-only" "-m" "M"]
                  ["--pins-only" "--keep"]
                  ["--pins-only" "--pins"]
                  ["-m" "M" "--branch" "b"]
                  ["-m" "M" "--check"]
                  ["-m" "M" "--dry-run"]]]
      (let [{:keys [exit asked]} (apply told sut/ship {:kind :tool} ship-helpers/facts green args)]
        (is (= 2 exit) args)
        (is (empty? asked) args)))))

(deftest message-imposed-test
  (testing "REQ-SHP-012 it is a line of the last paragraph, where git reads it, once"
    (is (= "M\n\nImposed: yes" (sut/message-imposed "M")))
    (let [message (sut/message-imposed "M\n\nCo-Authored-By: A <a@x>")]
      (is (= "M\n\nCo-Authored-By: A <a@x>\nImposed: yes" message))
      (is (= message (sut/message-imposed message))))))

(deftest checks-state-test
  (testing "REQ-SHP-003 the last run of each check decides"
    (is (= {:failed []
            :pending ["B"]
            :missing ["C"]}
           (sut/checks-state ["A" "B" "C"]
                             [(assoc (run-of "A" "failure") :createdAt "2026-12-22T10:00:00Z")
                              (run-of "A" "success")
                              (run-of "B" nil)])))
    (is (= ["A"]
           (map :workflowName (:failed (sut/checks-state ["A"] [(run-of "A" "cancelled")]))))))
  (testing
    "REQ-SHP-003 the run of the pull request decides over the one its push started, even the later one"
    (is (= ["A"]
           (map :workflowName
                (:failed (sut/checks-state ["A"]
                                           [(assoc (run-of "A" "failure") :event "pull_request")
                                            (assoc (run-of "A" "success")
                                                   :event "push"
                                                   :createdAt "2026-12-23T10:00:05Z")])))))))

(deftest proposal-branch-test
  (testing "REQ-SHP-003 the branch proposing the work says where it goes"
    (is (= "ship/ecran" (sut/proposal-branch "ecran" "la" "Écran" false)))
    (is (= "ship/ecran" (sut/proposal-branch "ship/ecran" "la" "Écran" false)))
    (is (= "ship/a-b" (sut/proposal-branch "la" "la" "A b" false))))
  (testing "REQ-SHP-003 a branch that has a pull request already keeps its name"
    (is (= "ecran" (sut/proposal-branch "ecran" "la" "Écran" true)))))

(deftest drop-stale-proposals-test
  (let [dropped (fn [more]
                  (let [{:keys [exit asked]}
                        (told sut/ship {:kind :tool} (merge facts more) green "-m" "M")]
                    (is (= 0 exit))
                    (filter #(str/starts-with? % ":refs/heads/ship/") (pushes asked))))]
    (testing "REQ-SHP-026 a branch is deleted when its work was delivered now, or before"
      (is (= [":refs/heads/ship/now" ":refs/heads/ship/before"]
             (dropped {:proposals (array-map "ship/now" "aaaaaaa1"
                                             "ship/before" "ccccccc1"
                                             "ship/theirs" "ddddddd1")
                       :not-ancestors #{["aaaaaaa1" "origin/main"] ["ddddddd1" "origin/main"]}}))))
    (testing "REQ-SHP-026 one that moved meanwhile is kept, the delivery being done"
      (is (= [":refs/heads/ship/before"]
             (dropped {:proposals {"ship/before" "ccccccc1"}
                       :refused #{":refs/heads/ship/before"}}))))))

(deftest quota-test
  (let [headers (fn [left reset]
                  (str "HTTP/2.0 403 Forbidden\r\nX-Ratelimit-Remaining: "
                       left
                       "\r\nX-Ratelimit-Reset: "
                       reset
                       "\r\n\r\n{}"))
        refused {:ok? false
                 :out ""
                 :err "HTTP 403: API rate limit exceeded for user ID 1"}
        done {:ok? true
              :out "[]"
              :err ""}
        ;; `gh` answering `answers` one after the other, the last one from then on, its quota back in 100 s
        ask (fn [answers]
              (let [left (atom answers)
                    waits (atom [])
                    calls (atom 0)
                    reset (+ 100 (quot (System/currentTimeMillis) 1000))]
                (with-redefs [sut/wait-s! #(swap! waits conj %)
                              sut/sh (fn [_ _ & args]
                                       (if (= ["api" "-i"] (take 2 args))
                                         {:ok? false
                                          :out (headers (if (= "user" (last args)) 0 12) reset)
                                          :err ""}
                                         (let [[a & more] @left]
                                           (swap! calls inc)
                                           (when more (reset! left more))
                                           a)))]
                  (let [answer (atom nil)
                        text (with-out-str (reset! answer (sut/gh "." "run" "list")))]
                    {:answer @answer
                     :text text
                     :waits @waits
                     :calls @calls}))))]
    (testing "REQ-SHP-022 the time is read in a true answer, when nothing is left"
      (is (= 1798530379 (sut/quota-reset (headers 0 1798530379))))
      (is (nil? (sut/quota-reset (headers 12 1798530379))))
      (is (nil? (sut/quota-reset ""))))
    (testing "REQ-SHP-022 the delivery waits for the quota, tells it, then goes on"
      (let [{:keys [answer text waits calls]} (ask [refused done])]
        (is (= done answer))
        (is (= 2 calls))
        (is (= 1 (count waits)))
        (is (<= 100 (first waits) 106))
        (is (str/includes? text "waiting until"))))
    (testing "REQ-SHP-022 it does not wait for ever, nor for another refusal"
      (let [{:keys [answer waits]} (ask [refused])]
        (is (= refused answer))
        (is (= 3 (count waits))))
      (let [other {:ok? false
                   :out ""
                   :err "HTTP 404"}]
        (is (= [other []] ((juxt :answer :waits) (ask [other]))))))))

(deftest ship-test
  (let [la (fn [facts & args] (apply told sut/ship {:kind :tool} facts green args))
        proposal "aaaaaaa1:refs/heads/ship/m"
        to-main "aaaaaaa1:refs/heads/main"
        reruns (fn [asked] (filter #(= ["gh" "run" "rerun"] (take 3 %)) asked))
        ;; the `readings` GitHub gives of the runs one after the other, the last one from then on
        la-reading (fn la-reading
                     ([readings] (la-reading :tool readings))
                     ([kind readings]
                      (let [left (atom readings)]
                        (with-redefs [sut/runs-of (fn [& _]
                                                    (let [[runs & more] @left]
                                                      (when more (reset! left more))
                                                      runs))]
                          (told sut/ship {:kind kind} facts [] "-m" "M")))))]
    (testing "REQ-SHP-003 the commit is validated on its branch, then on main, its branch deleted"
      (let [{:keys [exit asked]} (la facts "-m" "M")]
        (is (= 0 exit))
        (is (= [proposal to-main "ship/m"] (pushes asked)))))
    (testing
      "REQ-SHP-002 with --keep, the commits stay as they are ; REQ-SHP-007 a library stops there, a release candidate"
      (let [{:keys [exit asked]} (told sut/ship
                                       {:kind :library}
                                       (assoc facts :commits ["aaaaaaa1" "a0"])
                                       green
                                       "--keep")]
        (is (= 0 exit))
        (is (not-any? #{"reset" "commit" "gh" "tag"} (mapcat #(take 2 %) asked)))))
    (testing "REQ-SHP-012 a commit is imposed by a line of its message, with --keep too"
      (doseq [args [["-m" "M"] ["--keep"]]]
        (let [{:keys [exit asked]} (apply la facts "--impose" args)]
          (is (= 0 exit))
          (is (some #{["git" "commit" "-q" "--amend" "-m" "M\n\nImposed: yes"]} asked)))))
    (testing "REQ-SHP-012 nothing is delivered without a commit to impose"
      (let [{:keys [exit asked printed]}
            (la (assoc-in facts [:refs "origin/main"] "aaaaaaa1") "-m" "M" "--impose")]
        (is (= 1 exit))
        (is (empty? (pushes asked)))
        (is (th/printed? printed :errorln "No commit to impose"))))
    (testing "REQ-SHP-001 REQ-SHP-004 nothing is pushed, the tests not even run when it is useless"
      (doseq [[why facts told-text tested?]
              [["the fast tests fail" {:bp? false} "`bb bp` fails" true]
               ["changes not committed" {:changes " M README.md"} "not committed" false]
               ["not on a branch" {:current ""} "Not on a branch" false]
               ["REQ-MNT-039 specs not agreed" {:agreed? false} "Its specs are not agreed" false]
               ["the work is behind" {:commits []} "behind origin/main" false]]]
        (let [{:keys [exit asked printed]} (la (merge ship-helpers/facts facts) "-m" "M")]
          (is (= 1 exit) why)
          (is (empty? (pushes asked)) why)
          (is (th/printed? printed :errorln told-text) why)
          (is (= tested? (boolean (some #{["bb" "bp"]} asked))) why))))
    (testing "REQ-SHP-009 a secret stops the delivery before any push, and is not printed"
      (let [token (str "ghp_" (str/join (repeat 36 "a")))
            diff
            (str "diff --git a/conf.edn b/conf.edn\n--- /dev/null\n+++ b/conf.edn\n@@ -0,0 +1 @@\n+"
                 token)]
        (doseq [kind [:library :tool :site :application]]
          (let [{:keys [exit asked printed]}
                (told sut/ship {:kind kind} (assoc facts :diff diff) green "-m" "M")]
            (is (= 1 exit) kind)
            (is (empty? (pushes asked)) kind)
            (is (th/printed? printed :errorln "GitHub token in conf.edn") kind)
            (is (not (str/includes? (pr-str @printed) token)) kind)))))
    (testing
      "REQ-SHP-003 a check failing on GitHub, main does not move, the branch stays to be repaired"
      (let [{:keys [exit asked printed]} (la-reading [[] [(run-of sut/validation "failure")]])]
        (is (= 1 exit))
        (is (= [proposal] (pushes asked)))
        (is (empty? (reruns asked)))
        (is (th/printed? printed :errorln "GitHub refuses"))))
    (testing
      "REQ-SHP-003 a check that failed before the command is run again, its former result left aside"
      (let [attempt (fn [n conclusion] [(assoc (run-of sut/validation conclusion)
                                               :databaseId 7
                                               :attempt n)])
            before (attempt 1 "failure")]
        (doseq [kind [:tool :application]
                [conclusion moved?] {"success" true
                                     "failure" false}]
          (let [{:keys [exit asked printed]}
                ;; GitHub tells the former result once more after the new run is asked
                (la-reading kind [before before (attempt 2 nil) (attempt 2 conclusion)])]
            (is (= (if moved? 0 1) exit) [kind conclusion])
            (is (= [["gh" "run" "rerun" "7" "--failed"]] (reruns asked)) [kind conclusion])
            (is (= (if moved? 3 1) (count (pushes asked))) [kind conclusion])
            (is (th/printed? printed :normalln "Failed before this command") [kind conclusion])
            (is (= (not moved?) (boolean (th/printed? printed :errorln "GitHub refuses")))
                [kind conclusion])))))
    (testing "REQ-SHP-001 the work is rebased, before it is gathered, when main moved"
      (let [behind {:not-ancestors #{["origin/main" "HEAD"]}}
            {:keys [asked]} (la (merge facts behind) "-m" "M")]
        (is (= ["rebase" "reset"] (keep (comp #{"rebase" "reset"} second) asked)))))
    (testing "REQ-SHP-010 a push refused while main did not move ends at once, with the answer"
      (let [{:keys [exit asked printed]} (la (assoc facts :refused #{to-main}) "-m" "M")]
        (is (= 1 exit))
        (is (= [proposal to-main] (pushes asked)))
        (is (th/printed? printed :errorln "not allowed here"))))
    (testing "REQ-SHP-004 the gaps with the socle are told"
      (let [gap {:ok? true
                 :out "Gap: REQ-A-1\nfine"
                 :err ""}
            {:keys [printed]} (la (assoc facts :deps-check gap) "-m" "M")]
        (is (th/printed? printed :normalln "Gap: REQ-A-1"))
        (is (not (th/printed? printed :normalln "fine")))))
    (testing "REQ-SHP-006 an application is proposed by a pull request, to la, never to main"
      (let [{:keys [exit asked]} (told sut/ship {:kind :application} facts green "-m" "M")]
        (is (= 0 exit))
        (is (some #(= ["gh" "pr" "create" "--head" "ship/main" "--base" "la"] (take 7 %)) asked))
        (is (= ["aaaaaaa1:refs/heads/ship/main" "aaaaaaa1:refs/heads/la" "ship/main"]
               (pushes asked)))))
    (testing "REQ-SHP-011 a site goes on la as an application, then is started on the computer"
      (let [dir (th/temp-dir)
            _ (spit (str (fs/path dir "bb.edn")) "{:tasks {local nil}}")
            {:keys [exit asked]} (told sut/ship
                                       {:kind :site}
                                       (-> facts
                                           (assoc :dir dir)
                                           (assoc-in [:refs "origin/la"] "ccccccc1"))
                                       green
                                       "-m"
                                       "M")]
        (is (= 0 exit))
        (is (= ["aaaaaaa1:refs/heads/ship/main" "aaaaaaa1:refs/heads/la" "ship/main"]
               (pushes asked)))
        (is (= ["bb" "local"] (last asked)))))
    (testing "REQ-SHP-003 a dependency not on its main yet, main does not move, the branch stays"
      (let [{:keys [exit asked printed]}
            (with-redefs [maintenance/pins-in-delivery (constantly ['o/lib])] (la facts "-m" "M"))]
        (is (= 1 exit))
        (is (= [proposal] (pushes asked)))
        (is (th/printed? printed :errorln "not on their main yet: o/lib"))))
    (testing
      "REQ-SHP-017 delivered with a dependency pushed only, it is pushed at once, told, and moves once that one has"
      (let [file (str (fs/path (th/temp-dir) "pushed"))
            lib 'com.github.hephaistox/auto-core
            sha (apply str (repeat 40 "a"))
            given (atom nil)
            waiting (atom [[lib] [lib] []])
            {:keys [exit asked printed]}
            (with-redefs [maintenance/hephaistox-pins (constantly [])
                          maintenance/pins-off-main (constantly [])
                          maintenance/update-pins (fn [_ _ & [pushed]] (reset! given pushed) nil)
                          maintenance/pins-in-delivery (fn [& _]
                                                         (is (= "aaaaaaa1" (slurp file))
                                                             "told before anything is waited for")
                                                         (let [[now & more] @waiting]
                                                           (when more (reset! waiting more))
                                                           now))]
              (la facts "--keep" "--pins" "--pin" (str lib "=" sha) "--pushed" file))]
        (is (= 0 exit))
        (is (= {lib sha} @given))
        (is (= [[]] @waiting))
        (is (= [proposal to-main] (take 2 (pushes asked))))
        (is (th/printed? printed :normalln "Waiting for its dependencies"))))
    (testing "REQ-SHP-017 a dependency made again meanwhile, main does not move"
      (let [{:keys [exit asked printed]}
            (with-redefs [maintenance/hephaistox-pins (constantly [])
                          maintenance/update-pins (constantly nil)
                          maintenance/pins-in-delivery (constantly [])
                          maintenance/pins-off-main (constantly ['o/lib])]
              (la facts "--keep" "--pins" "--pin" (str "o/lib=" (apply str (repeat 40 "a")))))]
        (is (= 1 exit))
        (is (= [proposal] (pushes asked)))
        (is (th/printed? printed :errorln "made again on a main that moved"))))
    (testing "REQ-SHP-017 a commit is given whole, and with --pins"
      (is (= 2 (:exit (la facts "--keep" "--pins" "--pin" "a/b=abc"))))
      (is (= 2 (:exit (la facts "--keep" "--pin" (str "a/b=" (apply str (repeat 40 "a"))))))))
    (testing "REQ-SHP-003 the remote branch of the work is deleted, unless it holds other commits"
      (doseq [[remote deleted?] {"aaaaaaa1" true
                                 "ccccccc1" false}]
        (let [{:keys [exit asked]} (la (-> facts
                                           (assoc :current "ecran")
                                           (assoc-in [:refs "origin/ecran"] remote))
                                       "-m"
                                       "M")]
          (is (= 0 exit))
          (is (= deleted? (boolean (some #{"ecran"} (pushes asked)))) remote)))))
  (testing "A wrong use ends with 2"
    (doseq [[kind args] {:tool ["1.2.3" "-m" "M"]
                         :library []
                         :site ["--unknown"]}]
      (is (= 2 (:exit (apply told sut/ship {:kind kind} facts [] args)))))))
