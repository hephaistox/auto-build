(ns auto-build.tasks.ship-version-test
  (:require
   [auto-build.tasks.deploy       :as build-deploy]
   [auto-build.tasks.ship         :as sut]
   [auto-build.tasks.ship-helpers :refer [facts green pushes run-of told]]
   [auto-build.test-helpers       :as th]
   [babashka.fs                   :as fs]
   [clojure.test                  :refer [deftest is testing]]))

(deftest usage-test
  (let [exit (fn [task kind & args]
               (binding [*command-line-args* args]
                 (task (th/recording-printers (atom [])) "." {:kind kind})))]
    (testing "REQ-SHP-005 a library and a tool are promoted with a version, 1.2.3"
      (doseq [kind [:library :tool]
              args [[] ["1.2"] ["1.2.3-rc.1"] ["1.2.3" "1.2.4"]]]
        (is (= 2 (apply exit sut/promote kind args)) [kind args])))
    (testing "REQ-SHP-005 an application and a site have no version"
      (doseq [kind [:application :site]] (is (= 2 (exit sut/promote kind "1.2.3")) kind)))
    (testing "REQ-SHP-007 the delivery takes no version: it ends with a release candidate"
      (is (= 2 (exit sut/ship :library "1.2.3" "-m" "M"))))))

(deftest local-task-test
  (testing "REQ-SHP-011 the task starting a site is `local`, or `try` where it is not renamed yet"
    (let [dir (th/temp-dir)]
      (doseq [task ["local" "try"]]
        (spit (str (fs/path dir "bb.edn")) (str "{:tasks {" task " (shell \"true\")}}"))
        (is (= task (#'sut/local-task dir)))))))

(def tried
  "What git says of a commit already on main."
  (assoc-in facts [:refs "origin/main"] "aaaaaaa1"))

(deftest promote-tool-test
  (let [promote (partial told sut/promote {:kind :tool})
        tag? (fn [asked] (some #(= ["git" "tag" "-a"] (take 3 %)) asked))]
    (testing "REQ-SHP-005 a tool gets its tag, nothing else being started"
      (let [{:keys [exit asked]} (promote tried green "1.0.0")]
        (is (= 0 exit))
        (is (tag? asked))
        (is (= ["refs/tags/1.0.0"] (pushes asked)))
        (is (not-any? #(= "gh" (first %)) asked))))
    (testing "REQ-SHP-005 a tag that GitHub refuses does not stay on the computer"
      (let [{:keys [exit asked]}
            (promote (assoc tried :refused #{"refs/tags/1.0.0"}) green "1.0.0")]
        (is (= 1 exit))
        (is (= ["git" "tag" "-d" "1.0.0"] (last asked)))))
    (testing
      "REQ-SHP-005 a commit not validated or not on main, or a number already taken, gets no tag"
      (doseq [[facts runs told-text]
              [[tried [] "is not validated"]
               [tried [(run-of sut/validation "failure")] "is not validated"]
               [tried [(run-of sut/validation nil)] "is not validated"]
               [(assoc tried :tags ["1.0.0"]) green "exists already"]
               [(assoc facts :not-ancestors #{["aaaaaaa1" "origin/main"]}) green "is not on main"]]]
        (let [{:keys [exit asked printed]} (promote facts runs "1.0.0")]
          (is (= 1 exit) told-text)
          (is (th/printed? printed :errorln told-text))
          (is (not (tag? asked)) told-text)
          (is (empty? (pushes asked)) told-text))))))

(deftest promote-library-test
  (let [promote (fn [progress]
                  (let [dispatched (atom [])]
                    (with-redefs [build-deploy/read-trial-progress
                                  (fn [_ asked] (is (= "aaaaaaa1" asked)) progress)
                                  sut/dispatch! (fn [_ _ & args]
                                                  (swap! dispatched conj (vec args)))]
                      (assoc (told sut/promote {:kind :library} tried green "1.0.0" "-m" "M")
                             :dispatched
                             @dispatched))))]
    (testing
      "REQ-SHP-007 refused while a consumer has not tried the commit, or not in production, each named"
      (doseq [[progress told-text] [[{:untried ["o/app does not pin it on its la"]
                                      :to-promote []}
                                     "o/app does not pin it on its la"]
                                    [{:untried []
                                      :to-promote ["o/app"]}
                                     "not in production yet: o/app"]]]
        (let [{:keys [exit printed dispatched]} (promote progress)]
          (is (= 1 exit))
          (is (empty? dispatched))
          (is (th/printed? printed :errorln told-text)))))
    (testing "REQ-SHP-005 then the workflow « Release » publishes the very commit"
      (let [{:keys [exit dispatched asked]} (promote {:untried []
                                                      :to-promote []})]
        (is (= 0 exit))
        (is (= [["release.yml"
                 "main"
                 {:tag "1.0.0"
                  :message "M"
                  :commit "aaaaaaa1"}]]
               dispatched))
        (is (empty? (pushes asked)) "the chain tags it, not the computer")))))

(deftest promote-site-test
  (let [promote #(told sut/promote
                       {:kind :site
                        :deploy "Deploy"}
                       %
                       (conj green (run-of "Deploy" "success")))]
    (testing "REQ-SHP-011 a commit never validated is not put online"
      (let [{:keys [exit asked printed]} (promote facts)]
        (is (= 1 exit))
        (is (th/printed? printed :errorln "not validated"))
        (is (empty? (pushes asked)))))
    (testing "REQ-SHP-011 main moved since the trial: the site is to be tried again"
      (let [{:keys [exit asked printed]}
            (promote
             (assoc facts :proposed ["ship/concert"] :not-ancestors #{["origin/main" "aaaaaaa1"]}))]
        (is (= 1 exit))
        (is (th/printed? printed :errorln "bb la"))
        (is (empty? (pushes asked)))))))

(deftest promote-again-test
  (testing "REQ-SHP-008 a commit on main whose deployment failed is deployed again, and followed"
    (doseq [kind [:site :application]
            [conclusion reruns] {"failure" [["gh" "run" "rerun" "7"]]
                                 "success" []}]
      (let [deployments (atom conclusion)
            {:keys [exit asked]}
            (with-redefs [sut/runs-of (fn [& _]
                                        (let [run
                                              (assoc (run-of "Deploy" @deployments) :databaseId 7)]
                                          ;; the one run again succeeds
                                          (reset! deployments "success")
                                          [run]))]
              (told sut/promote
                    {:kind kind
                     :deploy "Deploy"}
                    (assoc-in tried [:refs "origin/la"] "aaaaaaa1")
                    []))]
        (is (= 0 exit) [kind conclusion])
        (is (= reruns (filter #(= ["gh" "run" "rerun"] (take 3 %)) asked)) [kind conclusion])
        (is (empty? (pushes asked)) [kind conclusion])))))
