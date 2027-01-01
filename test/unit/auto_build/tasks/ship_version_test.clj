(ns auto-build.tasks.ship-version-test
  (:require
   [auto-build.tasks.deploy       :as build-deploy]
   [auto-build.tasks.repo-state   :as repo-state]
   [auto-build.tasks.ship         :as sut]
   [auto-build.tasks.ship-helpers :refer [facts green pushes run-of told]]
   [auto-build.test-helpers       :as th]
   [babashka.fs                   :as fs]
   [clojure.string                :as str]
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
      (is (= 2 (exit sut/ship :library "1.2.3" "-m" "M"))))
    (testing "REQ-SHP-002 without a message, the option delivering the commits as they are is told"
      (let [printed (atom [])]
        (binding [*command-line-args* []]
          (is (= 2 (sut/ship (th/recording-printers printed) "." {:kind :tool}))))
        (is (th/printed? printed :errorln "--keep"))))))

(deftest local-task-test
  (testing "REQ-SHP-011 the task starting a site is `local`, or `try` where it is not renamed yet"
    (let [dir (th/temp-dir)]
      (doseq [task ["local" "try"]]
        (spit (str (fs/path dir "bb.edn")) (str "{:tasks {" task " (shell \"true\")}}"))
        (is (= task (#'sut/local-task dir)))))))

(def tried
  "What git says of a commit already on main."
  (assoc-in facts [:refs "origin/main"] "aaaaaaa1"))

(def ^:private clean
  "What GitHub says of a repository where nothing is in progress."
  {:remote-branches ["main"]
   :issues []
   :labels [{"name" "bloquant"}]
   :prs []
   :runs []})

(deftest promote-tool-test
  (let [promote
        (fn [facts runs & [remote]]
          (let [dispatched (atom [])]
            (with-redefs [repo-state/remote-facts (constantly (or remote clean))
                          build-deploy/read-trial-progress
                          (fn [& _] (throw (ex-info "A tool waits for no consumer" {})))
                          sut/dispatch! (fn [_ _ & args] (swap! dispatched conj (vec args)))]
              (assoc (told sut/promote {:kind :tool} facts runs "1.0.0") :dispatched @dispatched))))
        tag? (fn [asked] (some #(= ["git" "tag" "-a"] (take 3 %)) asked))]
    (testing "REQ-SHP-005 a tool is published by the workflow « Release », no tag being put here"
      (let [{:keys [exit asked dispatched]} (promote tried green)]
        (is (= 0 exit))
        (is (= [["release.yml"
                 "main"
                 {:tag "1.0.0"
                  :message "Version 1.0.0"
                  :commit "aaaaaaa1"}]]
               dispatched))
        (is (not (tag? asked)))
        (is (empty? (pushes asked)))))
    (testing "REQ-SHP-005 a tool without that workflow is told what to copy"
      (let [{:keys [exit dispatched printed]} (promote (assoc tried :dir (th/temp-dir)) green)]
        (is (= 1 exit))
        (is (empty? dispatched))
        (is (th/printed? printed :errorln "No workflow Release"))))
    (testing "REQ-SHP-023 what keeps a tool back is told, nothing being started"
      (let [{:keys [exit dispatched printed]} (promote tried
                                                       green
                                                       (assoc clean
                                                              :issues
                                                              [{"number" 3
                                                                "title" "Bug"
                                                                "labels" [{"name" "bloquant"}]}]))]
        (is (= 1 exit))
        (is (empty? dispatched))
        (is (th/printed? printed :errorln "open issue: #3 Bug"))))
    (testing
      "REQ-SHP-005 a commit not validated or not on main, or a number already taken, starts nothing"
      (doseq [[facts runs told-text]
              [[tried [] "is not validated"]
               [tried [(run-of sut/validation "failure")] "is not validated"]
               [tried [(run-of sut/validation nil)] "is not validated"]
               [(assoc tried :tags ["1.0.0"]) green "exists already"]
               [(assoc facts :not-ancestors #{["aaaaaaa1" "origin/main"]}) green "is not on main"]]]
        (let [{:keys [exit dispatched printed]} (promote facts runs)]
          (is (= 1 exit) told-text)
          (is (th/printed? printed :errorln told-text))
          (is (empty? dispatched) told-text))))))

(deftest promote-library-test
  (let [promote (fn [progress & [readings]]
                  (let [dispatched (atom [])
                        left (atom (or readings [clean]))]
                    (with-redefs [build-deploy/read-trial-progress
                                  (fn [_ asked] (is (= "aaaaaaa1" asked)) progress)
                                  repo-state/remote-facts (fn [& _]
                                                            (let [[facts & more] @left]
                                                              (when more (reset! left more))
                                                              facts))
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
        (is (empty? (pushes asked)) "the chain tags it, not the computer")))
    (let [everywhere {:untried []
                      :to-promote []}
          doc (fn [status conclusion]
                (assoc clean
                       :runs
                       [{"workflowName" "Documentation"
                         "status" status
                         "conclusion" conclusion
                         "createdAt" "2026-12-31T10:00:00Z"}]))
          running (doc "in_progress" nil)]
      (testing "REQ-SHP-023 a workflow running on main is waited for, and named once"
        (let [{:keys [exit dispatched printed]}
              (promote everywhere [running running (doc "completed" "success")])]
          (is (= 0 exit))
          (is (= 1 (count dispatched)))
          (is (th/printed? printed :normalln "Documentation"))))
      (testing
        "REQ-PUB-015 a branch or a pull request in progress is told once, the version being published"
        (let [work #(assoc %
                           :remote-branches ["main" "feature"]
                           :prs [{"number" 7
                                  "title" "Work"
                                  "labels" []}])
              {:keys [exit dispatched printed]}
              (promote everywhere [(work running) (work (doc "completed" "success"))])
              said #(count (filter (fn [[_ text]] (str/includes? text %)) @printed))]
          (is (= 0 exit))
          (is (= 1 (count dispatched)))
          (is (= 1 (said "remote branch: feature")))
          (is (= 1 (said "open pull request: #7 Work")))))
      (testing "REQ-SHP-023 what keeps the version back is told at once, nothing being started"
        (doseq [[readings told-text]
                [[[(doc "completed" "failure")] "Documentation failure"]
                 [[running (doc "completed" "failure")] "Documentation failure"]
                 [[(assoc clean
                          :prs
                          [{"number" 7
                            "title" "Work"
                            "labels" [{"name" "bloquant"}]}])]
                  "open pull request: #7 Work"]
                 [[(assoc clean :runs nil)] "not readable on GitHub: workflow runs"]]]
          (let [{:keys [exit dispatched printed]} (promote everywhere readings)]
            (is (= 1 exit) told-text)
            (is (empty? dispatched) told-text)
            (is (th/printed? printed :errorln told-text) told-text)))))))

(deftest promote-site-test
  (let [on-la (assoc-in facts [:refs "origin/la"] "aaaaaaa1")
        promote (fn [runs]
                  (let [dispatched (atom [])]
                    (assoc (with-redefs [sut/dispatch! (fn [_ _ _ ref _]
                                                         (swap! dispatched conj ref))]
                             (told sut/promote
                                   {:kind :site
                                    :deploy "Deploy"}
                                   on-la
                                   runs))
                           :dispatched
                           @dispatched)))]
    (testing "REQ-SHP-011 a commit of la GitHub refused is not put online"
      (let [{:keys [exit dispatched]} (promote [(run-of sut/validation "failure")])]
        (is (= 1 exit))
        (is (empty? dispatched))))
    (testing
      "REQ-SHP-011 else its deployment is started on la, as for an application: it moves main, not the computer"
      (let [{:keys [exit asked dispatched]} (promote green)]
        (is (= 0 exit))
        (is (= ["la"] dispatched))
        (is (empty? (pushes asked)))
        (is (not-any? #{"curl" "clever"} (map first asked)) "no trial environment to look at")))))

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

(def ^:private application
  {:kind :application
   :deploy "Deploy"
   :la {:version ["/version" :commit]
        :health "/health"}})

(defn- stops
  "The commands stopping an application among those `asked`."
  [asked]
  (filter #(= ["clever" "stop"] (take 2 %)) asked))

(deftest clever-app-test
  (testing "REQ-SHP-016 the application stopped is the one of the address, no other is guessed"
    (is (= "app_01234567-89ab-cdef-0123-456789abcdef" (sut/clever-app (:la-url facts))))
    (is (nil? (sut/clever-app "https://la.example.org")))
    (is (nil? (sut/clever-app "https://app-1.cleverapps.io")))))

(deftest switch-off-la-test
  (let [stop [["clever" "stop" "--app" "app_01234567-89ab-cdef-0123-456789abcdef"]]
        in-production (-> tried
                          (assoc-in [:refs "origin/la"] "aaaaaaa1")
                          (assoc-in [:refs "origin/main"] "aaaaaaa1")
                          (assoc :la-runs ["aaaaaaa1"]))
        prod (fn [facts & runs]
               (told sut/promote application facts (or runs [(run-of "Deploy" "success")])))]
    (testing "REQ-SHP-016 once production has the commit la runs, la is switched off"
      (doseq [facts [in-production (assoc in-production :la-url (str (:la-url facts) "/"))]
              :let [{:keys [exit asked printed]} (prod facts)]]
        (is (= 0 exit))
        (is (= stop (stops asked)))
        (is (th/printed? printed :normalln "la is switched off"))))
    (testing "REQ-SHP-016 after the deployment that `bb prod` follows too"
      (let [fetched (atom false)
            {:keys [exit asked]}
            (with-redefs [sut/dispatch! (fn [& _] (reset! fetched true))]
              (told sut/promote
                    application
                    (assoc in-production
                           :refs
                           (fn [ref]
                             (if (and (= "origin/main" ref) (not @fetched)) "bbbbbbb1" "aaaaaaa1")))
                    green))]
        (is (= 0 exit))
        (is @fetched)
        (is (= stop (stops asked)))))
    (testing "REQ-SHP-016 it stays on during a deployment, or when it runs something else"
      (is (empty? (stops (:asked (prod in-production (run-of "Deploy" nil))))))
      (is (empty? (stops (:asked (prod (assoc in-production :la-runs ["ccccccc1"]))))))
      (is (empty? (stops (:asked (prod (assoc in-production :la-runs [nil])))))))
    (testing "REQ-SHP-016 la received another commit during the deployment: a trial may be going on"
      (let [moved (atom false)
            {:keys [exit asked printed]} (with-redefs [sut/dispatch! (fn [& _] (reset! moved true))]
                                           (told sut/promote
                                                 application
                                                 (assoc in-production
                                                        :refs
                                                        #(cond
                                                           (= "origin/main" %)
                                                           (if @moved "aaaaaaa1" "bbbbbbb1")
                                                           @moved "ccccccc1"
                                                           :else "aaaaaaa1"))
                                                 green))]
        (is (= 0 exit))
        (is (empty? (stops asked)))
        (is (th/printed? printed :normalln "another commit"))))
    (testing "REQ-SHP-016 production is done: what goes wrong is told, without failing"
      (doseq [[why facts] {"refused" {:clever {:ok? false
                                               :out ""
                                               :err "not logged in"}}
                           "no clever" {:clever :missing}
                           "another address" {:la-url "https://la.example.org"}
                           "no address" {:la-url ""}}
              :let [{:keys [exit printed]} (prod (merge in-production facts))]]
        (is (= 0 exit) why)
        (is (th/printed? printed :errorln "la stays on") why)))
    (testing "REQ-SHP-016 an application that does not declare its la keeps it"
      (is (empty? (stops (:asked (told sut/promote
                                       (dissoc application :la)
                                       in-production
                                       [(run-of "Deploy" "success")]))))))))

(deftest wait-la-test
  (let [;; la has the commit already, production not
        delivered (assoc-in facts [:refs "origin/la"] "aaaaaaa1")
        la #(told sut/ship application (merge delivered %) green "-m" "M")]
    (testing "REQ-SHP-015 the trial is told once la runs the commit in good health, not before"
      (let [{:keys [exit asked printed]} (la {:la-runs [nil "bbbbbbb1" "aaaaaaa"]})]
        (is (= 0 exit))
        (is (= 4 (count (filter #(= "curl" (first %)) asked))) "three versions, then the health")
        (is (th/printed? printed :normalln (str "try it on " (:la-url facts))))))
    (testing "REQ-SHP-015 a la that never gets there fails the command"
      (doseq [facts [{:la-runs ["bbbbbbb1"]}
                     {:la-runs ["aaaaaaa1"]
                      :la-health "503"}]
              :let [{:keys [exit printed]} (la facts)]]
        (is (= 1 exit))
        (is (th/printed? printed :errorln "la does not run"))
        (is (not (th/printed? printed :normalln "try it")))))
    (testing
      "REQ-SHP-015 with nothing to deliver, and production up to date, la may be off: nothing is awaited"
      (let [{:keys [exit asked]} (la {:refs {"HEAD" "aaaaaaa1"
                                             "origin/la" "aaaaaaa1"
                                             "origin/main" "aaaaaaa1"}})]
        (is (= 0 exit))
        (is (not-any? #(= "curl" (first %)) asked))))))
