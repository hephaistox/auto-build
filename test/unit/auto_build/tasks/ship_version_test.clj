(ns ^:long auto-build.tasks.ship-version-test
  (:require
   [auto-build.tasks.deploy       :as build-deploy]
   [auto-build.tasks.ship         :as sut]
   [auto-build.tasks.ship-helpers :refer [green project run-of run-task]]
   [auto-build.test-helpers       :as th]
   [babashka.fs                   :as fs]
   [cheshire.core                 :as json]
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
    (let [dir (project [])]
      (is (= "local" (#'sut/local-task dir)))
      (spit (str (fs/path dir "bb.edn")) "{:tasks {try (shell \"true\")}}")
      (is (= "try" (#'sut/local-task dir))))))

(defn- remote-tags [dir] (th/git (th/remote-of dir) "tag" "-l"))

(deftest promote-tool-test
  (let [dir (project [])
        tried (first (th/git dir "rev-parse" "HEAD"))
        promote #(apply run-task sut/promote dir {:kind :tool} %1 %&)]
    (testing "REQ-SHP-005 a commit not validated, or that GitHub refuses, gets no tag"
      (doseq [runs [[] [(run-of sut/validation "failure")] [(run-of sut/validation nil)]]]
        (is (= 1 (:exit (promote runs "1.0.0"))) runs)
        (is (empty? (remote-tags dir)))))
    (testing "REQ-SHP-005 a tag that GitHub refuses does not stay on the computer"
      (let [hook (fs/path (th/remote-of dir) "hooks" "pre-receive")]
        (spit (str hook) "#!/bin/sh\nexit 1\n")
        (fs/set-posix-file-permissions hook "rwxr-xr-x")
        (is (= 1 (:exit (promote green "1.0.0"))))
        (is (empty? (th/git dir "tag" "-l")))
        (fs/delete hook)))
    (testing
      "REQ-SHP-005 the tag of a tool is put on the commit tried, on main, nothing else being started"
      (let [{:keys [exit gh printed]} (promote green "1.0.0")]
        (is (= 0 exit) @printed)
        (is (empty? gh))
        (is (= [tried] (th/git (th/remote-of dir) "rev-parse" "1.0.0^{commit}")))
        (is (= ["Version 1.0.0"] (th/git dir "tag" "-l" "--format=%(contents:subject)" "1.0.0")))))
    (testing "REQ-SHP-005 a number already taken is refused"
      (is (= 1 (:exit (promote green "1.0.0")))))
    (testing "REQ-SHP-005 a commit that is not on main is refused"
      (th/git dir "commit" "-q" "--allow-empty" "-m" "not delivered")
      (let [{:keys [exit printed]} (promote green "1.0.1")]
        (is (= 1 exit))
        (is (th/printed? printed :errorln "is not on main"))
        (is (= ["1.0.0"] (remote-tags dir)))))))

(deftest promote-library-test
  (let [dir (project [])
        sha (first (th/git dir "rev-parse" "HEAD"))
        promote (fn [progress]
                  (let [dispatched (atom [])]
                    (with-redefs [build-deploy/read-trial-progress
                                  (fn [_ asked] (is (= sha asked)) progress)
                                  sut/dispatch! (fn [_ _ & args]
                                                  (swap! dispatched conj (vec args)))]
                      (assoc (run-task sut/promote dir {:kind :library} green "1.0.0" "-m" "M")
                             :dispatched
                             @dispatched))))]
    (testing
      "REQ-SHP-007 refused while a consumer has not tried the commit, or not in production, each named"
      (doseq [[progress told] [[{:untried ["o/app does not pin it on its la"]
                                 :to-promote []}
                                "o/app does not pin it on its la"]
                               [{:untried []
                                 :to-promote ["o/app"]}
                                "not in production yet: o/app"]]]
        (let [{:keys [exit printed dispatched]} (promote progress)]
          (is (= 1 exit))
          (is (empty? dispatched))
          (is (th/printed? printed :errorln told)))))
    (testing "REQ-SHP-005 then the workflow « Release » publishes the very commit"
      (let [{:keys [exit dispatched]} (promote {:untried []
                                                :to-promote []})]
        (is (= 0 exit))
        (is (= [["release.yml"
                 "main"
                 {:tag "1.0.0"
                  :message "M"
                  :commit sha}]]
               dispatched))
        (is (empty? (remote-tags dir)) "the chain tags it, not the computer")))))

(deftest promote-again-test
  (testing "REQ-SHP-008 a commit on main whose deployment failed is deployed again, and followed"
    (doseq [kind [:site :application]]
      (let [dir (project [])
            conclusion (atom "failure")
            gh (atom [])
            sh sut/sh
            promote #(with-redefs [sut/pause-ms 0
                                   sut/sh (fn [d & [cmd & args :as all]]
                                            (if (= "gh" cmd)
                                              (do (when (= "rerun" (second args))
                                                    (swap! gh conj (vec args))
                                                    (reset! conclusion "success"))
                                                  {:ok? true
                                                   :out (json/generate-string
                                                         [(assoc (run-of "Deploy" @conclusion)
                                                                 :databaseId
                                                                 7)])
                                                   :err ""})
                                              (apply sh d all)))]
                       (sut/promote! (th/recording-printers (atom []))
                                     dir
                                     {:kind kind
                                      :checks [sut/validation]
                                      :deploy "Deploy"}))]
        (promote)
        (is (= [["run" "rerun" "7"]] @gh) kind)
        (testing "a deployment that succeeded is left as it is"
          (promote)
          (is (= 1 (count @gh)) kind))))))
