(ns ^:long auto-build.tasks.ship-version-test
  (:require
   [auto-build.tasks.deploy       :as build-deploy]
   [auto-build.tasks.ship         :as sut]
   [auto-build.tasks.ship-helpers :refer [project run-of]]
   [auto-build.test-helpers       :as th]
   [babashka.fs                   :as fs]
   [cheshire.core                 :as json]
   [clojure.test                  :refer [deftest is testing]]))

(deftest release-test
  (testing "A version has its form and its message"
    (doseq [args [["1.2"] ["1.2.3"] ["1.2.3-beta" "-m" "M"] []]]
      (binding [*command-line-args* args]
        (is (= 2 (sut/release (th/recording-printers (atom [])) ".")) args)))))

(defn- library-version
  "Runs `claude-ship 1.0.0` on a library already on main, `candidate?` telling whether it has a candidate, GitHub giving
  the `progresses` of its trial, one a reading. Returns the exit code, what was done and what was printed."
  [candidate? progresses & args]
  (let [dir (project [])
        done (atom [])
        printed (atom [])
        progresses (atom progresses)]
    (when candidate? (th/git dir "tag" "1.0.0-rc.1") (th/git dir "push" "-q" "origin" "1.0.0-rc.1"))
    (with-redefs [sut/monorepo-of (constantly "monorepo")
                  sut/release! (fn [_ _ tag _] (swap! done conj tag))
                  sut/run-bb (fn [_ & args] (swap! done conj (first args)) true)
                  sut/consumer-dir (fn [_ repo] repo)
                  build-deploy/consumer-state (constantly {:repo "o/app"
                                                           :pins #{}
                                                           :validation :success})
                  build-deploy/consumer-refusals (constantly [])
                  build-deploy/read-trial-progress (fn [_ _]
                                                     (let [[p & more] @progresses]
                                                       (reset! progresses more)
                                                       p))]
      (binding [*command-line-args* (concat ["1.0.0" "-m" "M"] args)]
        [(sut/ship (th/recording-printers printed)
                   dir
                   {:kind :library
                    :release {:consumers ["o/app"]
                              :coordinate "o/lib"}})
         @done
         printed]))))

(def ^:private untried
  {:untried ["o/app does not pin it on its la"]
   :to-promote []})

(def ^:private tried
  {:untried []
   :to-promote ["o/app"]})

(deftest library-version-test
  (testing "REQ-SHP-007 the candidate, its propagation, then the agreement is asked"
    (let [[exit done printed] (library-version false [untried tried])]
      (is (= [0 ["1.0.0-rc.1" "claude-propagate"]] [exit done]))
      (is (th/printed? printed :normalln "puts in production o/app"))))
  (testing "REQ-SHP-007 once agreed, the applications in production, then the final version"
    (is (= [0 ["claude-promote" "1.0.0"]] (take 2 (library-version true [tried] "--agreed")))))
  (testing "REQ-SHP-007 an agreement given before the trial does not count"
    (is (= [0 ["1.0.0-rc.1" "claude-propagate"]]
           (take 2 (library-version false [untried tried] "--agreed"))))
    (is (= [0 ["claude-propagate"]] (take 2 (library-version true [untried tried] "--agreed")))))
  (testing "REQ-SHP-007 a consumer the propagation does not reach is named"
    (let [[exit done printed] (library-version true [untried untried])]
      (is (= [1 ["claude-propagate"]] [exit done]))
      (is (th/printed? printed :errorln "Not tried everywhere yet")))))

(deftest consumer-dir-test
  (testing "REQ-SHP-007 an application is found by its name, its remote being the one waited for"
    (let [monorepo (th/temp-dir)
          dir (str (fs/path monorepo "my_app"))]
      (fs/create-dirs dir)
      (th/git dir "init" "-q")
      (th/git dir "remote" "add" "origin" "git@github.com:o/my-app.git")
      (is (= dir (sut/consumer-dir monorepo "o/my-app")))
      (is (nil? (sut/consumer-dir monorepo "other/my-app")))
      (is (nil? (sut/consumer-dir monorepo "o/absent"))))))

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
