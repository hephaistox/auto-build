(ns auto-build.tasks.issues-test
  (:require
   [auto-build.tasks.issues :as sut]
   [auto-build.test-helpers :as th]
   [cheshire.core           :as json]
   [clojure.string          :as str]
   [clojure.test            :refer [deftest is testing]]))

(deftest cited-test
  (testing "REQ-SHP-024: what the commits of a work say of issues"
    (is (= {["h" "p" 1] :started
            ["h" "p" 2] :delivering
            ["h" "q" 3] :started
            ["o" "r" 4] :delivering}
           (sut/cited "h/p" ["A (#1)\n\nCloses #2" "B (REQ-A-1, #2, q#3)" "C\n\nfixes o/r#4"])))
    (is (= {["h" "p" 6] :started} (sut/cited "h/p" ["Followed by #5 (#6)\n\nAs in (#7) and #8"]))
        "talked about only")
    (is (= {} (sut/cited "h/p" ["(a#b, &#39; and https://x/y#5)"])) "not issues")))

(def item
  {:id "I"
   :project "P"
   :field "F"
   :status "À trier"
   :options {"En cours" "e"
             "Livraison en cours" "l"
             "Fait" "f"}})

(defn- issue
  [state labels status]
  {:state state
   :labels labels
   :known #{"en cours" "livraison en cours"}
   :items [(assoc item :status status)]})

(defn- told [wanted issue] (update (sut/changes wanted issue) :statuses (partial mapv :option)))

(deftest changes-test
  (testing "REQ-SHP-024: the label and the status say the same"
    (is (= {:add ["en cours"]
            :remove []
            :statuses ["e"]}
           (told :started (issue "OPEN" #{} "À trier"))))
    (is (= {:add ["livraison en cours"]
            :remove ["en cours"]
            :statuses ["l"]}
           (told :delivering (issue "OPEN" #{"en cours"} "En cours"))))
    (is (= {:add []
            :remove []
            :statuses []}
           (told :delivering (issue "OPEN" #{"livraison en cours"} "Livraison en cours")))
        "nothing is asked again"))
  (testing "REQ-SHP-024: it never goes back, nor starts what is put aside"
    (let [nothing {:add []
                   :remove []
                   :statuses []}]
      (is (= nothing (told :started (issue "OPEN" #{"livraison en cours"} "En cours"))))
      (is (= nothing (told :started (issue "OPEN" #{"gelé"} "À trier"))))
      (is (= nothing (told nil (issue "OPEN" #{} "À trier"))))))
  (testing "REQ-SHP-024: a closed issue is neither"
    (is (= {:add []
            :remove ["livraison en cours"]
            :statuses ["f"]}
           (told :delivering (issue "CLOSED" #{"livraison en cours"} "Livraison en cours"))))
    (is (= {:add []
            :remove []
            :statuses []}
           (told :started (issue "CLOSED" #{} "Abandonné")))))
  (testing "a repository without these labels, a project without these statuses"
    (is (= {:add []
            :remove []
            :statuses []}
           (told :started
                 (-> (issue "OPEN" #{} "Todo")
                     (assoc :known #{})
                     (assoc-in [:items 0 :options] {"Todo" "t"})))))))

(def answer
  "What GitHub answers of an open issue, without a label, in a project."
  {:data {:repository {:started {:name "en cours"}
                       :delivering {:name "livraison en cours"}
                       :issueOrPullRequest
                       {:state "OPEN"
                        :labels {:nodes []}
                        :projectItems {:nodes [{:id "I"
                                                :project {:id "P"
                                                          :field {:id "F"
                                                                  :options
                                                                  [{:id "e"
                                                                    :name "En cours"}
                                                                   {:id "l"
                                                                    :name "Livraison en cours"}]}}
                                                :fieldValueByName {:name "À trier"}}]}}}}})

(defn- git
  [& [cmd]]
  {:ok? true
   :out (case cmd
          "log" "A (#1)\n\u0000B\n\nCloses #2\n\u0000"
          "remote" "git@github.com:h/p.git")})

(defn- run
  "What `f`, given the printers and a `gh` answering `reply`, printed and asked."
  [reply f]
  (let [printed (atom [])
        asked (atom [])]
    (f (th/recording-printers printed) (fn [& args] (swap! asked conj (vec args)) (reply args)))
    {:printed (str/join "\n" (map str @printed))
     :asked @asked}))

(deftest update-test
  (testing "REQ-SHP-024: each issue of the work gets its label and its status"
    (let [{:keys [asked printed]} (run (constantly {:ok? true
                                                    :out (json/generate-string answer)})
                                       #(sut/update! %1 %2 (sut/work git "a..b")))]
      (is (= [["issue" "edit" "1" "-R" "h/p" "--add-label" "en cours"]
              ["issue" "edit" "2" "-R" "h/p" "--add-label" "livraison en cours"]]
             (filter #(= "issue" (first %)) asked)))
      (is (= ["option=e" "option=l"] (filter #(str/starts-with? % "option=") (flatten asked))))
      (is (str/includes? printed "https://github.com/h/p/issues/2"))))
  (testing "REQ-SHP-024: a refusal is told, the delivery goes on"
    (is (str/includes? (:printed (run (fn [[cmd]]
                                        (if (= "issue" cmd)
                                          {:ok? false
                                           :err "no right"}
                                          {:ok? true
                                           :out (json/generate-string answer)}))
                                      #(sut/update! %1 %2 {["h" "p" 1] :started})))
                       "no right"))
    (is (str/includes? (:printed (run (fn [_] (throw (java.io.IOException. "no gh")))
                                      #(sut/update! %1 %2 {["h" "p" 1] :started})))
                       "no gh")))
  (testing "a pull request, or an answer that is not one, changes nothing"
    (doseq [out ["" "<html>" "{\"data\":{\"repository\":{\"issueOrPullRequest\":{}}}}"]]
      (is (= 1
             (count (:asked (run (constantly {:ok? true
                                              :out out})
                                 #(sut/update! %1 %2 {["h" "p" 1] :started}))))))))
  (testing "no issue cited: nothing is asked"
    (is (nil? (sut/work (constantly {:ok? true
                                     :out "M"})
                        "a..b")))))

(deftest refresh-test
  (testing "REQ-SHP-024: the work not delivered yet, the branches linked and the closed issues"
    (let [closed (assoc-in answer
                  [:data :repository :issueOrPullRequest]
                  {:state "CLOSED"
                   :labels {:nodes [{:name "en cours"}]}})
          {:keys [asked]} (run (fn [args]
                                 {:ok? true
                                  :out (json/generate-string
                                        (cond
                                          (= ["issue" "list"] (take 2 args)) [{:number 9}]
                                          (some #{"number=9"} args) closed
                                          (some #(str/includes? % "linkedBranches") args)
                                          {:data {:repository
                                                  {:issues {:nodes
                                                            [{:number 7
                                                              :linkedBranches {:totalCount 1}}
                                                             {:number 8
                                                              :linkedBranches {:totalCount 0}}]}}}}
                                          :else answer))})
                               #(sut/refresh! %1 %2 git "origin/main"))]
      (is (= [["1" "--add-label" "en cours"]
              ["2" "--add-label" "livraison en cours"]
              ["7" "--add-label" "en cours"]
              ["9" "--remove-label" "en cours"]]
             (for [[cmd edit number _ _ & change] asked
                   :when (= ["issue" "edit"] [cmd edit])]
               (into [number] change)))))))
