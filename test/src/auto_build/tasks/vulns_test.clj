(ns auto-build.tasks.vulns-test
  (:require
   [auto-build.tasks.vulns :as sut]
   [cheshire.core          :as json]
   [clojure.test           :refer [deftest is testing]]))

(deftest severity-test
  (testing
    "socle:REQ-MAJ-004 critical and high advisories block, an advisory without severity counts as high"
    (is (sut/blocking? {"database_specific" {"severity" "CRITICAL"}}))
    (is (sut/blocking? {"database_specific" {"severity" "high"}}))
    (is (not (sut/blocking? {"database_specific" {"severity" "MODERATE"}})))
    (is (= "MEDIUM" (sut/severity {"database_specific" {"severity" "MODERATE"}})))
    (is (sut/blocking? {}))))

(deftest listed-deps-test
  (testing "REQ-MNT-021 the Maven dependencies of `clojure -X:deps list`, git ones left out"
    (is (= #{["org.clojure:clojure" "1.12.4"] ["nrepl:nrepl" "1.8.0"]}
           (sut/listed-deps (pr-str {'org.clojure/clojure {:mvn/version "1.12.4"}
                                     'nrepl/nrepl {:mvn/version "1.8.0"}
                                     'io.github.x/y {:git/sha "abc"}}))))))

(deftest osv-query-test
  (testing "REQ-MNT-021 one query per dependency, in the Maven ecosystem"
    (is (= {"queries" [{"package" {"ecosystem" "Maven"
                                   "name" "nrepl:nrepl"}
                        "version" "1.8.0"}]}
           (json/parse-string (sut/osv-query [["nrepl:nrepl" "1.8.0"]]))))))

(deftest classify-test
  (let [high {"database_specific" {"severity" "HIGH"}}
        low {"database_specific" {"severity" "LOW"}}
        found [{:dep "a:a 1"
                :id "G-1"
                :advisory high}
               {:dep "a:a 1"
                :id "G-2"
                :advisory low}
               {:dep "t:t 2"
                :id "G-3"
                :advisory high}
               {:dep "a:a 1"
                :id "G-4"
                :advisory high}]
        res (sut/classify found {"G-4" "reviewed"} #{["a:a" "1"]})]
    (testing
      "socle:REQ-SEC-014 a critical or high advisory of a delivered dependency blocks, a tool or a lower one warns"
      (is (= ["G-1"] (map :id (:blocking res))))
      (is (= ["G-2" "G-3"] (map :id (:warnings res)))))
    (testing "REQ-MNT-021 an advisory accepted after review is told, not failed on"
      (is (= ["G-4"] (map :id (:accepted res)))))))
