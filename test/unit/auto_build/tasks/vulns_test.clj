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
  (testing
    "REQ-MNT-021 the Maven and git dependencies of `clojure -X:deps list`, local ones left out"
    (is (= #{["org.clojure:clojure" "1.12.4"] ["nrepl:nrepl" "1.8.0"] ["io.github.x/y" "abc"]}
           (sut/listed-deps (pr-str {'org.clojure/clojure {:mvn/version "1.12.4"}
                                     'nrepl/nrepl {:mvn/version "1.8.0"}
                                     'io.github.x/y {:git/sha "abc"}
                                     'io.github.x/z {:local/root "../z"}}))))))

(deftest osv-query-test
  (testing "REQ-MNT-021 one query per dependency, in the Maven ecosystem"
    (is (= {"queries" [{"package" {"ecosystem" "Maven"
                                   "name" "nrepl:nrepl"}
                        "version" "1.8.0"}]}
           (json/parse-string (sut/osv-query [["nrepl:nrepl" "1.8.0"]])))))
  (testing
    "REQ-MNT-021 a git dependency is looked up by its commit alone, a tool of the chain by its tag"
    (is (= {"queries" [{"commit" "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"}
                       {"package" {"ecosystem" "GIT"
                                   "name" "https://github.com/nodejs/node"}
                        "version" "v26.15.1"}]}
           (json/parse-string (sut/osv-query [["io.github.x/y"
                                               "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"]
                                              ["https://github.com/nodejs/node" "v26.15.1"]]))))))

(deftest chain-tools-test
  (testing
    "REQ-MNT-021 the tools of the chain are looked up at their fixed version, those OSV.dev does not know are named"
    (is (= {:covered #{["https://github.com/sharkdp/fd" "v10.5.2"] ["specy" "abc"]}
            :not-covered #{["Java" "21.0.13"]}}
           (sut/chain-tools [{:tool :fd
                              :version "10.5.2"}
                             {:tool :specy
                              :version "abc"}
                             {:tool :java
                              :version "21.0.13"}
                             {:tool :java
                              :version "21.0.13"}])))))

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

(deftest npm-test
  (let [via (fn [n id sev]
              {"name" n
               "range" "<2.0.0"
               "url" (str "https://github.com/advisories/" id)
               "title" "T"
               "severity" sev})
        report {"vulnerabilities" {"a" {"via" [(via "a" "G-1" "high") (via "a" "G-2" "moderate")]}
                                   "b" {"via" ["a"]}
                                   "d" {"via" [(via "d" "G-3" "critical")]}}}
        delivered (update report "vulnerabilities" dissoc "d")
        found (sut/npm-found report)]
    (testing
      "REQ-MNT-021 each advisory of npm audit once, a package vulnerable by another one left out"
      (is (= [["a <2.0.0" "G-1"] ["a <2.0.0" "G-2"] ["d <2.0.0" "G-3"]]
             (map (juxt :dep :id) found))))
    (testing "REQ-MNT-021 a report without vulnerability is empty, the one of a failed audit is nil"
      (is (= [] (sut/npm-found {"vulnerabilities" {}})))
      (is (nil? (sut/npm-found {"message" "ENOTFOUND"}))))
    (testing
      "socle:REQ-MAJ-004 a critical or high advisory of a delivered npm package blocks, one of a development package warns"
      (let [res (sut/npm-classify found (sut/npm-found delivered) {})]
        (is (= ["G-1"] (map :id (:blocking res))))
        (is (= #{"G-2" "G-3"} (set (map :id (:warnings res)))))))
    (testing "socle:REQ-MAJ-004 an advisory accepted after review does not block, for npm too"
      (let [res (sut/npm-classify found (sut/npm-found delivered) {"G-1" "reviewed"})]
        (is (empty? (:blocking res)))
        (is (= ["G-1"] (map :id (:accepted res))))))))
