(ns auto-build.tasks.vulns-test
  (:require
   [auto-build.tasks.vulns  :as sut]
   [auto-build.test-helpers :as th]
   [babashka.fs             :as fs]
   [cheshire.core           :as json]
   [clojure.test            :refer [deftest is testing]]))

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

(deftest compiled-deps-test
  (let [deps (pr-str {'reagent/reagent {:mvn/version "2.0.1"
                                        :parents #{[]}}
                      'cljsjs/react {:mvn/version "18"
                                     :dependents ['reagent/reagent]}
                      'x/y {:mvn/version "1"
                            :dependents ['cljsjs/react]}
                      'thheller/shadow-cljs {:mvn/version "3"
                                             :parents #{[]}}})]
    (testing
      "REQ-MNT-026 a dependency declared compiled is delivered with all it brings, and them only"
      (is (= #{["reagent:reagent" "2.0.1"] ["cljsjs:react" "18"] ["x:y" "1"]}
             (sut/compiled-deps deps ['reagent/reagent])
             (sut/compiled-deps deps ["reagent/reagent"]))
          "written as a symbol, or as a text in a bb.edn"))
    (testing "REQ-MNT-026 a name that is no dependency is refused"
      (is (thrown? clojure.lang.ExceptionInfo (sut/compiled-deps deps ['reagnt/reagent])))))
  (let [lock {"packages" {"" {"devDependencies" {"react-dom" "^20"}}
                          "node_modules/react-dom" {"dependencies" {"scheduler" "^1"}}
                          "node_modules/scheduler" {"optionalDependencies" {"@x/y" "1"}}
                          "node_modules/a/node_modules/@x/y" {}
                          "node_modules/vite" {"dependencies" {"rollup" "4"}}
                          "node_modules/rollup" {}}}]
    (testing "REQ-MNT-026 the same for a npm package"
      (is (= #{"react-dom" "scheduler" "@x/y"} (sut/npm-with-dependencies lock ["react-dom"])))
      (is (thrown? clojure.lang.ExceptionInfo (sut/npm-with-dependencies lock ["react"]))))))

(deftest fixing-test
  (testing
    "socle:REQ-MAJ-007 a version fixes when it removes an advisory of the project and adds none"
    (is (sut/fixing? #{"G-1"} #{"G-1" "G-2"} #{"G-2"}))
    (is (not (sut/fixing? #{"G-1"} #{"G-1"} #{"G-1"})))
    (is (not (sut/fixing? #{"G-1"} #{"G-1"} #{"G-3"})))
    (is (not (sut/fixing? #{"G-1"} #{"G-2"} #{})))))

(deftest chain-outputs-test
  (let [advisory (fn [severity event]
                   {:advisory {"database_specific" {"severity" severity}
                               "affected" [{"ranges" [{"events" [{"introduced" "0"} event]}]}]}})
        outputs #(sut/chain-outputs % [])]
    (testing
      "REQ-MNT-027 the fix of a tool is proposed when a grave advisory has one, told by its last version affected too, or for a package a tool brings"
      (doseq [[fix? found] [[true (advisory "HIGH" {"fixed" "2"})]
                            [false (advisory "MODERATE" {"fixed" "2"})]
                            [true (advisory "HIGH" {"last_affected" "2"})]
                            [false (advisory "HIGH" {"limit" "2"})]
                            [true (assoc (advisory "HIGH" {"limit" "2"}) :bundled? true)]]]
        (is (= (str "fix=" fix? "\nsteps=false\n") (outputs [found]))))
      (is (= "fix=false\nsteps=false\n" (outputs []))))
    (testing "REQ-MNT-027 the third-party steps to fix are told apart"
      (is (= "fix=false\nsteps=true\n"
             (sut/chain-outputs [] [(advisory "HIGH" {"last_affected" "2"})])))
      (is (= "fix=false\nsteps=false\n" (sut/chain-outputs [] [(advisory "LOW" {"fixed" "2"})]))))))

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
    (testing "REQ-MNT-026 one of a development package compiled in a delivered file blocks"
      (is (= #{"G-1" "G-3"}
             (set (map :id
                       (:blocking (sut/npm-classify found (sut/npm-found delivered) {} #{"d"})))))))
    (testing "socle:REQ-MAJ-004 an advisory accepted after review does not block, for npm too"
      (let [res (sut/npm-classify found (sut/npm-found delivered) {"G-1" "reviewed"})]
        (is (empty? (:blocking res)))
        (is (= ["G-1"] (map :id (:accepted res))))))))

(deftest tool-package-json-test
  (testing "REQ-MNT-021 clever-tools is audited as the only tool of a project, at its fixed version"
    (is (= {"private" true
            "devDependencies" {"clever-tools" "5.8.0"}}
           (json/parse-string (sut/tool-package-json "clever-tools" "5.8.0"))))))

(deftest no-chain-test
  (testing
    "REQ-MNT-021 a directory of the chain without .github is told, and fails when it was given"
    (let [dir (th/temp-dir)
          run (fn [options]
                (let [printed (atom [])]
                  (with-redefs [sut/clojure-deps (constantly {:delivered #{}
                                                              :tools #{}})
                                sut/osv-found (constantly [])]
                    [(sut/vulns (th/recording-printers printed) dir options)
                     (th/printed? printed :errorln "No .github in")])))]
      (is (= [0 true] (run {})))
      (is (= [1 true] (run {:chain-dir dir})))
      (fs/create-dirs (fs/path dir ".github"))
      (is (= [0 false] (run {:chain-dir dir}))))))
