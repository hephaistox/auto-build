(ns auto-build.tasks.maintenance-test
  (:require
   [auto-build.tasks.maintenance :as sut]
   [clojure.test                 :refer [deftest is testing]]))

(deftest parse-ls-remote-test
  (is (= "abc123" (sut/parse-ls-remote ["abc123\trefs/heads/main"])))
  (is (nil? (sut/parse-ls-remote [])))
  (is (nil? (sut/parse-ls-remote nil))))

(deftest pin-status-test
  (testing "No pin, local pin and unknown latest are told apart"
    (is (= :no-pin (sut/pin-status nil "abc")))
    (is (= :local (sut/pin-status {:is-local? true} "abc")))
    (is (= :unknown-latest (sut/pin-status {:dep {:git/sha "abc"}} nil))))
  (testing "A pin is up to date only on the latest sha"
    (is (= :up-to-date (sut/pin-status {:dep {:git/sha "abc"}} "abc")))
    (is (= :outdated (sut/pin-status {:dep {:git/sha "old"}} "abc")))))

(deftest antq-cmd-test
  (is (= ["clojure" "-M:antq" "--upgrade" "--force" "--skip=github-action"] (sut/antq-cmd #{})))
  (is (= ["clojure"
          "-M:antq"
          "--upgrade"
          "--force"
          "--skip=github-action"
          "--exclude=com.github.hephaistox/auto-build"
          "--exclude=com.github.hephaistox/auto-core"]
         (sut/antq-cmd #{"com.github.hephaistox/auto-core" "com.github.hephaistox/auto-build"}))))

(deftest hephaistox-dep?-test
  (is (sut/hephaistox-dep? 'com.github.hephaistox/auto-core))
  (is (sut/hephaistox-dep? 'io.github.hephaistox/auto-build))
  (is (not (sut/hephaistox-dep? 'metosin/malli))))
