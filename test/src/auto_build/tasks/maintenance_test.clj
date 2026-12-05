(ns auto-build.tasks.maintenance-test
  (:require
   [auto-build.os.cmd            :as build-cmd]
   [auto-build.tasks.maintenance :as sut]
   [auto-build.test-helpers      :as th]
   [babashka.fs                  :as fs]
   [clojure.edn                  :as edn]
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

(def pinned "51070f5793bd5c3526a1d5812ac9ded1bfceafeb")

(def latest "e6613d7aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa")

(defn- project
  "A temporary project whose bb.edn declares the auto-build dependency `dep`, and whose deps.edn holds `deps-edn`."
  ([dep] (project dep {}))
  ([dep deps-edn]
   (let [dir (th/temp-dir)]
     (spit (str (fs/path dir "bb.edn")) (pr-str {:deps (if dep {sut/auto-build-alias dep} {})}))
     (spit (str (fs/path dir "deps.edn")) (pr-str deps-edn))
     dir)))

(defn- check
  "Checks the auto-build pin of `dir`, the latest auto-build commit being `latest-sha`. Returns `[exit-code printed]`."
  [dir latest-sha]
  (let [printed (atom [])]
    (with-redefs [sut/latest-auto-build-sha (constantly latest-sha)]
      [(sut/check-auto-build (th/recording-printers printed) dir) printed])))

(deftest check-auto-build-test
  (testing "REQ-MNT-002 The pinned sha is compared to the latest commit of auto-build main"
    (is (nil? (first (check (project {:git/sha latest}) latest)))))
  (testing "REQ-MNT-002 Nothing is checked without pin, or with a local one"
    (is (nil? (first (check (project nil) latest))))
    (is (nil? (first (check (project {:local/root "../auto_build"}) latest)))))
  (testing "REQ-MNT-003 An outdated pin prints both shas and the update command, and ends with 1"
    (let [[exit-code printed] (check (project {:git/sha pinned}) latest)]
      (is (= 1 exit-code))
      (is (th/printed? printed :errorln pinned))
      (is (th/printed? printed :errorln latest))
      (is (th/printed? printed :errorln "`bb deps`"))))
  (testing
    "REQ-MNT-004 When the latest commit can't be read, its repository is printed, and the check ends with 1"
    (let [[exit-code printed] (check (project {:git/sha pinned}) nil)]
      (is (= 1 exit-code))
      (is (th/printed? printed :errorln sut/auto-build-url)))))

(deftest upgrade-test
  (testing
    "REQ-MNT-005 auto-build is pinned on its latest commit, then the other deps upgraded, but hephaistox ones"
    (let [dir (project {:git/sha pinned}
                       {:deps {'com.github.hephaistox/auto-core {:git/sha pinned}}})
          steps (atom [])]
      (with-redefs [sut/latest-auto-build-sha (constantly latest)
                    build-cmd/printing (fn [cmd & _]
                                         (swap! steps conj
                                           [(get-in (edn/read-string (slurp
                                                                      (str (fs/path dir "bb.edn"))))
                                                    [:deps sut/auto-build-alias :git/sha])
                                            cmd])
                                         {:status :success})]
        (is (= 0 (sut/upgrade (th/recording-printers (atom [])) dir))))
      (is (= [[latest
               ["clojure"
                "-M:antq"
                "--upgrade"
                "--force"
                "--skip=github-action"
                "--exclude=com.github.hephaistox/auto-build"
                "--exclude=com.github.hephaistox/auto-core"]]]
             @steps)
          "antq runs once auto-build is pinned"))))
