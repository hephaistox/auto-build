(ns auto-build.tasks.maintenance-test
  (:require
   [auto-build.os.cmd               :as build-cmd]
   [auto-build.tasks.maintenance    :as sut]
   [auto-build.tasks.socle-registry :as socle-registry]
   [auto-build.tasks.tool-versions  :as tool-versions]
   [auto-build.tasks.vulns          :as vulns]
   [auto-build.test-helpers         :as th]
   [babashka.fs                     :as fs]
   [clojure.edn                     :as edn]
   [clojure.string                  :as str]
   [clojure.test                    :refer [deftest is testing]]))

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

(defn- missing
  "A commit missing from a pin, on main since `days`, of this `title` when it is imposed."
  [sha days & [title]]
  (cond-> {:sha sha
           :on (.minus (java.time.Instant/now) (java.time.Duration/ofHours (long (* 24 days))))}
    title (assoc :imposed? true :title title)))

(defn- check
  "Checks the auto-build pin of `dir`, the latest auto-build commit being `latest-sha`, the pin lacking the commits
  `lacks`. Returns `[exit-code printed]`."
  ([dir latest-sha] (check dir latest-sha [(missing latest-sha 8)]))
  ([dir latest-sha lacks]
   (let [printed (atom [])]
     (with-redefs [sut/latest-auto-build-sha (constantly latest-sha)
                   sut/missing-commits (constantly lacks)]
       [(sut/check-auto-build (th/recording-printers printed) dir) printed]))))

(deftest parse-missing-commits-test
  (is (= [{:sha "a"
           :on (java.time.Instant/ofEpochSecond 10)
           :title "Un titre"
           :imposed? false}
          {:sha "b"
           :on (java.time.Instant/ofEpochSecond 5)
           :title "Faille corrigée"
           :imposed? true}]
         (sut/parse-missing-commits ["a 10 \tUn titre" "b 5 yes\tFaille corrigée"]))))

(deftest lateness-test
  (let [state (fn [commits] (:state (sut/lateness commits (java.time.Instant/now))))]
    (testing "REQ-MNT-003 a pin has 7 days to take a commit, from its arrival on main"
      (is (= :late (state [(missing "a" 6.9)])))
      (is (= :overdue (state [(missing "a" 7.1)]))))
    (testing "REQ-MNT-003 a dependency moving every day does not put the delay off"
      (is (= :late (state (map #(missing (str %) %) (range 7)))))
      (is (= :overdue (state (map #(missing (str %) %) (range 9))))))
    (testing "REQ-MNT-035 an imposed commit does not wait"
      (is (= :imposed (state [(missing "b" 0) (missing "a" 1 "Faille")]))))
    (testing "REQ-MNT-004 a history not read, or without the pin, is no short delay"
      (is (= :unreadable (state nil)))
      (is (= :unreadable (state [])))
      (is (= :not-on-main (state :not-on-main))))))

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
  (testing "REQ-MNT-003 A pin late since 7 days at most is only told"
    (let [[exit-code printed] (check (project {:git/sha pinned}) latest [(missing latest 2)])]
      (is (nil? exit-code))
      (is (th/printed? printed :normalln latest))
      (is (th/printed? printed :normalln "accepted until"))))
  (testing
    "REQ-MNT-004 When the latest commit can't be read, its repository is printed, and the check ends with 1"
    (let [[exit-code printed] (check (project {:git/sha pinned}) nil)]
      (is (= 1 exit-code))
      (is (th/printed? printed :errorln sut/auto-build-url)))))

(def core-url "https://github.com/hephaistox/auto-core")

(defn- sub-project
  "Writes `deps-edn` as the `deps.edn` of `dir`/`sub`."
  [dir sub deps-edn]
  (fs/create-dirs (fs/path dir sub))
  (spit (str (fs/path dir sub "deps.edn")) (pr-str deps-edn)))

(defn- read-edn [& path] (edn/read-string (slurp (str (apply fs/path path)))))

(deftest project-dirs-test
  (testing "The sub-projects are the :local/root inside the project, followed transitively"
    (let [dir (project nil
                       {:deps {'a/clj {:local/root "clj"}}
                        :aliases {:dev {:extra-deps {'a/cljs {:local/root "cljs"}}}}})]
      (sub-project dir "clj" {:deps {'a/cljc {:local/root "../cljc"}}})
      (sub-project dir "cljc" {})
      (sub-project dir "cljs" {:deps {'x/sibling {:local/root "../../elsewhere"}}})
      (is (= #{"" "clj" "cljs" "cljc"}
             (set (map #(str (fs/relativize (fs/canonicalize dir) (fs/canonicalize %)))
                       (sut/project-dirs (th/recording-printers (atom [])) dir))))
          "a sibling repository is not a sub-project"))))

(deftest hephaistox-pins-test
  (let [dir (project {:git/sha pinned}
                     {:deps {'a/clj {:local/root "clj"}
                             'metosin/malli {:mvn/version "1"}}})]
    (sub-project dir
                 "clj"
                 {:deps {'com.github.hephaistox/auto-core {:git/sha pinned
                                                           :git/url core-url}
                         'com.github.hephaistox/auto-opti {:local/root "../../auto_opti"}}})
    (is (= #{[:bb [:deps sut/auto-build-alias :git/sha]]
             [:deps [:deps 'com.github.hephaistox/auto-core :git/sha]]}
           (set (map (juxt :file :path)
                     (sut/hephaistox-pins (th/recording-printers (atom [])) dir))))
        "the pins of bb.edn and of the sub-projects, not the local ones nor the others")))

(deftest dep-url-test
  (is (= "u"
         (sut/dep-url 'com.github.hephaistox/auto-core
                      {:hephaistox/url "u"
                       :git/url "g"})))
  (is (= "g" (sut/dep-url 'com.github.hephaistox/auto-core {:git/url "g"})))
  (is (= "https://github.com/hephaistox/auto-build.git" (sut/dep-url sut/auto-build-alias {}))))

(defn- with-latest
  "Runs `f` with each repository's latest sha read from `shas`, a map url -> sha, a late pin lacking the commits
  `lacks`, one of 8 days by default."
  ([shas f] (with-latest shas [(missing latest 8)] f))
  ([shas lacks f]
   (with-redefs [sut/latest-sha (fn [url _] (get shas url))
                 sut/delivery-state (constantly nil)
                 sut/missing-commits (constantly lacks)]
     (f))))

(deftest check-pins-test
  (let [dir (project {:git/sha latest} {:deps {'a/clj {:local/root "clj"}}})]
    (sub-project dir
                 "clj"
                 {:deps {'com.github.hephaistox/auto-core {:git/sha pinned
                                                           :git/url core-url}}})
    (testing
      "REQ-MNT-002 Every hephaistox pin, sub-projects included, is compared to the main of its repository"
      (is (nil? (with-latest {sut/auto-build-url latest
                              core-url pinned}
                             #(sut/check-pins (th/recording-printers (atom [])) dir)))))
    (testing "An outdated pin prints both shas and the update command, and ends with 1"
      (let [printed (atom [])]
        (is (= 1
               (with-latest {sut/auto-build-url latest
                             core-url latest}
                            #(sut/check-pins (th/recording-printers printed) dir))))
        (is (th/printed? printed :errorln "auto-core"))
        (is (th/printed? printed :errorln pinned))
        (is (th/printed? printed :errorln "`bb deps`"))))
    (testing "REQ-MNT-003 REQ-MNT-035 REQ-MNT-004 what the pin lacks decides"
      (doseq [[lacks code level text]
              [[[(missing latest 2)] nil :normalln "accepted until"]
               [[(missing latest 2 "Faille corrigée")] 1 :errorln "« Faille corrigée »"]
               [:not-on-main 1 :errorln "not on the main of"]
               [nil 1 :errorln "Can't read the history of"]]]
        (let [printed (atom [])]
          (is (= code
                 (with-latest {sut/auto-build-url latest
                               core-url latest}
                              lacks
                              #(sut/check-pins (th/recording-printers printed) dir)))
              text)
          (is (th/printed? printed level text)))))
    (testing "REQ-MNT-004 A repository that can't be read fails the check"
      (let [printed (atom [])]
        (is (= 1
               (with-latest {sut/auto-build-url latest}
                            #(sut/check-pins (th/recording-printers printed) dir))))
        (is (th/printed? printed :errorln core-url))))))

(defn- package
  [dir version]
  (spit
   (str (fs/path dir "package.json"))
   (str "{\n    \"devDependencies\": {\n        \"shadow-cljs\": \"^" version "\"\n    }\n}\n")))

(deftest shadow-cljs-test
  (let [dir (project nil
                     {:aliases {:cljs {:extra-deps {sut/shadow-cljs-alias {:mvn/version
                                                                           "3.5.15"}}}}})
        printers (th/recording-printers (atom []))]
    (package dir "3.5.15")
    (is (= "3.5.15" (sut/shadow-cljs-jar-version printers dir)))
    (is (= "3.5.15" (sut/shadow-cljs-npm-version dir)))
    (is (nil? (sut/check-shadow-cljs printers dir)) "REQ-MNT-010 the same version")
    (package dir "3.4.12")
    (is (= 1 (sut/check-shadow-cljs printers dir)) "REQ-MNT-010 two versions fail the check")
    (testing "aligned on the jar, range prefix and layout kept, lock updated"
      (let [cmds (atom [])]
        (with-redefs [build-cmd/printing (fn [cmd & _] (swap! cmds conj cmd) {:status :success})]
          (is (nil? (sut/align-shadow-cljs printers dir))))
        (is (str/includes? (slurp (str (fs/path dir "package.json")))
                           "        \"shadow-cljs\": \"^3.5.15\""))
        (is (= [["npm" "install" "--package-lock-only" "--ignore-scripts"]] @cmds))))
    (testing "nothing to check without package.json"
      (is (nil? (sut/check-shadow-cljs printers (project nil {})))))))

(deftest upgrade-test
  (testing
    "REQ-MNT-005 The hephaistox pins follow their main, then the other deps are upgraded, but hephaistox ones"
    (let [dir (project {:git/sha pinned} {:deps {'a/clj {:local/root "clj"}}})
          steps (atom [])]
      (sub-project dir
                   "clj"
                   {:deps {'com.github.hephaistox/auto-core {:git/sha pinned
                                                             :git/url core-url}}})
      (with-redefs [sut/latest-sha (fn [url _]
                                     (get {sut/auto-build-url latest
                                           core-url latest}
                                          url))
                    sut/antq-outdated (constantly [])
                    build-cmd/printing
                    (fn [cmd & _]
                      (swap! steps conj
                        [(get-in (read-edn dir "bb.edn") [:deps sut/auto-build-alias :git/sha])
                         (get-in (read-edn dir "clj" "deps.edn")
                                 [:deps 'com.github.hephaistox/auto-core :git/sha])
                         cmd])
                      {:status :success})]
        (is (= 0 (sut/upgrade (th/recording-printers (atom [])) dir))))
      (is (= [[latest
               latest
               ["clojure"
                "-M:antq"
                "--upgrade"
                "--force"
                "--skip=github-action"
                "--exclude=com.github.hephaistox/auto-build"
                "--exclude=com.github.hephaistox/auto-core"]]]
             @steps)
          "antq runs once every hephaistox dependency is pinned, and leaves them alone"))))

(deftest local-hephaistox-deps-test
  (let [dir (project {:local/root "../auto_build"}
                     {:deps {'a/clj {:local/root "clj"}
                             'com.github.hephaistox/auto-web-cljc {:local/root "clj"}}})]
    (sub-project dir
                 "clj"
                 {:deps {'com.github.hephaistox/auto-core {:local/root "../../auto_core"}}})
    (is (= #{sut/auto-build-alias 'com.github.hephaistox/auto-core}
           (set (map :dep-alias (sut/local-hephaistox-deps (th/recording-printers (atom [])) dir))))
        "a sub-project of the repository is not a local dependency, a sibling one is")))

(deftest target-branch-test
  (is (= "main"
         (sut/target-branch "."
                            {"GITHUB_BASE_REF" "main"
                             "GITHUB_REF_NAME" "27/merge"}))
      "a pull request goes to its base branch")
  (is (= "main"
         (sut/target-branch "."
                            {"GITHUB_BASE_REF" ""
                             "GITHUB_REF_NAME" "main"}))
      "a push in CI goes to its own branch")
  (testing "REQ-MNT-011 a branch proposing a commit goes to the integration branch"
    (let [event (str (fs/path (th/temp-dir) "event.json"))]
      (spit event "{\"repository\": {\"default_branch\": \"la\"}}")
      (doseq [[branch target] {"ship/ecran" "la"
                               "deps/weekly" "la"
                               "dependabot/npm_and_yarn/react-20" "la"
                               "ecran" "ecran"
                               "main" "main"}]
        (is (= target
               (sut/target-branch "."
                                  {"GITHUB_REF_NAME" branch
                                   "GITHUB_EVENT_PATH" event})))))))

(deftest pin-in-delivery-test
  (let [remote (atom [(str latest "\trefs/heads/main") (str pinned "\trefs/heads/ship/a")])
        printers (th/recording-printers (atom []))
        dir (fn [sha]
              (project nil
                       {:deps {'com.github.hephaistox/auto-core {:git/sha sha
                                                                 :git/url core-url}}}))
        told (fn [f sha]
               (th/with-told (fn [[_ cmd _ & refs] _]
                               (if (not= "ls-remote" cmd)
                                 ;; the history of the late ones is not read here
                                 :fail
                                 (filter (fn [l]
                                           (some #(or (str/ends-with? l (str "\t" %))
                                                      (and (str/includes? % "ship/*")
                                                           (str/includes? l "/ship/")))
                                                 refs))
                                         @remote)))
                             #(f printers (dir sha))))
        check (partial told sut/check-pins)
        waiting (partial told sut/pins-in-delivery)]
    (testing "REQ-MNT-032 a commit on its delivery branch is accepted, and told as not on main yet"
      (is (nil? (check pinned)))
      (is (= ['com.github.hephaistox/auto-core] (waiting pinned))))
    (testing "REQ-MNT-032 not one of another branch"
      (is (= 1 (check "0123456789012345678901234567890123456789"))))
    (testing "REQ-MNT-032 once main moved to it, the former commit is late"
      (reset! remote [(str pinned "\trefs/heads/main")])
      (is (nil? (check pinned)))
      (is (empty? (waiting pinned)))
      (is (= 1 (check latest))))))

(deftest integration-branch-test
  (testing "REQ-MNT-011 the default branch of the repository, main when nothing says it"
    (doseq [[clone remote expected] [[["origin/main"] nil "main"]
                                     [:fail ["ref: refs/heads/la\tHEAD" "abc\tHEAD"] "la"]
                                     [:fail :fail "main"]]]
      (is (= expected
             (th/with-told (fn [[_ cmd] _]
                             ({"symbolic-ref" clone
                               "ls-remote" remote}
                              cmd))
                           #(sut/integration-branch "." {})))))
    (is (nil? (sut/event-default-branch "not json")))))

(deftest parse-antq-test
  (testing "socle:REQ-MAJ-007 antq ends with 1 when it finds outdated dependencies: it is an answer"
    (is (= [{:name "a/a"}] (sut/parse-antq 1 "Downloading\n({:name \"a/a\"})\n")))
    (is (= [] (sut/parse-antq 0 "")))
    (is (= [] (sut/parse-antq 0 "()\n"))))
  (testing "socle:REQ-MAJ-007 no answer is not « none is outdated »"
    (is (nil? (sut/parse-antq 1 "")))
    (is (nil? (sut/parse-antq 1 "Error building classpath")))
    (is (nil? (sut/parse-antq 2 "()"))))
  (testing "REQ-MNT-022 antq not answering, nothing is upgraded"
    (let [dir (project {:git/sha pinned} {})
          printed (atom [])]
      (with-redefs [sut/antq-outdated (fn [_ _]
                                        (throw (ex-info "antq does not tell" {::sut/antq true})))
                    build-cmd/printing (fn [& _] (throw (ex-info "Not to be run" {})))]
        (is (= 1 (sut/upgrade-clojure-deps (th/recording-printers printed) dir false)))
        (is (th/printed? printed :errorln "nothing is upgraded"))))))

(deftest cooldown-limit-test
  (testing "REQ-MNT-022 a dependency with too many recent versions is left aside, not adopted"
    (let [versions (map #(str "1." %) (range 40))
          outdated (fn [excluded]
                     (when-let [v (and (not (excluded "a/a"))
                                       (last (remove #(excluded (str "a/a@" %)) versions)))]
                       [{:name "a/a"
                         :latest-version v}]))]
      (is (contains? (sut/cooldown-excluded #{} outdated (constantly nil) (java.time.Instant/now))
                     "a/a")))))

(deftest security-excluded-test
  (let [versions {"a/a" ["1.0" "2.0" "3.0" "10.0"]
                  "b/b" ["1.0" "2.0"]
                  "c/c" ["1.0" "2.0" "3.0"]}
        outdated (fn [excluded]
                   (for [[lib vs] versions
                         :let [latest (last (remove #(excluded (str lib "@" %)) vs))]
                         :when (not= "1.0" latest)]
                     {:name lib
                      :version "1.0"
                      :latest-version latest}))
        grave (fn [lib version]
                (get {["a/a" "1.0"] #{"G-1" "G-2"}
                      ["a/a" "2.0"] #{"G-1"}
                      ["c/c" "1.0"] #{"G-3"}
                      ["c/c" "3.0"] #{}}
                     [lib version]
                     #{}))
        waiting #{"h/h" "a/a@2.0" "a/a@3.0" "a/a@10.0" "b/b@2.0" "c/c@3.0"}]
    (testing
      "socle:REQ-MAJ-007 only the oldest version that fixes is adopted without waiting; a dependency not vulnerable waits"
      (is (= (disj waiting "a/a@2.0")
             (sut/security-excluded waiting #{"h/h"} outdated grave #{"G-1" "G-2" "G-3"}))
          "2.0 fixes G-2, and c/c is fixed by the version old enough"))
    (testing "socle:REQ-MAJ-007 an advisory the project does not have, or accepted, lifts nothing"
      (is (= waiting (sut/security-excluded waiting #{"h/h"} outdated grave #{}))))))

(deftest upgrade-tools-test
  (let [run (fn [opts]
              (let [app-dir (th/temp-dir)
                    chain-dir (th/temp-dir)
                    env (fs/path chain-dir ".github" "tool-versions.env")]
                (fs/create-dirs (fs/parent env))
                (spit (str env) "FD_VERSION=1.0.0\nZPRINT_VERSION=1.0.0\n")
                (with-redefs [tool-versions/latest-fetcher (constantly (constantly "2.0.0"))
                              tool-versions/published-fetcher (constantly (constantly nil))
                              tool-versions/checksum-fetcher (constantly (constantly "sum"))
                              vulns/tool-grave
                              (fn [_ tool version]
                                (if (= [:fd "1.0.0"] [tool version]) #{"G-1"} #{}))]
                  [(sut/upgrade-tools (th/recording-printers (atom []))
                                      app-dir
                                      (assoc opts :chain-dir chain-dir))
                   (slurp (str env))])))]
    (testing
      "REQ-MNT-030 the tools only, in the directory of the chain, the too recent ones waiting"
      (is (= [0 "FD_VERSION=1.0.0\nZPRINT_VERSION=1.0.0\n"] (run {}))))
    (testing "REQ-MNT-030 socle:REQ-MAJ-007 as a security fix, the vulnerable one does not wait"
      (is (= [0 "FD_VERSION=2.0.0\nZPRINT_VERSION=1.0.0\n"] (run {:security? true}))))))

(deftest check-test
  (let [dir (project {:git/sha pinned} {})]
    (with-latest {sut/auto-build-url latest}
                 (fn []
                   (testing "REQ-MNT-011 Towards main, a gap ends with 1"
                     (is (= 1 (sut/check (th/recording-printers (atom [])) dir "main"))))
                   (testing "REQ-MNT-011 On a work branch, a gap is told without failing"
                     (let [printed (atom [])]
                       (is (nil? (sut/check (th/recording-printers printed) dir "feature")))
                       (is (th/printed? printed :errorln pinned))
                       (is (th/printed? printed :normalln "Not blocking"))))
                   (testing
                     "REQ-MNT-011 Towards la, the integration branch of an application, a gap fails"
                     (is (= 1 (sut/check (th/recording-printers (atom [])) dir "la" "la")))
                     (is (nil? (sut/check (th/recording-printers (atom [])) dir "ecran" "la"))))))
    (testing "REQ-MNT-011 In CI, a gap with the socle fails whatever the branch, unlike a late pin"
      (with-latest {sut/auto-build-url latest}
                   (fn []
                     (with-redefs [sut/in-ci? (constantly true)]
                       (is (nil? (sut/check (th/recording-printers (atom [])) dir "la")))
                       (with-redefs [socle-registry/check (constantly 1)]
                         (is (= 1 (sut/check (th/recording-printers (atom [])) dir "la"))))))))
    (testing "REQ-MNT-011 A local hephaistox dependency fails towards main"
      (is (= 1
             (with-latest {}
                          #(sut/check (th/recording-printers (atom []))
                                      (project {:local/root "../auto_build"} {})
                                      "main")))))))

(deftest update-pins-keeps-the-file-test
  (testing "REQ-MNT-005 Only the sha changes: the comments and the order of the file are kept"
    (let
      [dir (project {:git/sha latest} {})
       deps-edn
       (str
        ";; why this pin\n{:deps {;; the library\n        com.github.hephaistox/auto-core {:git/sha \""
        pinned
        "\" :git/url \""
        core-url
        "\"}\n        z/z {:mvn/version \"1\"}\n        a/a {:mvn/version \"1\"}}}\n")]
      (spit (str (fs/path dir "deps.edn")) deps-edn)
      (with-latest {sut/auto-build-url latest
                    core-url latest}
                   #(is (nil? (sut/update-pins (th/recording-printers (atom [])) dir))))
      (is (= (str/replace deps-edn pinned latest) (slurp (str (fs/path dir "deps.edn")))))
      (testing "REQ-SHP-017 a commit given is taken as it is, the main of its repository not read"
        (let [given (apply str (repeat 40 "c"))]
          (with-latest {sut/auto-build-url latest}
                       #(is (nil? (sut/update-pins (th/recording-printers (atom []))
                                                   dir
                                                   {'com.github.hephaistox/auto-core given}))))
          (is (= (str/replace deps-edn pinned given) (slurp (str (fs/path dir "deps.edn"))))))))))
