(ns ^:long auto-build.git-test
  "What auto-build reads in a real git, or asks it, once: the other tests take the answers of git for granted."
  (:require
   [auto-build.project.cfg-mgt      :as cfg-mgt]
   [auto-build.tasks.gha            :as gha]
   [auto-build.tasks.maintenance    :as maintenance]
   [auto-build.tasks.resources      :as resources]
   [auto-build.tasks.ship           :as ship]
   [auto-build.tasks.socle          :as socle]
   [auto-build.tasks.socle-proof    :as socle-proof]
   [auto-build.tasks.socle-registry :as socle-registry]
   [auto-build.test-helpers         :as th]
   [babashka.fs                     :as fs]
   [clojure.string                  :as str]
   [clojure.test                    :refer [deftest is testing]]))

(defn- pinning
  "A project pinning `dep` for auto-core."
  [dep]
  (let [dir (th/temp-dir)]
    (spit (str (fs/path dir "deps.edn")) (pr-str {:deps {'com.github.hephaistox/auto-core dep}}))
    dir))

(deftest git-test
  (let [dir (th/git-repo)]
    (spit (str (fs/path dir "new.txt")) "new")
    (testing
      "REQ-PRJ-009 The modified files, the current branch and the last commit sha of a git repo"
      (let [{:keys [git-status actual-branch actual-sha]} (cfg-mgt/git-data dir)]
        (is (= ["?? new.txt"] git-status))
        (is (= "main" actual-branch))
        (is (= (first (th/git dir "rev-parse" "HEAD")) actual-sha))))
    (testing "Not a git repo" (is (nil? (cfg-mgt/git-data (th/temp-dir))))))
  (testing "REQ-PRJ-010 The subdirectories containing a git repo"
    (let [dir (th/temp-dir)]
      (doseq [d ["a" "b" "plain"]] (fs/create-dirs (fs/path dir d)))
      (th/git (str (fs/path dir "a")) "init" "-q")
      (th/git (str (fs/path dir "b")) "init" "-q")
      (is (= ["a" "b"] (cfg-mgt/local-repos dir))))))

(deftest integration-branch-test
  (testing "REQ-MNT-011 the default branch of the repository, main when nothing says it"
    (let [dir (th/git-repo true)]
      (th/git (th/remote-of dir) "symbolic-ref" "HEAD" "refs/heads/la")
      (th/git dir "push" "-q" "origin" "main:la")
      (is (= "la" (maintenance/integration-branch dir {})) "asked to the remote")
      (th/git dir "remote" "set-head" "origin" "main")
      (is (= "main" (maintenance/integration-branch dir {})) "read in the clone")
      (is (= "main" (maintenance/integration-branch (th/temp-dir) {})))
      (is (nil? (maintenance/event-default-branch "not json"))))))

(deftest pin-in-delivery-test
  (let [lib (th/git-repo true)
        url (th/remote-of lib)
        head #(first (th/git lib "rev-parse" "HEAD"))
        commit! (fn [msg] (th/git lib "commit" "-q" "--allow-empty" "-m" msg) (head))
        on-main (head)
        shipped (commit! "shipped")
        _ (th/git lib "push" "-q" "origin" "HEAD:refs/heads/ship/a")
        other (commit! "other")
        _ (th/git lib "push" "-q" "origin" "HEAD:refs/heads/work")
        pinned-on (fn [sha]
                    (pinning {:git/sha sha
                              :git/url url}))
        printers (th/recording-printers (atom []))
        check #(maintenance/check-pins printers (pinned-on %))
        waiting #(maintenance/pins-in-delivery printers (pinned-on %))]
    (testing "REQ-MNT-032 a commit on its delivery branch is accepted, and told as not on main yet"
      (is (nil? (check shipped)))
      (is (= ['com.github.hephaistox/auto-core] (waiting shipped))))
    (testing "REQ-MNT-032 not one of another branch"
      (is (= 1 (check other)))
      (is (empty? (waiting other))))
    (testing "REQ-MNT-032 once main moved to it, the former commit is late"
      (th/git lib "push" "-q" "origin" (str shipped ":refs/heads/main"))
      (th/git lib "push" "-q" "origin" "--delete" "ship/a")
      (is (nil? (check shipped)))
      (is (empty? (waiting shipped)))
      (let [printed (atom [])]
        (is (nil? (maintenance/check-pins (th/recording-printers printed) (pinned-on on-main))))
        (is (th/printed? printed :normalln "accepted until"))))))

(deftest late-pin-test
  (let [lib (th/git-repo true)
        url (th/remote-of lib)
        now (quot (System/currentTimeMillis) 1000)
        commit! (fn [msg days]
                  (th/git lib "commit" "-q" "--allow-empty" "-m" msg)
                  ;; dated by its committer, as it is read
                  (th/git lib
                          "-c"
                          (str "alias.dated=!GIT_COMMITTER_DATE='@"
                               (- now (* days 86400))
                               " +0000' git commit -q --amend --allow-empty --no-edit")
                          "dated")
                  (first (th/git lib "rev-parse" "HEAD")))
        push! #(th/git lib "push" "-q" "origin" "HEAD:refs/heads/main")
        check (fn [sha]
                (let [printed (atom [])]
                  [(maintenance/check-pins (th/recording-printers printed)
                                           (pinning {:git/sha sha
                                                     :git/url url}))
                   printed]))
        old (commit! "old" 20)
        overdue (commit! "overdue" 8)
        recent (commit! "recent" 2)
        _ (commit! "last" 0)]
    (push!)
    (testing "REQ-MNT-003 the oldest commit missing decides, not the last"
      (is (= 1 (first (check old))))
      (is (nil? (first (check overdue))))
      (is (th/printed? (second (check overdue)) :normalln "accepted until")))
    (testing
      "REQ-MNT-035 REQ-SHP-012 a commit imposed as `bb la` does is asked at once, with its reason"
      (let [imposed
            (commit! (ship/message-imposed "Fix\n\nCo-Authored-By: A <a@x>" "Faille corrigée") 0)
            after (commit! "after" 0)
            _ (push!)
            [code printed] (check recent)]
        (is (= 1 code))
        (is (th/printed? printed :errorln imposed))
        (is (th/printed? printed :errorln "Faille corrigée"))
        (testing "a later commit contains it"
          (commit! "end" 0)
          (push!)
          (is (nil? (first (check imposed))))
          (is (nil? (first (check after)))))))
    (testing "REQ-MNT-004 a commit not on main, or a history not read, fails"
      (th/git lib "checkout" "-q" "-b" "work" old)
      (let [aside (commit! "aside" 0)]
        (th/git lib "push" "-q" "origin" "work")
        (is (= :not-on-main (maintenance/missing-commits url aside "."))))
      (is (nil? (maintenance/missing-commits "/nonexistent" old "."))))))

(deftest resources-test
  (let [dir (th/git-repo)
        printed (atom [])
        run #(resources/resources (th/recording-printers printed) dir)]
    (spit (str (fs/path dir "README.org")) "* Images\n")
    (spit (str (fs/path dir "duck.png")) "x")
    (th/git dir "add" "-A")
    (testing "REQ-MNT-029 a resource not listed fails, named"
      (is (= 1 (run)))
      (is (th/printed? printed :errorln "duck.png")))
    (testing "REQ-MNT-029 listed, it passes"
      (spit (str (fs/path dir "README.org")) "[[file:duck.png]]")
      (is (= 0 (run))))
    (testing "REQ-MNT-029 a missing list fails"
      (is (= 1
             (resources/resources (th/recording-printers printed)
                                  dir
                                  {:lists ["ASSETS.md"]
                                   :dirs ["none"]}))))))

(deftest proof-sources-test
  (let [dir (th/git-repo)
        socle (th/git-repo)
        write! (fn [root path content]
                 (fs/create-dirs (fs/parent (fs/path root path)))
                 (spit (str (fs/path root path)) content))
        _ (write! dir "src/a/b.clj" "(ns a.b)")
        _ (write! dir ".gitignore" "target/\n")
        _ (write! dir
                  "test/unit/a/b_test.clj"
                  "(deftest one-test) (defspec ^:long two-property 10) (call three-test)")
        _ (write! socle "socle_depot.sysreq" "")
        sources (socle-proof/sources dir socle)
        missing (partial socle-proof/missing dir sources)]
    (testing "REQ-MNT-033 what exists is not told, a file may be named by the end of its path"
      (is
       (empty?
        (missing
         "src/a/b.clj, b.clj, a/b_test.clj, b-test/one-test, a.b-test/two-property, b_test.clj:one-test"))))
    (testing "REQ-MNT-033 a file or a test that does not exist is told"
      (is (= ["src/a/c.clj" "xb.clj" "b-test/three-test" "z-test/one-test"]
             (missing "src/a/c.clj, xb.clj, b.clj, b-test/three-test, z-test/one-test"))))
    (testing "REQ-MNT-033 the socle and the running auto-build are at hand too"
      (is (empty? (missing "socle_depot.sysreq ; socle-proof-test/missing-test d'auto-build")))
      (is (= ["socle-proof-test/gone-test"] (missing "socle-proof-test/gone-test d'auto-build"))))
    (testing "REQ-MNT-033 a file built, or of another project, is not told"
      (is (empty? (missing "target/mesures.json")))
      (is (empty? (missing "limits.cljc d'auto-core"))))
    (testing "A project git does not read has nothing said missing"
      (let [no-repo (str (fs/create-temp-dir))]
        (is (nil? (socle-proof/sources no-repo socle)))
        (is (empty? (socle-proof/missing no-repo nil "src/a/c.clj")))))
    (is (str/ends-with? (first (last sources)) (str (fs/file-name (fs/cwd)))))))

(deftest socle-dates-test
  (testing "REQ-MNT-017 the dates of a requirement are read in the history of the socle"
    (let [dir (th/git-repo)
          write! (fn [text]
                   (spit (str (fs/path dir "socle_a.sysreq")) text)
                   (th/git dir "add" "-A")
                   (th/git dir "commit" "-q" "-m" "socle"))
          date? #(re-matches #"\d{4}-\d\d-\d\d" (str %))]
      (write! "  REQ-A-1 \"T\" : ubiquitous\n    \"a\"\n    priority must\n")
      (is (date? (socle-registry/created-on dir "REQ-A-1")))
      (is (date? (socle-registry/changed-on dir "socle_a.sysreq" "REQ-A-1")))
      (write! "")
      (is (date? (socle-registry/removed-on dir "REQ-A-1")))
      (testing "in a clone of its own"
        (is (= (first (th/git dir "rev-parse" "HEAD")) (:sha (socle/clone! dir (th/temp-dir) "."))))
        (is (nil? (socle/clone! "/nonexistent" (th/temp-dir) ".")))))))

(deftest gha-diff-test
  (testing "REQ-QUA-013 what the formatting rewrites is seen"
    (let [dir (th/git-repo)
          formatted? #(gha/formatted? (th/recording-printers (atom [])) dir %)]
      (is (formatted? "true"))
      (is (not (formatted? "cp .git/HEAD README.md"))))))
