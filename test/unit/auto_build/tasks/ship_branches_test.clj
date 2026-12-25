(ns ^:long auto-build.tasks.ship-branches-test
  (:require
   [auto-build.tasks.ship         :as sut]
   [auto-build.tasks.ship-helpers :refer
                                  [green project remote-branches remote-log run-of run-task ship]]
   [auto-build.test-helpers       :as th]
   [babashka.fs                   :as fs]
   [clojure.string                :as str]
   [clojure.test                  :refer [deftest is testing]]))

(deftest branches-test
  (testing "REQ-SHP-006 an application: a pull request, then la, never main"
    (let [dir (project [])]
      (th/git dir "switch" "-q" "-c" "ecran" "origin/la")
      (spit (str (fs/path dir "a.txt")) "a")
      (th/git dir "add" "-A")
      (th/git dir "commit" "-q" "-m" "wip")
      (th/git dir "push" "-q" "origin" "ecran")
      (let [{:keys [exit gh]} (ship dir {:kind :application} green "-m" "Écran")]
        (is (= 0 exit))
        (is (some #(= ["pr" "create" "--head" "ship/ecran" "--base" "la"] (take 6 %)) gh))
        (is (= ["Écran" "tasks" "init"] (remote-log dir "la")))
        (is (= ["tasks" "init"] (remote-log dir "main")))
        (is (= ["la"] (th/git dir "branch" "--show-current")))
        (testing "REQ-SHP-003 the branch of the work and the one proposing it are deleted"
          (is (= #{"main" "la"} (remote-branches dir)))))))
  (testing "REQ-SHP-003 a remote branch holding other commits than the work delivered stays"
    (let [dir (project [])]
      (th/git dir "switch" "-q" "-c" "ecran" "origin/la")
      (th/git dir "commit" "-q" "--allow-empty" "-m" "of another")
      (th/git dir "push" "-q" "origin" "ecran")
      (th/git dir "reset" "-q" "--hard" "origin/la")
      (spit (str (fs/path dir "a.txt")) "a")
      (th/git dir "add" "-A")
      (th/git dir "commit" "-q" "-m" "wip")
      (is (= 0 (:exit (ship dir {:kind :tool} green "-m" "Écran"))))
      (is (= #{"main" "la" "ecran"} (remote-branches dir)))))
  (testing "REQ-SHP-001 the work is put on top of a branch that moved"
    (let [dir (project ["A"])
          other (str (fs/path (th/temp-dir) "other"))]
      (th/git "." "clone" "-q" (th/remote-of dir) other)
      (th/git other
              "-c"
              "user.name=o" "-c"
              "user.email=o@x" "commit"
              "-q" "--allow-empty"
              "-m" "other")
      (th/git other "push" "-q" "origin" "main")
      (is (= 0 (:exit (ship dir {:kind :tool} green "-m" "A"))))
      (is (= ["A" "other" "tasks" "init"] (remote-log dir "main")))))
  (testing "A wrong use ends with 2"
    (doseq [[kind args] {:tool ["1.2.3" "-m" "M"]
                         :library []
                         :site ["--unknown"]}]
      (is (= 2 (:exit (apply ship "." {:kind kind} [] args)))))))

(deftest site-test
  (let [path {:kind :site
              :deploy "Deploy"}
        runs (conj green (run-of "Deploy" "success"))
        promote #(run-task sut/promote % path runs)]
    (testing "REQ-SHP-011 a site is validated, then started on the computer, main untouched"
      (let [dir (project ["A" "B"])
            {:keys [exit printed]} (ship dir path green "-m" "Concert")]
        (is (= 0 exit))
        (is (= ["tasks" "init"] (remote-log dir "main")))
        (is (= #{"main" "la" "ship/concert"} (remote-branches dir)))
        (is (fs/exists? (fs/path dir ".git" "tried")))
        (is (th/printed? printed :normalln "bb claude-promote"))
        (testing
          "REQ-SHP-011 once agreed, main moves to the commit tried, and its branch is deleted"
          (is (= 0 (:exit (promote dir))))
          (is (= ["Concert" "tasks" "init"] (remote-log dir "main")))
          (is (= #{"main" "la"} (remote-branches dir))))))
    (testing "REQ-SHP-011 a commit never validated is not put online"
      (let [dir (project ["A"])]
        (is (= 1 (:exit (promote dir))))
        (is (= ["tasks" "init"] (remote-log dir "main")))))
    (testing "REQ-SHP-011 main moved since the trial: the site is to be tried again"
      (let [dir (project ["A"])]
        (ship dir path green "-m" "Concert")
        (th/git dir "switch" "-q" "-c" "other" "origin/main")
        (th/git dir "commit" "-q" "--allow-empty" "-m" "other")
        (th/git dir "push" "-q" "origin" "other:main")
        (th/git dir "switch" "-q" "main")
        (let [{:keys [exit printed]} (promote dir)]
          (is (= 1 exit))
          (is (th/printed? printed :errorln "bb claude-ship"))
          (is (= ["other" "tasks" "init"] (remote-log dir "main"))))))))

(deftest secret-test
  (testing
    "REQ-SHP-009 REQ-NFR-007 a secret in the commits stops the delivery before any push, and is not printed"
    (doseq [kind [:library :tool]
            :let [dir (project ["A"])
                  token (str "ghp_" (str/join (repeat 36 "a")))]]
      (spit (str (fs/path dir "conf.edn")) (pr-str {:token token}))
      (th/git dir "add" "-A")
      (th/git dir "commit" "-q" "-m" "conf")
      (let [{:keys [exit printed]} (ship dir {:kind kind} green "-m" "A")]
        (is (= 1 exit))
        (is (th/printed? printed :errorln "GitHub token in conf.edn"))
        (is (not (str/includes? (pr-str @printed) token)))
        (is (= ["tasks" "init"] (remote-log dir "main")))
        (is (= #{"main" "la"} (remote-branches dir)))))))

(deftest refused-push-test
  (testing "REQ-SHP-010 a push refused while the branch did not move ends at once, with the answer"
    (let [dir (project ["A"])
          hook (str (fs/path (th/remote-of dir) "hooks" "update"))]
      (fs/create-dirs (fs/parent hook))
      (spit
       hook
       "#!/bin/sh\n[ \"$1\" != refs/heads/main ] || { echo 'not allowed here' >&2; exit 1; }\n")
      (fs/set-posix-file-permissions hook "rwxr-xr-x")
      (let [{:keys [exit printed]} (ship dir {:kind :tool} green "-m" "A")]
        (is (= 1 exit))
        (is (th/printed? printed :errorln "not allowed here"))
        (is (not (th/printed? printed :normalln "moved meanwhile")))
        (is (contains? (remote-branches dir) "ship/a"))))))
