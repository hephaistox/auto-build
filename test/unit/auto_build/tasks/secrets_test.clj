(ns auto-build.tasks.secrets-test
  "The false secrets are put together here: written as they are, they would stop the delivery of this very file."
  (:require
   [auto-build.tasks.secrets :as sut]
   [clojure.string           :as str]
   [clojure.test             :refer [deftest is testing]]))

(defn- chars-of [n] (str/join (repeat n "a")))

(deftest kinds-in-test
  (testing "REQ-SHP-009 what has the form of a secret is recognized"
    (doseq [[kind line] {"private key" (str "-----BEGIN OPENSSH " "PRIVATE KEY-----")
                         "GitHub token" (str "github_pat_" (chars-of 82))
                         "Clojars token" (str "p = CLOJARS_" (chars-of 60))
                         "AWS key" (str "AKIA" (str/join (repeat 16 "A")))
                         "Brevo key" (str "\"xkeysib-" (chars-of 64) "-b\"")
                         "password in an address" (str "postgres://u:" "s3cretpw@db.host.fr/x")}]
      (is (= [kind] (sut/kinds-in line)))))
  (testing "REQ-SHP-009 what only names one is none"
    (doseq [line ["ghp_short"
                  "TOKEN=${{ secrets.TOKEN }}"
                  "postgres://$USER:$PASSWORD@host/db"
                  "https://example.fr/a:b@c"
                  (str "postgres://u:" "password@localhost/x")
                  "git@github.com:hephaistox/auto-build.git"
                  (str "AKIA" (str/join (repeat 16 "A")) " ; not-a-secret")]]
      (is (empty? (sut/kinds-in line)) line))))

(deftest in-diff-test
  (testing "REQ-SHP-009 only the lines added count, each told with its file"
    (let [token (str "ghp_" (chars-of 36))]
      (is (= [{:file "b.txt"
               :kind "GitHub token"}]
             (sut/in-diff (str/join "\n"
                                    ["diff --git a/a.txt b/a.txt"
                                     "--- a/a.txt"
                                     "+++ b/a.txt"
                                     "@@ -1 +1 @@"
                                     (str "-" token)
                                     "+clean"
                                     "diff --git a/b.txt b/b.txt"
                                     "--- /dev/null"
                                     "+++ b/b.txt"
                                     "@@ -0,0 +1 @@"
                                     (str "+" token)]))))
      (is (empty? (sut/in-diff ""))))))
