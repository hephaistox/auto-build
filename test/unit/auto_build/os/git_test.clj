(ns auto-build.os.git-test
  (:require
   [auto-build.os.git       :as sut]
   [auto-build.test-helpers :as th]
   [babashka.fs             :as fs]
   [clojure.string          :as str]
   [clojure.test            :refer [deftest is testing]]))

(deftest git-test
  (let [dir (th/git-repo false)]
    (testing "An argument reaches git as it is, and what git prints comes back"
      (is (some? (sut/out dir "commit" "-q" "--allow-empty" "-m" "l'essai\n\n\"a\"  b")))
      (is (= "l'essai\n\n\"a\"  b" (str/trim (sut/out dir "log" "-1" "--format=%B"))))
      (is (= ["l'essai" "\"a\"  b"] (sut/out-lines dir "log" "-1" "--format=%B")))
      (is (= ["l'essai, x"] (sut/lines ["log" "-1" "--format=%s, x"] dir))))
    (testing "A failure is told by nil, not thrown"
      (is (nil? (sut/out dir "no-such-command")))
      (is (nil? (sut/out-lines dir "no-such-command")))
      (is (nil? (sut/lines ["no-such-command"] dir))))))

(deftest one-place-test
  (testing "The command of a program is written in its own namespace only, socle:REQ-BIB-001"
    (doseq [program ["git" "curl" "clever"]]
      (is (= [(str "src/auto_build/os/" program ".clj")]
             (->> (fs/glob "src" "**.clj")
                  (map str)
                  (filter #(str/includes? (slurp %) (str "\"" program "\"")))))
          program))))
