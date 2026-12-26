(ns auto-build.tasks.resources-test
  (:require
   [auto-build.tasks.repo-state :as repo-state]
   [auto-build.tasks.resources  :as sut]
   [auto-build.test-helpers     :as th]
   [babashka.fs                 :as fs]
   [clojure.test                :refer [deftest is testing]]))

(deftest listed-test
  (testing "REQ-MNT-029 a path is listed when it is written whole"
    (is (sut/listed? "| [[file:img/a.png][A]] |" "img/a.png"))
    (is (sut/listed? "voir ./img/a.png." "img/a.png"))
    (is (not (sut/listed? "docs/img/a.png" "img/a.png")))
    (is (not (sut/listed? "img/a.png.bak" "img/a.png")))
    (is (not (sut/listed? "a.png" "img/a.png")))))

(deftest missing-test
  (testing "REQ-MNT-029 only the media of the directories delivered are looked at"
    (is (= ["public/b.WOFF2"]
           (sut/missing
            ["public/a.png" "public/b.WOFF2" "public/c.css" "test/d.png" "publicity/e.png"]
            ["public"]
            "public/a.png")))))

(deftest resources-test
  (let [dir (th/temp-dir)
        printed (atom [])
        run #(with-redefs [repo-state/out-lines (constantly ["README.org" "duck.png"])]
               (sut/resources (th/recording-printers printed) dir))]
    (spit (str (fs/path dir "README.org")) "* Images\n")
    (spit (str (fs/path dir "duck.png")) "x")
    (testing "REQ-MNT-029 a resource not listed fails, named"
      (is (= 1 (run)))
      (is (th/printed? printed :errorln "duck.png")))
    (testing "REQ-MNT-029 listed, it passes"
      (spit (str (fs/path dir "README.org")) "[[file:duck.png]]")
      (is (= 0 (run))))
    (testing "REQ-MNT-029 a missing list fails"
      (is (= 1
             (sut/resources (th/recording-printers printed)
                            dir
                            {:lists ["ASSETS.md"]
                             :dirs ["none"]}))))))
