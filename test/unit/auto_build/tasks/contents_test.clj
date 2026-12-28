(ns auto-build.tasks.contents-test
  (:require
   [auto-build.tasks.contents :as sut]
   [auto-build.test-helpers   :as th]
   [babashka.fs               :as fs]
   [clojure.test              :refer [deftest is testing]]))

(deftest cites-test
  (testing "REQ-MNT-036 a file is cited by its whole path"
    (is (sut/cites? "<img src=\"images/a.png\">" "images/a.png"))
    (is (sut/cites? "https://site.fr/images/a.png?v=1" "images/a.png"))
    (is (not (sut/cites? "old-images/a.png" "images/a.png")))
    (is (not (sut/cites? "images/a.png.webp" "images/a.png")))))

(deftest refused-test
  (testing "REQ-MNT-036 a file is used from the root or from the file citing it"
    (is (= []
           (sut/refused ["index.html" "css/a.css" "fonts/b.woff2" "css/c.png"]
                        {"index.html" "href=/css/a.css"
                         "css/a.css" "url(../fonts/b.woff2) url(c.png)"}
                        nil))))
  (testing "REQ-MNT-036 a file citing only itself is not used"
    (is (= [[:unused "a.js"]] (sut/refused ["a.js"] {"a.js" "// a.js"} nil))))
  (testing "REQ-MNT-036 a development file is refused, even cited"
    (is (= [[:development "notes.md"]]
           (sut/refused ["index.html" "notes.md"] {"index.html" "notes.md"} nil))))
  (testing "REQ-MNT-036 a file the project delivers without citing it passes"
    (is (= [] (sut/refused ["fonts/OFL.txt"] {} ["fonts/OFL.txt"])))
    (is (= [[:unused "voices.mp3"]] (sut/refused ["voice/a.mp3" "voices.mp3"] {} ["voice/"])))))

(deftest contents-test
  (let [dir (th/temp-dir)
        printed (atom [])
        write (fn [file text]
                (let [f (fs/path dir "site" file)]
                  (fs/create-dirs (fs/parent f))
                  (spit (str f) text)))
        run #(sut/contents (th/recording-printers printed) dir {:dir "site"})]
    (testing "REQ-MNT-036 an absent copy fails" (is (= 1 (run))))
    (write "index.html" "<img src=\"images/a.png\">")
    (write "images/a.png" "x")
    (testing "REQ-MNT-036 every file used, it passes" (is (= 0 (run))))
    (write "images/b.png" "x")
    (testing "REQ-MNT-036 an unused file fails, named"
      (is (= 1 (run)))
      (is (th/printed? printed :errorln "b.png")))
    (testing "REQ-MNT-036 a file the code of the project cites is used"
      (fs/create-dirs (fs/path dir "src"))
      (spit (str (fs/path dir "src" "page.clj")) "[:img {:src \"/images/b.png\"}]")
      (is (= 0
             (sut/contents (th/recording-printers printed)
                           dir
                           {:dir "site"
                            :cited-in ["src"]}))))))
