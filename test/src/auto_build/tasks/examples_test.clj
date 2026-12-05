(ns auto-build.tasks.examples-test
  (:require
   [auto-build.tasks.examples :as sut]
   [auto-build.test-helpers   :as th]
   [babashka.fs]
   [clojure.test              :refer [deftest is testing]]))

(deftest parse-blocks-test
  (testing "A block followed by a #+RESULTS: keeps the `: `-stripped expected lines"
    (is (= [{:code "(println :a)\n(println :b)"
             :expected ["first" "second"]}]
           (sut/parse-blocks (str "#+begin_src clojure\n" "(println :a)\n"
                                  "(println :b)\n" "#+end_src\n"
                                  "\n" "#+RESULTS:\n"
                                  ": first\n" ": second\n")))))
  (testing "A block with no #+RESULTS: has an empty :expected"
    (is (= [{:code "(println :a)"
             :expected []}]
           (sut/parse-blocks "#+begin_src clojure\n(println :a)\n#+end_src\n"))))
  (testing "Several blocks are returned in order, non-clojure src ignored"
    (is (= [{:code "(println 1)"
             :expected ["1"]}
            {:code "(println 2)"
             :expected []}]
           (sut/parse-blocks (str
                              "some prose\n" "#+begin_src bash\necho skip\n#+end_src\n"
                              "#+begin_src clojure\n(println 1)\n#+end_src\n" "#+RESULTS:\n: 1\n"
                              "more prose\n" "#+begin_src clojure\n(println 2)\n#+end_src\n"))))))

(deftest chunks-of-test
  (is (= [["a" "b"] ["c"] []]
         (sut/chunks-of (str "a\nb\n" "__AUTO-BUILD-EXAMPLE-BLOCK__\n"
                             "c\n" "__AUTO-BUILD-EXAMPLE-BLOCK__")))
      "Splits stdout into one chunk per block on the delimiter"))

(deftest trim-blank-test
  (is (= ["a" "" "b"] (sut/trim-blank ["" "" "a" "" "b" "" ""]))
      "Leading/trailing blanks dropped, inner blanks kept"))

(deftest drift-test
  (testing "Empty expected means the block is not checked" (is (nil? (sut/drift [] ["anything"]))))
  (testing "Exact match returns nil" (is (nil? (sut/drift ["a" "b"] ["a" "b"]))))
  (testing "A line count mismatch reports a diff" (is (some? (sut/drift ["a"] ["a" "b"]))))
  (testing "A differing line reports a diff" (is (some? (sut/drift ["a" "b"] ["a" "X"]))))
  (testing "An expected line containing ... is a wildcard"
    (is (nil? (sut/drift ["count : ..."] ["count : 42"])))))

(defn- org-file
  "A temporary org file holding `content`."
  [content]
  (let [f (str (babashka.fs/create-temp-file {:suffix ".org"}))]
    (spit f content)
    f))

(defn- block
  [code & expected]
  (str "#+begin_src clojure\n" code
       "\n#+end_src\n" (when (seq expected)
                         (apply str "#+RESULTS:\n" (map #(str ": " % "\n") expected)))))

(defn- run-examples
  "Runs the examples of `org-files` with babashka, returns `[status printed]`."
  [org-files]
  (let [printed (atom [])]
    [(:status (sut/examples* (th/recording-printers printed) "." org-files (fn [tmp] ["bb" tmp])))
     printed]))

(deftest examples*-test
  (testing "REQ-EXM-001 The clojure blocks of each file are run in order, in one process"
    (is (= :success
           (first (run-examples [(org-file (str (block "(def x 41)")
                                                "#+begin_src bash\nexit 1\n#+end_src\n"
                                                (block "(println (inc x))" "42")))])))))
  (testing
    "REQ-EXM-002 The output is compared line by line, without trailing spaces nor blank lines around"
    (is (= :success
           (first (run-examples [(org-file (block "(println)(println \"a  \")(println)" "a"))])))))
  (testing "REQ-EXM-003 An expected line with ... accepts any line"
    (is (= :success
           (first (run-examples [(org-file (block "(println \"count :\" (rand-int 9))"
                                                  "count : ..."))])))))
  (testing "REQ-EXM-004 A block without #+RESULTS: is run without comparing its output"
    (let [marker (str (babashka.fs/path (th/temp-dir) "ran"))]
      (is (= :success
             (first (run-examples [(org-file (block
                                              (str "(spit \"" marker "\" 1)(println :x)")))]))))
      (is (babashka.fs/exists? marker))))
  (testing
    "REQ-EXM-005 An output drift prints the file, the block number and the drift, and stops on that file"
    (let [f (org-file (str (block "(println 1)" "1") (block "(println 2)" "3")))
          [status printed] (run-examples [f (org-file "no block")])]
      (is (= :fail status))
      (is (th/printed? printed :errorln (str "FAILED (output drift): " f " - block 2")))
      (is (th/printed? printed :errorln "expected"))
      (is (= 1 (count (th/printed-by printed :subtitle))) "The next file is not run")))
  (testing "REQ-EXM-005 A block throwing an exception fails its file"
    (let [f (org-file (block "(throw (ex-info \"boom\" {}))"))
          [status printed] (run-examples [f])]
      (is (= :fail status))
      (is (th/printed? printed :errorln (str "FAILED (threw): " f)))))
  (testing "REQ-EXM-006 No example file, or a file without a clojure block, fails"
    (is (= :fail (first (run-examples []))))
    (is (= :fail (first (run-examples [(org-file "* Only prose")]))))))
