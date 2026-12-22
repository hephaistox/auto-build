(ns auto-build.echo.headers-test
  (:require
   [auto-build.echo              :as build-echo]
   [auto-build.echo.headers      :as sut]
   [auto-build.os.colorized-text :as build-text]
   [clojure.string               :as str]
   [clojure.test                 :refer [deftest is testing]]))

(deftest h1-valid-test
  (is (str/ends-with? (with-out-str (sut/h1-valid "done")) build-text/font-default)
      "The default color is back after a valid title"))

(deftest h1-error-test
  (let [out (with-out-str (sut/h1-error "failed"))]
    (is (str/ends-with? out build-text/font-default))
    (is (not (str/ends-with? out (str build-text/font-default build-text/font-default)))
        "The default color is set once")))

(deftest level1-header-test
  (is (= sut/h3 (:subsubtitle build-echo/level1-header)) "Third level titles are available"))

(defn- plain "`out` without its colors." [out] (str/replace out #"\u001b\[[0-9;]*m" ""))

(defn- text-column
  "Column of `text` in the line of `out` containing it."
  [out text]
  (let [line (first (filter #(str/includes? % text) (str/split-lines (plain out))))]
    (str/index-of line text)))

(deftest titles-test
  (let [out (with-out-str (sut/h1 "Task") (sut/h2 "Step") (sut/normalln "message"))]
    (testing
      "REQ-SOR-001 Tasks at level 1, steps at level 2, each level one space to the right with `*`"
      (is (str/includes? (plain out) "* Task\n"))
      (is (str/includes? (plain out) "\n * Step\n")))
    (testing "REQ-SOR-003 A message is indented two spaces more than the last title"
      (is (= (+ 2 (text-column out "Step")) (text-column out "message")))))
  (testing "REQ-SOR-002 A successful task ends in green with `>`, a failed one in red with `!`"
    (is (str/starts-with? (with-out-str (sut/h1-valid "lint is successful")) build-text/font-green))
    (is (str/includes? (plain (with-out-str (sut/h1-valid "lint is successful")))
                       "> lint is successful"))
    (is (str/starts-with? (with-out-str (sut/h1-error "lint has failed")) build-text/font-red))
    (is (str/includes? (plain (with-out-str (sut/h1-error "lint has failed")))
                       "! lint has failed")))
  (testing "REQ-SOR-004 Error messages are red"
    (is (str/starts-with? (with-out-str (sut/errorln "wrong")) build-text/font-red)))
  (testing "REQ-SOR-005 Paths, aliases, branches, tags and commands are between backquotes"
    (is (= "`docs/codox`" ((:uri-str build-echo/level1-header) "docs/codox")))))
