(ns auto-build.echo.headers-test
  (:require
   [auto-build.echo              :as build-echo]
   [auto-build.echo.headers      :as sut]
   [auto-build.os.colorized-text :as build-text]
   [clojure.string               :as str]
   [clojure.test                 :refer [deftest is]]))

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
