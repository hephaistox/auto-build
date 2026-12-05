(ns auto-build.project.shadow-test
  (:require
   [auto-build.echo           :refer [level1-header]]
   [auto-build.os.file        :as build-file]
   [auto-build.project.shadow :as sut]
   [clojure.test              :refer [deftest is]]))

(deftest write-edn-test
  (let [dir (build-file/create-temp-dir "shadow-test")
        content {:builds {:app {:target :browser}}}]
    (is (= :success (:status (sut/write-edn level1-header dir content))))
    (is (= content (:edn (sut/read level1-header dir))) "shadow-cljs.edn is written in `app-dir`")))
