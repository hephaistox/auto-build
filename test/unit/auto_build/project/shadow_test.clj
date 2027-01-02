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

(deftest tagged-test
  (let [dir (build-file/create-temp-dir "shadow-test")]
    (spit
     (str dir "/shadow-cljs.edn")
     "{:builds {:t {:target :node-test}} :dev-http {#shadow/env [\"PORT\" :as :int :default 3003] [\"public\"]}}")
    (is (= {"t" {:target :node-test}} (sut/builds-of-target level1-header dir :node-test))
        "REQ-QUA-007: what shadow-cljs alone resolves does not prevent from reading the builds")))
