(ns auto-build.project.shadow-watch-test
  (:require
   [auto-build.project.shadow :as build-shadow]
   [clojure.test              :refer [deftest is]]))

(deftest watch-cmd-test
  (is (= ["npx" "shadow-cljs" "watch" "app"] (build-shadow/watch-cmd ["app"])))
  (is (= ["npx" "shadow-cljs" "watch" "app" "test"] (build-shadow/watch-cmd ["app" "test"]))))
