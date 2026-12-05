(ns auto-build.tasks.frontend-test
  (:require
   [auto-build.tasks.frontend :as sut]
   [clojure.test              :refer [deftest is]]))

(deftest watch-cljs-cmd-test
  (is (= ["npx" "shadow-cljs" "watch" "app"] (sut/watch-cljs-cmd "app"))))
