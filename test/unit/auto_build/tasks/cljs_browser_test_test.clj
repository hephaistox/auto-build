(ns auto-build.tasks.cljs-browser-test-test
  (:require
   [auto-build.tasks.cljs-browser-test :as sut]
   [clojure.test                       :refer [deftest is]]))

(deftest watch-cmd-test
  (is (= ["npx" "shadow-cljs" "watch" "a" "b"] (sut/watch-cmd ["a" "b"]))
      "Several builds: one argument each"))
