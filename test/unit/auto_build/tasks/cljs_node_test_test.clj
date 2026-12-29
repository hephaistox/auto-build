(ns auto-build.tasks.cljs-node-test-test
  (:require
   [auto-build.tasks.cljs-node-test :as sut]
   [clojure.test                    :refer [deftest is]]))

(deftest release-cmd-test
  (is (= ["npx" "shadow-cljs" "release" "ltest" "--config-merge" "'{:autorun false}'"]
         (sut/release-cmd ["ltest"]))
      "Tests are not autorun: shadow-cljs would exit with 0 even if they fail")
  (is (= ["npx" "shadow-cljs" "release" "ltest" "prop-test" "--config-merge" "'{:autorun false}'"]
         (sut/release-cmd ["ltest" "prop-test"]))
      "Several builds: one argument each"))

(deftest run-cmd-test
  (is (= ["node" "tmp/ltest.js"]
         (sut/run-cmd {:output-to "tmp/ltest.js"
                       :target :node-test}))))
