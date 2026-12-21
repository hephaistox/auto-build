(ns auto-build.tasks.bb-test
  "Runs the tests of a project under babashka, the platform its tasks run on, in the process of the task: the test
  directories are added to the classpath, each `*_test.clj` namespace is loaded and its tests run."
  (:require
   [auto-build.os.exit-codes :as build-exit-codes]
   [babashka.fs              :as fs]
   [clojure.string           :as str]
   [clojure.test             :as t]))

(defn test-namespaces
  "The namespaces of the `*_test.clj` files under `dir`, sorted."
  [dir]
  (->> (fs/glob dir "**_test.clj")
       (map #(-> (str (fs/relativize dir %))
                 (str/replace #"\.clj$" "")
                 (str/replace fs/file-separator ".")
                 (str/replace "_" "-")
                 symbol))
       sort))

(defn bb-test
  "Runs under babashka the tests of the `*_test.clj` files in `test-dirs`, with `resource-dirs` on the classpath, all
  relative to `app-dir`. Returns an exit code: 0 when every test passes."
  [{:keys [title errorln normalln uri-str]} app-dir test-dirs resource-dirs]
  (title "Tests under babashka")
  (let [add-classpath (requiring-resolve 'babashka.classpath/add-classpath)
        dirs (->> (concat test-dirs resource-dirs)
                  (map #(str (fs/path app-dir %)))
                  (filter fs/exists?))
        nss (mapcat #(test-namespaces (fs/path app-dir %)) test-dirs)]
    (add-classpath (str/join fs/path-separator dirs))
    (normalln "Tests of" (str/join ", " (map uri-str test-dirs)))
    (let [{:keys [test pass fail error]} (do (run! require nss) (apply t/run-tests nss))]
      (if (zero? (+ fail error))
        (do (normalln test "tests," pass "assertions passed") build-exit-codes/ok)
        (do (errorln fail "failure(s) and" error "error(s) under babashka")
            build-exit-codes/general-errors)))))
