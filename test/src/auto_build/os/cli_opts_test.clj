(ns auto-build.os.cli-opts-test
  (:require
   [auto-build.os.cli-opts :as sut]
   [clojure.string         :as str]
   [clojure.test           :refer [deftest is testing]]))

(def task {:name "lint"})

(def options (concat sut/help-options sut/verbose-options))

(defn- enter
  "Enters `task` with the command line `args`, returns `[exit-code output]`."
  [args]
  (let [res (atom nil)
        out (with-out-str (reset! res (sut/enter (sut/parse-cli-args args options) task)))]
    [@res out]))

(deftest usage-test
  (is (= {:options {}
          :arguments []
          :summary "  -h, --help  Print usage."
          :errors nil}
         (sut/parse-cli-args [] sut/help-options))
      "Only one defaulted option is ok.")
  (is (= {:options {:help true}
          :arguments []
          :summary "  -h, --help  Print usage."
          :errors nil}
         (sut/parse-cli-args ["-h"] sut/help-options)))
  (is (= {:options {}
          :arguments []
          :summary "  -h, --help  Print usage."
          :errors ["Unknown option: \"-e\""]}
         (sut/parse-cli-args ["-e"] sut/help-options))
      "An unknown option is detected."))

(deftest enter-test
  (testing "REQ-CLI-001 The help prints the usage and stops the task with 0"
    (doseq [opt ["-h" "--help"]]
      (let [[exit-code out] (enter [opt])]
        (is (= 0 exit-code))
        (is (str/includes? out "Usage: bb lint [options]"))
        (is (str/includes? out "--verbose")))))
  (testing "REQ-CLI-002 An unknown option prints the error and the usage, and stops the task with 2"
    (let [[exit-code out] (enter ["--unknown"])]
      (is (= 2 exit-code))
      (is (str/includes? out "Unknown option: \"--unknown\""))
      (is (str/includes? out "Usage: bb lint [options]"))))
  (testing "REQ-CLI-003 An argument to a task taking none stops the task with 2"
    (let [[exit-code out] (enter ["foo"])]
      (is (= 2 exit-code))
      (is (str/includes? out "No arguments are required"))
      (is (str/includes? out "foo"))))
  (testing "Without option, the task is run" (is (= [nil ""] (enter [])))))

(deftest launcher-test
  (testing "REQ-CLI-001 The usage shows how the task is launched"
    (let [usage (fn [task] (with-out-str (sut/enter (sut/parse-cli-args ["-h"] options) task)))]
      (is (str/includes? (usage {:name "-m my.batch"
                                 :launcher "clojure -M"})
                         "Usage: clojure -M -m my.batch [options]"))
      (is (str/includes? (usage {:name "my-batch"
                                 :launcher nil})
                         "Usage: my-batch [options]")
          "No launcher outside bb")
      (is (str/includes? (usage {:name "lint"}) "Usage: bb lint [options]") "bb by default"))))

(deftest verbose-test
  (testing "REQ-CLI-004 Each -v or --verbose adds a level"
    (is (nil? (get-in (sut/parse-cli-args [] options) [:options :verbose])))
    (is (= 1 (get-in (sut/parse-cli-args ["--verbose"] options) [:options :verbose])))
    (is (= 3 (get-in (sut/parse-cli-args ["-v" "-v" "--verbose"] options) [:options :verbose]))))
  (testing "REQ-CLI-005 From level 2, the parsed options are printed and the task is run"
    (let [[exit-code out] (enter ["-vv"])]
      (is (nil? exit-code))
      (is (str/includes? out "Options are:")))
    (is (= [nil ""] (enter ["-v"])) "Not at level 1")))

(defn- list-opts
  [args arg-list defined-args]
  (sut/parse-argument-list (sut/parse-cli-args args options) arg-list defined-args))

(deftest parse-argument-list-test
  (testing
    "REQ-CLI-006 The arguments kept are asked, proposed by the task and defined by the project"
    (is (= #{"test-unit"}
           (:valid-args
            (list-opts ["test-unit" "test-bb" "foo"] ["test-unit" "test-bb"] ["test-unit"])))))
  (testing "REQ-CLI-007 No argument, or `all`, asks for all the proposed arguments"
    (is (= #{"a" "b"} (:valid-args (list-opts [] ["a" "b"] ["a" "b" "c"]))))
    (is (= #{"a" "b"} (:valid-args (list-opts ["all"] ["a" "b"] ["a" "b" "c"]))))))

(defn- enter-list
  "Enters `task` taking a list of arguments, returns `[exit-code output]`."
  [args arg-list defined-args]
  (let [res (atom nil)
        out (with-out-str (reset! res (sut/enter-args-in-a-list
                                       (list-opts args arg-list defined-args)
                                       task
                                       "TEST-ALIASES"
                                       arg-list)))]
    [@res out]))

(deftest enter-args-in-a-list-test
  (testing "REQ-CLI-008 The skipped arguments are named, and the task goes on with the others"
    (let [[exit-code out] (enter-list ["a" "foo"] ["a" "b"] ["a"])]
      (is (nil? exit-code))
      (is (str/includes? out "not part of the list:  foo"))
      (is (str/includes? out "not defined:  b"))))
  (testing
    "REQ-CLI-009 Without any argument kept, the usage lists the possible ones and the task stops with 2"
    (let [[exit-code out] (enter-list ["foo"] ["a" "b"] ["a" "b"])]
      (is (= 2 exit-code))
      (is (str/includes? out "A valid argument is mandatory"))
      (is (str/includes? out "TEST-ALIASES should be [a|b]"))))
  (testing "REQ-CLI-001 The help of a task taking a list of arguments stops it with 0"
    (is (= 0 (first (enter-list ["-h"] ["a"] ["a"]))))))

(deftest current-task-test
  (is (seq (str (:name (sut/current-task)))) "A name, in a bb task (a symbol) or outside one"))
