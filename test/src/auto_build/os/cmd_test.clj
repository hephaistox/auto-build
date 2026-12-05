(ns auto-build.os.cmd-test
  (:require
   [auto-build.os.cmd        :as sut]
   [auto-build.os.exit-codes :as exit-codes]
   [auto-build.os.exiting    :as exiting]
   [auto-build.test-helpers  :as th]
   [babashka.fs              :as fs]
   [babashka.process]
   [clojure.string           :as str]
   [clojure.test             :refer [deftest is testing]]))

(deftest kill-test
  (testing "REQ-CMD-009 A running process is killed with its whole tree"
    (let [process (sut/muted-non-blocking ["sleep" "30"] ".")
          out (atom [])
          killed (sut/kill process #(swap! out conj %))]
      (is (:killed? killed))
      (is (= ["process `sleep 30` is killed"] @out))
      (Thread/sleep 200)
      (is (not (sut/still-running? killed)))))
  (testing "A finished process is returned as is"
    (let [process (sut/muted ["true"] ".")] (is (= process (sut/kill process nil))))))

(deftest analyze-res-test
  (let [res (sut/analyze-res {:status :success}
                             {:normalln println
                              :errorln println}
                             "."
                             nil
                             ["echo" "main"]
                             nil
                             "Wrong branch"
                             :git-branch
                             (fn [{:keys [out-stream]}]
                               {:branch-name (first out-stream)
                                :status :success}))]
    (is (= :success (:status res)))
    (is (= "main" (get-in res [:git-branch :branch-name])) "What the analysis adds is kept")))

(deftest quote-arg-test
  (doseq [s ["Version 1.0" "l'aide \"citée\"" "a\\b \"c\"" "" "$HOME `x` ; y" "tab\tx"]]
    (is (= ["cmd" s] (babashka.process/tokenize (str "cmd " (sut/quote-arg s)))) s)))

(deftest steps-test
  (let [printed (atom [])
        printers (th/recording-printers printed)
        res (-> {:status :success}
                (sut/execute-if-success printers
                                        "."
                                        nil
                                        ["false"]
                                        "Failing step"
                                        "The step has failed"
                                        :fail)
                (sut/execute-if-success printers "." nil ["true"] "Next step" "Next error" :next)
                (sut/analyze-if-success printers
                                        "."
                                        nil
                                        ["true"]
                                        "Analysis" "Analysis error"
                                        :analysis nil)
                (sut/execute-whateverstatus printers
                                            "."
                                            nil
                                            ["echo" "back"]
                                            "Way back"
                                            "Back error"
                                            :back))]
    (testing "REQ-CMD-001 After a failing step, each next step is skipped"
      (is (= :skipped (:next res)))
      (is (= :skipped (:analysis res)))
      (is (th/printed? printed :subtitle "Skip: Next step"))
      (is (th/printed? printed :subtitle "Skip: Analysis")))
    (testing "REQ-CMD-002 An unconditional step is run even after a failure"
      (is (= :success (get-in res [:back :status])))
      (is (= :cmd-failed (:status res)) "The previous failure is kept"))
    (testing "REQ-CMD-003 A failing command prints the step error and the command"
      (is (th/printed? printed :errorln "The step has failed"))
      (is (th/printed? printed :errorln "Error during execution of `false`")))))

(deftest output-test
  (testing "REQ-CMD-004 Not verbose, the output is printed only on failure, its last 100 lines"
    (let [printed (atom [])
          printers (th/recording-printers printed)]
      (sut/execute-whateverstatus {} printers "." nil ["echo" "hidden"] "Ok" "Error" :ok)
      (is (empty? (th/printed-by printed :normalln)) "Nothing printed on success")
      (let [res (sut/execute-whateverstatus {}
                                            printers
                                            "."
                                            nil
                                            ["bash" "-c" "'seq 1 150; exit 1'"]
                                            "Failing"
                                            "Error"
                                            :failing)]
        (is (= (map str (range 51 151)) (th/printed-by printed :normalln)))
        (testing "REQ-NFR-004 At most 100 lines of each stream of a step are kept"
          (is (= 100 (count (get-in res [:failing :out-stream]))))))))
  (testing
    "REQ-CMD-005 Verbose, the command is printed before it runs, then each line of its output"
    (let [printed (atom [])
          printers (th/recording-printers printed)]
      (sut/execute-whateverstatus {} printers "." 1 ["seq" "1" "2"] "Verbose" "Error" :verbose)
      (is (str/starts-with? (first (th/printed-by printed :normalln)) "Execute"))
      (is (= ["1" "2"] (rest (th/printed-by printed :normalln))))))
  (testing
    "REQ-NFR-004 At most 1000 lines of each stream of a command whose result is read are kept"
    (is (= 1000 (count (:out-stream (sut/as-string ["seq" "1" "1500"] "."))))))
  (testing "REQ-NFR-004 The lines kept are the last ones"
    (is (= "1500" (last (:out-stream (sut/as-string ["seq" "1" "1500"] ".")))))))

(deftest process-test
  (testing
    "REQ-CMD-006 A command that can't start prints the command and its directory, the step fails"
    (let [printed (atom [])
          printers (th/recording-printers printed)
          res (sut/execute-whateverstatus {}
                                          printers
                                          "/non-existing-dir"
                                          nil
                                          ["ls"]
                                          "Ls"
                                          "Ls error"
                                          :ls)]
      (is (= :cmd-failed (:status res)))
      (is (th/printed? printed :errorln "/non-existing-dir"))
      (is (th/printed? printed :errorln "ls"))))
  (testing "REQ-CMD-007 An empty command starts no process and is not successful"
    (let [process (sut/muted [] ".")]
      (is (nil? (:bb-proc process)))
      (is (not= :success (:status process)))))
  (testing "REQ-CMD-008 A command without directory is run in the current directory"
    (is (= [(str (fs/canonicalize "."))]
           (map #(str (fs/canonicalize %)) (:out-stream (sut/as-string ["pwd"] "")))))))

(deftest execute-whateverstatus-test
  (let [printers (th/recording-printers (atom []))]
    (is (= :success (:status (sut/execute-whateverstatus {} printers "." nil ["true"] "s" "e" :k))))
    (is (= :cmd-failed
           (:status
            (sut/execute-whateverstatus {:status :success} printers "." nil ["false"] "s" "e" :k))))
    (is (= :wrong-branch
           (:status (sut/execute-whateverstatus {:status :wrong-branch}
                                                printers
                                                "."
                                                nil
                                                ["true"]
                                                "s"
                                                "e"
                                                :k))))))

(deftest status-to-exit-code-test
  (let [printed (atom [])
        printers (th/recording-printers printed)]
    (testing
      "REQ-CLI-010 A task with all its steps successful ends with 0 and `<task> is successful`"
      (is (= 0 (sut/status-to-exit-code {:status :success} printers "lint")))
      (is (th/printed? printed :title-valid "lint is successful")))
    (testing "REQ-CLI-010 A task with a failing step ends with 1 and `<task> has failed`"
      (is (= 1 (sut/status-to-exit-code {:status :cmd-failed} printers "lint")))
      (is (th/printed? printed :title-error "lint has failed")))))

(deftest exit-codes-test
  (testing "REQ-CLI-011 The exit codes table"
    (is (= [0 1 2 3 126 127 128 129 130 131 132 255]
           [exit-codes/ok
            exit-codes/general-errors
            exit-codes/misuse
            exit-codes/invalid-state
            exit-codes/cannot-execute
            exit-codes/command-not-found
            exit-codes/invalid-argument
            exit-codes/unexpected-exception
            exit-codes/script-terminated
            exit-codes/intentional
            exit-codes/rules-broken
            exit-codes/exist-status-out-of-range]))))

(deftest exiting-test
  (testing
    "REQ-CLI-013 A project replaces the process exit, to chain tasks until the first non zero code"
    (let [codes (atom [])]
      (binding [exiting/exit (fn [code & _] (swap! codes conj code) (when-not (zero? code) code))]
        (is (= 2 (or (exiting/exit 0) (exiting/exit 2) (exiting/exit 1)))))
      (is (= [0 2] @codes)))))
