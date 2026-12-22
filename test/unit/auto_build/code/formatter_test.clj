(ns auto-build.code.formatter-test
  (:require
   [auto-build.code.formatter :as sut]
   [auto-build.os.file        :as build-file]
   [clojure.java.io           :as io]
   [clojure.test              :refer [deftest is testing]]))

(deftest format-file-cmd-test
  (is (->> (io/resource "to_be_formated.edn")
           (sut/format-file-cmd)
           last
           string?)
      "Is an url translated to string?"))

(defn- zprintrc
  "A zprint configuration file with `content` in a temporary directory, or its path only when `content` is `nil`."
  [content]
  (let [filepath (str (build-file/create-temp-dir "zprintrc") ".zprintrc")]
    (when content (spit filepath content))
    filepath))

(def printers
  {:normalln println
   :errorln println})

(deftest formatter-setup-test
  (testing "Returned values"
    (is (= {:status :success
            :zprintrc {:edn {:search-config? true}
                       :status :success}}
           (-> (sut/formatter-setup printers (zprintrc "{:search-config? true}"))
               (update :zprintrc select-keys [:edn :status])))
        "Valid configuration file")
    (is (= {:status :fail
            :zprintrc {:edn {}
                       :status :success}}
           (-> (sut/formatter-setup nil (zprintrc "{}"))
               (update :zprintrc select-keys [:edn :status])))
        "Configuration file without `:search-config?`")
    (is (= :fail (:status (sut/formatter-setup nil (zprintrc nil)))) "Missing configuration file"))
  (testing "REQ-QUA-002 REQ-QUA-003 What is printed"
    (is (= "" (with-out-str (sut/formatter-setup nil (zprintrc nil)))) "Nothing without printers")
    (let [filepath (zprintrc nil)]
      (is (= (str "zprint configuration is missing: " filepath "\n")
             (with-out-str (sut/formatter-setup printers filepath)))
          "For a missing file"))
    (is
     (=
      "zprint local configuration is wrong. Please add `:search-config? true` in your `~/.zprintc`\n"
      (with-out-str (sut/formatter-setup printers (zprintrc "{}"))))
     "For a wrong configuration")))

(deftest format-file-test
  (testing "Returned data"
    (is (= {:dir "."
            :cmd-str true
            :err-stream []
            :bb-proc true
            :out-stream []
            :status :success
            :adir true
            :config-file {:status :success
                          :zprintrc true}}
           (-> (sut/format-file nil "." (io/resource "to_be_formated.edn"))
               (update :cmd-str string?)
               (update :bb-proc some?)
               (update :adir string?)
               (update-in [:config-file :zprintrc] map?)
               (dissoc :cmd)))
        "Format an existing file")
    (is (= {:status :empty-cmd
            :config-file {:status :success}}
           (-> (sut/format-file nil "." (io/resource "non-existing-file"))
               (update :config-file select-keys [:status])))
        "Format a non existing file"))
  (testing "What is printed"
    (is (= ""
           (->> "to_be_formated.edn"
                io/resource
                (sut/format-file {:normalln println
                                  :errorln println}
                                 ".")
                with-out-str))
        "A successful file")))
