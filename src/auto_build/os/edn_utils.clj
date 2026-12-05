(ns auto-build.os.edn-utils
  "Read an edn file."
  (:require
   [auto-build.code.formatter :as build-formatter]
   [auto-build.os.edn-utils.impl.reader]
   [auto-build.os.file        :as build-file]
   [clojure.string            :as str]))

(defn read-edn
  "Read `edn-filename` and returns a map with:
  * `:filepath` as given as a parameter
  * `:afilepath` file with absolute path
  * `:status` is `:success` or `:fail`
  * `:raw-content` if file can be read.
  * `:exception` if something wrong happened.
  * `:edn` if the text to edn translation is successful.

  That functions print on the cli:
  * nothing if successful or if printers are nil
  * an error message and the message of the exception if the file can't be read."
  [printers edn-filename]
  (auto-build.os.edn-utils.impl.reader/read-edn printers edn-filename))

(defn write-edn
  "Writes `content` in the edn file `edn-filepath`, then formats it with zprint.

  Params:
  * `edn-filepath` Filepath
  * `printers` Printers telling the file is updated, or why it could not be written
  * `content` What is written: a string, or data printed as edn, without namespaced map syntax. The file ends
  with a newline.

  Returns a map with:
  * `:edn-filepath` as given as a parameter
  * `:status` `:success`, or the status of the failing writing or formatting
  * `:filedesc` the writing, as returned by `auto-build.os.file/write-file` (with `:exception` when it fails)
  * `:formatting` the formatting, as returned by `auto-build.code.formatter/format-file`, when the file is written"
  [edn-filepath printers content]
  (let [text
        (if (string? content) content (binding [*print-namespace-maps* false] (pr-str content)))
        filedesc (build-file/write-file edn-filepath
                                        printers
                                        (cond-> text
                                          (not (str/ends-with? text "\n")) (str "\n")))
        {:keys [status]} filedesc]
    (merge {:edn-filepath edn-filepath
            :status status
            :filedesc filedesc}
           (when (= :success status)
             (let [formatting-res (build-formatter/format-file printers "." edn-filepath)
                   {formatting-status :status} formatting-res]
               {:status formatting-status
                :formatting formatting-res
                :filedesc filedesc})))))
