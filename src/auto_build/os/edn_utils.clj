(ns auto-build.os.edn-utils
  "Read an edn file."
  (:require
   [auto-build.code.formatter :as build-formatter]
   [auto-build.os.edn-utils.impl.reader]
   [auto-build.os.file        :as build-file]
   [clojure.edn               :as edn]
   [clojure.string            :as str]
   [rewrite-clj.node          :as n]
   [rewrite-clj.parser        :as parser]))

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

(declare edit-node)

(defn- edit-children
  "The `children` of the node of the map `old`, turned into those of the map `new`: an entry that does not change keeps its
  text, one that is not in `new` goes, one that is only there is added at the end."
  [children old new]
  (loop [[child & more] children
         k nil
         edited []]
    (cond
      (nil? child) (into edited
                         (mapcat (fn [[k v]]
                                   [(n/newlines 1) (n/coerce k) (n/spaces 1) (n/coerce v)]))
                         (remove #(contains? old (key %)) new))
      (not (n/sexpr-able? child)) (recur more k (conj edited child))
      (nil? k) (recur more [(n/sexpr child)] (conj edited child))
      (contains? new (first k))
      (recur more nil (conj edited (edit-node child (get old (first k)) (get new (first k)))))
      ;; the key is the last node added that is neither a space nor a comment
      :else (recur more
                   nil
                   (let [[after before] (split-with (complement n/sexpr-able?) (rseq edited))]
                     (into (vec (reverse (rest before))) (reverse after)))))))

(defn- edit-node
  "The `node` of the value `old`, turned into the one of `new`."
  [node old new]
  (cond
    (= old new) node
    ;; `^{…} value`: the metadata stays, the value is the last child
    (#{:meta :meta*} (n/tag node))
    (let [children (vec (n/children node))]
      (n/replace-children node (conj (pop children) (edit-node (peek children) old new))))
    (and (= :map (n/tag node)) (map? old) (map? new))
    (n/replace-children node (edit-children (n/children node) old new))
    :else (n/coerce new)))

(defn edit-text
  "The edn `text`, whose content is `old`, changed to hold `new`: only what differs is written again, so the comments, the
  metadata and the order stay. `nil` when it can't be done that way: `new` is then to be written whole."
  [text old new]
  (try (let [root (parser/parse-string-all text)
             [before [node & after]] (split-with (complement n/sexpr-able?) (n/children root))
             edited (n/string
                     (n/replace-children root (concat before [(edit-node node old new)] after)))]
         (when (= new (edn/read-string edited)) edited))
       (catch Exception _ nil)))
