(ns auto-build.tasks.spec-agreement
  "Refuses a work whose specs are not agreed: each element it adds, changes or removes in the `.prd`, `.sysreq`, `.arch` and
  `.domain` files of the project, compared with the branch it arrives on, needs an agreement on that very text.

  The agreement on a text is the opinion above it (`auto-build.tasks.spec-choices`). What is removed has no place left in the
  spec: a line of the message of a commit of the work tells it, see [[removal-re]]. What is already delivered, moved or
  laid out otherwise is not to be agreed again."
  (:require
   [auto-build.os.exit-codes      :as build-exit-codes]
   [auto-build.os.git             :as git]
   [auto-build.tasks.spec-choices :as spec-choices]
   [babashka.fs                   :as fs]
   [cheshire.core                 :as json]
   [clojure.string                :as str]))

(def removal-re
  "The line agreeing on a removal: the name of the element, the date, and the fingerprint of the text removed."
  #"(?m)^Retrait accepté : (.+) (\d{4}-\d{2}-\d{2}) ([0-9a-f]{12})[ \t]*$")

(defn removals
  "The lines of the `message` of a commit agreeing on a removal."
  [message]
  (map (comp str/trimr first) (re-seq removal-re (str message))))

;; ********************************************************************************
;; *** What changed, and what lacks
;; ********************************************************************************

(defn elements
  "The elements of `specs`, `{file text}`, with the opinion above each."
  [specs]
  (for [[file text] (sort specs)
        {:keys [start]
         :as element}
        (spec-choices/decisions file text)]
    (assoc (select-keys element [:kind :name :title :fingerprint])
           :file file
           :opinion (:avis (spec-choices/opinion-above text start)))))

(defn- without
  "`elements` but those whose text is in `others`, one for one: a text there twice and kept once is removed once."
  [elements others]
  (first (reduce (fn [[kept left]
                      {:keys [fingerprint]
                       :as element}]
                   (if (pos? (get left fingerprint 0))
                     [kept (update left fingerprint dec)]
                     [(conj kept element) left]))
                 [[] (frequencies (map :fingerprint others))]
                 elements)))

(defn changes
  "What leads from the elements `before` to those `now`, each with its `:change`, `:added`, `:changed` or `:removed`. An element
  renamed is removed, then added."
  [before now]
  (let [named (juxt :kind :name)
        [fresh gone] (reduce (fn [[found gone] element]
                               (let [[others [_ & more]]
                                     (split-with #(not= (named element) (named %)) gone)
                                     changed? (< (count others) (count gone))]
                                 [(conj found (assoc element :change (if changed? :changed :added)))
                                  (concat others more)]))
                             [[] (without before now)]
                             (without now before))]
    (concat fresh (map #(assoc % :change :removed) gone))))

(defn lack
  "What the agreement on an element changed lacks, `nil` when it is agreed; `messages` are those of the commits of the work."
  [{:keys [change name fingerprint opinion]} messages]
  (if (= :removed change)
    (let [read-texts (for [message messages
                           [_ agreed _ lu] (re-seq removal-re (str message))
                           :when (= name agreed)]
                       lu)]
      (cond
        (some #{fingerprint} read-texts) nil
        (seq read-texts) "its removal was agreed on another text"
        :else "its removal is not agreed"))
    (let [{:keys [verdict lu]} opinion]
      (cond
        (nil? opinion) "not agreed"
        (not= fingerprint lu) "changed since the opinion on it"
        (= "accord" verdict) nil
        :else "refused"))))

(defn findings
  "The elements that lead from the specs `before` to those `now`, `{file text}` both, without an agreement, each with what it
  `:lacks`."
  [before now messages]
  (for [element (changes (elements before) (elements now))
        :let [lacks (lack element messages)]
        :when lacks]
    (assoc element :lacks lacks)))

;; ********************************************************************************
;; *** Git
;; ********************************************************************************

(defn- git
  "What git prints with `args` in `dir`, as it is; `nil` when it fails."
  [dir & args]
  (apply git/out dir "-c" "core.quotepath=false" args))

(defn- spec-files
  "The specs among `files`, where a review reads them: at the root of the project, or in `specs`."
  [files]
  (filter #(re-matches #"(?:specs/)?[^/]+\.(?:prd|sysreq|arch|domain)" %)
          (str/split-lines (str files))))

(defn- arrival
  "The branch the work of the repository `root` arrives on, as GitHub has it: `la` when there is one, else `main`; `nil`
  without any."
  [root]
  (first (filter #(git root "rev-parse" "-q" "--verify" (str % "^{commit}"))
                 ["origin/la" "origin/main"])))

(defn- pushed-from
  "The commit `branch` (`origin/la`) was at before the push GitHub Actions runs on, told by its event (`GITHUB_EVENT_PATH` of
  `env`); `nil` outside such a push, on another branch, or when the repository `root` does not have it."
  [root branch env]
  (let [file (get env "GITHUB_EVENT_PATH")
        {:strs [ref before]}
        (when (and (= "push" (get env "GITHUB_EVENT_NAME")) file (fs/exists? file))
          (try (json/parse-string (slurp file)) (catch Exception _ nil)))]
    (when (and before (= ref (str/replace-first branch "origin/" "refs/heads/")))
      (some-> (git root "rev-parse" "-q" "--verify" (str before "^{commit}"))
              str/trim))))

(defn- start-of
  "The commit the work of the repository `root` starts from on its [[arrival]], `nil` when it can't be read. The chain of some
  projects only has the last commit: the others are then fetched. Once pushed there, the work is what this push brought."
  [root env]
  (when (= "true"
           (some-> (git root "rev-parse" "--is-shallow-repository")
                   str/trim))
    (git root "fetch" "-q" "--unshallow" "origin" "+refs/heads/*:refs/remotes/origin/*"))
  (when-let [branch (arrival root)]
    (or (pushed-from root branch env)
        (some-> (git root "merge-base" "HEAD" branch)
                str/trim))))

(defn read-work
  "The specs of the project in `app-dir` before its work and now, and the messages of its commits: `{:before :now :messages}`;
  `nil` when the branch it arrives on can't be read. `env` defaults to the process environment."
  ([app-dir] (read-work app-dir (System/getenv)))
  ([app-dir env]
   (when-let [root (some-> (git app-dir "rev-parse" "--show-toplevel")
                           str/trim)]
     (when-let [start (start-of root env)]
       {:before (into {}
                      (map (fn [f] [f (git root "show" (str start ":" f))]))
                      (spec-files (git root "ls-tree" "-r" "--name-only" start)))
        :now (into {}
                   (comp (filter #(fs/exists? (fs/path root %)))
                         (map (fn [f] [f (slurp (str (fs/path root f)))])))
                   (spec-files (git root "ls-files" "--cached" "--others" "--exclude-standard")))
        :messages [(git root "log" "--format=%B" (str start "..HEAD"))]}))))

(defn check
  "Names each element of the specs of the project in `app-dir` its work adds, changes or removes without an agreement;
  `message` is the one its commits will be gathered under, if any. Returns an exit code, a failure too when the branch the
  work arrives on can't be read."
  ([printers app-dir] (check printers app-dir nil))
  ([{:keys [errorln normalln]} app-dir message]
   (if-let [{:keys [before now messages]} (read-work app-dir)]
     (let [found (findings before now (conj messages message))]
       (when (seq found)
         (errorln "Specs changed without an agreement on their text:")
         (doseq [{:keys [file name title change lacks fingerprint]} found]
           (normalln (str "  "
                          file
                          " - "
                          name
                          (when (not= name title) (str " « " title " »"))
                          ", "
                          (clojure.core/name change)
                          ": "
                          lacks
                          (when (= :removed change)
                            (str ", a commit must tell « Retrait accepté : "
                                 name
                                 " <date> "
                                 fingerprint
                                 " »"))))))
       (if (seq found) build-exit-codes/general-errors build-exit-codes/ok))
     (do (errorln
          "The branch this work arrives on can't be read: nothing tells which specs changed")
         build-exit-codes/general-errors))))
