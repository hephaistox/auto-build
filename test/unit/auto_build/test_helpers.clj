(ns auto-build.test-helpers
  "Helpers shared by the tests: printers recording what a task prints, temporary git repositories."
  (:require
   [auto-build.echo.base   :as build-echo-base]
   [auto-build.os.cmd      :as build-cmd]
   [auto-build.tasks.socle :as socle]
   [babashka.fs            :as fs]
   [babashka.process       :as p]
   [clojure.string         :as str]))

(def printer-kws
  [:title
   :title-valid
   :title-error
   :subtitle
   :subtitle-error
   :subsubtitle
   :normalln
   :errorln
   :print-cmd
   :exceptionln])

(defn recording-printers
  "Printers storing in the atom `printed` each printed message, as `[printer-kw text]`."
  [printed]
  (into {:uri-str build-echo-base/uri-str}
        (map (fn [kw] [kw
                       (fn [& texts] (swap! printed conj [kw (str/join " " (map str texts))]) nil)])
             printer-kws)))

(defn printed-by
  "The texts of `printed` printed by the printer `kw`."
  [printed kw]
  (keep (fn [[k text]] (when (= k kw) text)) @printed))

(defn printed?
  "Is `part` in a text of `printed` printed by `kw`?"
  [printed kw part]
  (boolean (some #(str/includes? % part) (printed-by printed kw))))

(defn temp-dir "A new empty temporary directory." [] (str (fs/create-temp-dir)))

(defn git
  "Runs git with `args` in `dir`, returns its output lines; throws if it fails."
  [dir & args]
  (let [{:keys [status out-stream err-stream]}
        (build-cmd/as-string (into ["git"] (map build-cmd/quote-arg) args) dir)]
    (when-not (= :success status)
      (throw (ex-info "git failed"
                      {:args args
                       :dir dir
                       :err err-stream})))
    out-stream))

(defn- new-git-repo
  "A temporary git repository on branch `main`, with an identity, a first commit and, when `remote?`, a bare
  `origin` it tracks. Returns its directory."
  [remote?]
  (let [dir (temp-dir)]
    (git dir "init" "-q" "-b" "main")
    (git dir "config" "user.name" "test")
    (git dir "config" "user.email" "test@example.invalid")
    (git dir "config" "commit.gpgsign" "false")
    (git dir "config" "tag.gpgsign" "false")
    ;; Else git works in the background after a commit, on files that vanish while the repository is copied
    (git dir "config" "maintenance.auto" "false")
    (spit (str (fs/path dir "README.md")) "test")
    (git dir "add" ".")
    (git dir "commit" "-q" "-m" "init")
    (when remote?
      (let [remote (str (fs/path (temp-dir) "origin.git"))]
        (git "." "init" "-q" "--bare" "-b" "main" remote)
        (git remote "config" "receive.autogc" "false")
        (git dir "remote" "add" "origin" remote)
        (git dir "push" "-q" "-u" "origin" "main")))
    dir))

(def ^:private models
  "The repositories [[git-repo]] copies, made once: copying is faster than running git again."
  {false (delay (new-git-repo false))
   true (delay (new-git-repo true))})

(defn git-repo
  "A temporary git repository on branch `main`, with an identity, a first commit and, when `remote?`, a bare
  `origin` it tracks. Returns its directory."
  ([] (git-repo false))
  ([remote?]
   (let [model @(models (boolean remote?))
         dir (temp-dir)]
     (fs/copy-tree model dir {:replace-existing true})
     (when remote?
       (let [remote (str (fs/path (temp-dir) "origin.git"))]
         (fs/copy-tree (first (git model "remote" "get-url" "origin")) remote)
         (git dir "remote" "set-url" "origin" remote)))
     dir)))

(defn remote-of [dir] (first (git dir "remote" "get-url" "origin")))

(defn with-told
  "Runs `f`, the commands answered by `answer`, no process being started: called with the command and its directory, it
  returns the lines printed, or `:fail`. `nil` fails the test: a command it does not expect is not supposed to succeed."
  [answer f]
  (let [run (fn [cmd dir & _]
              (let [lines (answer cmd dir)]
                (cond
                  (nil? lines) (throw (ex-info "A command the test does not expect" {:cmd cmd}))
                  (= :fail lines) {:status :fail
                                   :out-stream []}
                  :else {:status :success
                         :out-stream (vec lines)})))]
    (with-redefs [build-cmd/as-string run build-cmd/print-on-error run] (f))))

(defn socle-at-hand
  "Fixture: the socle is read in its directory instead of being cloned, and git tells the files and the dates of any
  directory, no process being started."
  [f]
  (with-redefs [socle/clone! (fn [url _ _]
                               (when (fs/exists? url)
                                 {:dir url
                                  :sha "abc"}))
                socle/git-lines
                (fn [args dir]
                  (cond
                    (not (fs/exists? dir)) nil
                    (= "log" (first args)) ["2026-12-24"]
                    (= "check-ignore" (first args)) (filter #(str/starts-with? % "target/")
                                                            (rest args))
                    (some #{"ls-files"} args) (->> (fs/glob dir "**" {:hidden true})
                                                   (remove fs/directory?)
                                                   (map #(str (fs/relativize dir %)))
                                                   (remove #(re-find #"^(\\.git|target)/" %)))
                    :else (throw (ex-info "A git command the test does not expect" {:args args}))))]
    (f)))

(defn run-bb
  "Runs the clojure `code` with babashka in `dir`, auto-build sources on the classpath, with a git identity in the
  environment. Returns `{:exit :out :err}`."
  [dir code]
  (select-keys (p/shell {:dir dir
                         :out :string
                         :err :string
                         :continue true
                         :extra-env {"GIT_AUTHOR_NAME" "test"
                                     "GIT_AUTHOR_EMAIL" "test@example.invalid"
                                     "GIT_COMMITTER_NAME" "test"
                                     "GIT_COMMITTER_EMAIL" "test@example.invalid"}}
                        "bb"
                        "-cp" (str (fs/absolutize "src"))
                        "-e" code)
               [:exit :out :err]))

(def no-cli-opts
  "Options parsed from an empty command line."
  {:options {}
   :arguments []
   :errors nil
   :summary ""})

(defmacro with-no-cli-args
  "Runs `body` as if the command line was empty: the tasks parse their options when their namespace is loaded, and
  under a test runner the command line holds the options of the runner. `cli-opts-vars` are the `cli-opts` of the
  tested tasks."
  [cli-opts-vars & body]
  `(binding [*command-line-args* nil]
     (with-redefs ~(vec (mapcat (fn [v] [v `no-cli-opts]) cli-opts-vars)) ~@body)))
