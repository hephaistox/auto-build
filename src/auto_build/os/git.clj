(ns auto-build.os.git
  "git, the only place its command is written (socle:REQ-BIB-001).

  [[cmd]] gives a command to run with `auto-build.os.cmd`, [[lines]] and [[out]] run one and give what it prints."
  (:require
   [auto-build.os.cmd :as build-cmd]
   [babashka.process  :as p]
   [clojure.string    :as str]))

(defn cmd
  "The git command of `args`, for `auto-build.os.cmd`: an argument with a space or a quote is to be quoted by the caller,
  see `auto-build.os.cmd/quote-arg`."
  [& args]
  (into ["git"] args))

(defn lines
  "The lines git prints with `args` in `dir`, `nil` when it fails. `limits` are the ones of `auto-build.os.cmd/as-string`."
  [args dir & limits]
  (let [{:keys [status out-stream]}
        (apply build-cmd/as-string (apply cmd (map build-cmd/quote-arg args)) dir limits)]
    (when (= :success status) (vec out-stream))))

(defn run
  "Runs git with `args` in `dir`, answers as `babashka.process/shell`, `:out` and `:err` being texts. A failure is told by `:exit`, not thrown."
  [dir & args]
  (apply p/shell
         {:dir (str dir)
          :continue true
          :out :string
          :err :string}
         (apply cmd args)))

(defn out
  "What git prints with `args` in `dir`, as it is; `nil` when it fails."
  [dir & args]
  (let [{:keys [exit out]} (apply run dir args)] (when (zero? exit) out)))

(defn out-lines
  "The non blank lines git prints with `args` in `dir`, `nil` when it fails."
  [dir & args]
  (some->> (apply out dir args)
           str/split-lines
           (remove str/blank?)))
