(ns auto-build.tasks.maintenance
  "Keeps a project's dependencies up to date: the `auto-build` pin of its `bb.edn` follows the
  `main` branch of auto-build, and its other clojure dependencies are upgraded with antq."
  (:require
   [auto-build.os.cmd       :as build-cmd]
   [auto-build.os.exit-codes]
   [auto-build.project.deps :as pd]
   [clojure.string          :as str]))

(def auto-build-url "https://github.com/hephaistox/auto-build.git")

(def auto-build-alias 'com.github.hephaistox/auto-build)

(defn parse-ls-remote
  "Returns the sha of the first line of a `git ls-remote` output, `nil` if there is none."
  [out-lines]
  (some-> out-lines
          first
          (str/split #"\s+")
          first
          not-empty))

(defn latest-auto-build-sha
  "Returns the sha of the `main` branch of auto-build, `nil` if it can't be read."
  [app-dir]
  (let [{:keys [status out-stream]}
        (build-cmd/as-string ["git" "ls-remote" auto-build-url "refs/heads/main"] app-dir)]
    (when (= :success status) (parse-ls-remote out-stream))))

(defn auto-build-pin
  "Returns the `auto-build` dependency of the `bb.edn` of `app-dir`, `nil` if it has none."
  [printers app-dir]
  (->> (pd/bb-hephaistox-deps printers app-dir)
       (filter #(= auto-build-alias (:dep-alias %)))
       first))

(defn pin-status
  "Compares the `auto-build` `pin` (as returned by `auto-build-pin`) with the `latest` sha.
  Returns `:no-pin`, `:local`, `:unknown-latest`, `:up-to-date` or `:outdated`."
  [pin latest]
  (cond
    (nil? pin) :no-pin
    (:is-local? pin) :local
    (nil? latest) :unknown-latest
    (= latest (get-in pin [:dep :git/sha])) :up-to-date
    :else :outdated))

(defn check-auto-build
  "Returns `nil` if the `auto-build` pin of `app-dir` is the latest commit of auto-build `main`,
  an exit code otherwise. A project with no pin, or a local one, is not checked."
  [{:keys [errorln normalln subtitle uri-str]
    :as printers}
   app-dir]
  (subtitle "Check auto-build is pinned on its latest commit")
  (let [pin (auto-build-pin printers app-dir)
        latest (latest-auto-build-sha app-dir)]
    (case (pin-status pin latest)
      :no-pin (do (normalln "No auto-build pin in bb.edn") nil)
      :local (do (normalln "auto-build is a local dependency") nil)
      :unknown-latest (do (errorln "Can't read the latest commit of" (uri-str auto-build-url))
                          auto-build.os.exit-codes/general-errors)
      :up-to-date (do (normalln "auto-build is pinned on" (uri-str latest)) nil)
      :outdated (do (errorln "auto-build is pinned on"
                             (uri-str (get-in pin [:dep :git/sha]))
                             "instead of its latest commit"
                             (uri-str latest)
                             "- run `bb deps`")
                    auto-build.os.exit-codes/general-errors))))

(defn update-auto-build
  "Pins `auto-build` on the latest commit of its `main` branch in the `bb.edn` of `app-dir`.
  Returns `nil` if it is done or not needed, an exit code otherwise."
  [{:keys [errorln normalln subtitle uri-str]
    :as printers}
   app-dir]
  (subtitle "Pin auto-build on its latest commit")
  (let [pin (auto-build-pin printers app-dir)
        latest (latest-auto-build-sha app-dir)]
    (case (pin-status pin latest)
      (:no-pin :local :up-to-date) nil
      :unknown-latest (do (errorln "Can't read the latest commit of" (uri-str auto-build-url))
                          auto-build.os.exit-codes/general-errors)
      :outdated (do (pd/update-bb-edn printers app-dir (conj (:path pin) :git/sha) latest)
                    (normalln "auto-build is now pinned on" (uri-str latest))
                    nil))))

(defn antq-cmd
  "The antq command upgrading every dependency but the `excluded` ones, each given with its own
  `--exclude` as antq reads only one name per option. GitHub actions are left to Dependabot."
  [excluded]
  (into ["clojure" "-M:antq" "--upgrade" "--force" "--skip=github-action"]
        (map #(str "--exclude=" %) (sort excluded))))

(defn hephaistox-dep?
  "Is `dep-symbol` a hephaistox dependency, with a `com.github` or an `io.github` coordinate?"
  [dep-symbol]
  (some? (re-find #"^(com|io)\.github\.hephaistox/" (str dep-symbol))))

(defn hephaistox-deps-symbols
  "The hephaistox dependencies of `app-dir`: they are pinned by the monorepo tasks, not by antq."
  [printers app-dir]
  (let [deps-edn (:edn (pd/read printers app-dir))
        bb-deps (keys (:deps (:edn (pd/read-bb printers app-dir))))
        deps-edn-deps (->> (cons (:deps deps-edn)
                                 (mapcat (juxt :deps :extra-deps) (vals (:aliases deps-edn))))
                           (mapcat keys))]
    (->> (concat bb-deps deps-edn-deps)
         (filter hephaistox-dep?)
         (map str)
         set)))

(defn upgrade-clojure-deps
  "Upgrades the clojure dependencies of `app-dir` with antq. Returns `nil` on success, an exit
  code otherwise."
  [{:keys [errorln normalln subtitle]
    :as printers}
   app-dir]
  (subtitle "Upgrade clojure dependencies")
  (let [{:keys [status]} (build-cmd/printing (antq-cmd (hephaistox-deps-symbols printers app-dir))
                                             app-dir
                                             normalln
                                             errorln
                                             10)]
    (when-not (= :success status)
      (errorln "antq failed to upgrade the dependencies")
      auto-build.os.exit-codes/general-errors)))

(defn upgrade
  "Upgrades the dependencies of `app-dir`: `auto-build` pin, then the other clojure dependencies.
  Returns an exit code."
  [printers app-dir]
  (or (update-auto-build printers app-dir)
      (upgrade-clojure-deps printers app-dir)
      auto-build.os.exit-codes/ok))
