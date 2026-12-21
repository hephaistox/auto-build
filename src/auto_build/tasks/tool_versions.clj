(ns auto-build.tasks.tool-versions
  "Keeps the tools of a project's chain at their latest version: the Clojure CLI, babashka, clj-kondo, zprint, fd
  and Java of `.github/tool-versions.env`, which its workflows read (`JAVA_VERSION=`, `CLOJURE_CLI_VERSION=`,
  `BB_VERSION=`, `CLJ_KONDO_VERSION=`, `ZPRINT_VERSION=`, `FD_VERSION=`, `FD_SHA256=`), those still written in its
  GitHub workflows, the Clojure CLI its scripts install (`CLOJURE_VERSION=`), fd
  (`FD_VERSION=`, with the SHA-256 of its archive, `FD_SHA256=`), and Java within its major version. Each version is a fixed number in the project's files; only the number changes, the files
  are not rewritten. A Java version given as its major alone (`'21'`) is left alone, as is a change of major
  version: both are decisions, not upgrades."
  (:require
   [auto-build.tasks.cooldown :as cooldown]
   [babashka.fs               :as fs]
   [clojure.string            :as str]))

(def tools
  "Each tool: where its version is written, as regexes whose groups 1 and 3 surround the version (group 2)."
  [{:tool :clojure-cli
    :name "Clojure CLI"
    :patterns [#"(?m)^(\s*cli:\s*['\"]?)([0-9][0-9.]*)(['\"]?\s*$)"
               #"(?m)^(CLOJURE_VERSION=['\"]?)([0-9][0-9.]*)(['\"]?\s*$)"
               #"(?m)^(CLOJURE_CLI_VERSION=['\"]?)([0-9][0-9.]*)(['\"]?\s*$)"]}
   {:tool :babashka
    :name "babashka"
    :patterns [#"(?m)^(\s*bb:\s*['\"]?)([0-9][0-9.]*)(['\"]?\s*$)"
               #"(?m)^(BB_VERSION=['\"]?)([0-9][0-9.]*)(['\"]?\s*$)"]}
   {:tool :clj-kondo
    :name "clj-kondo"
    :patterns [#"(?m)^(\s*clj-kondo:\s*['\"]?)([0-9][0-9.]*)(['\"]?\s*$)"
               #"(?m)^(CLJ_KONDO_VERSION=['\"]?)([0-9][0-9.]*)(['\"]?\s*$)"]}
   {:tool :zprint
    :name "zprint"
    :patterns [#"(?m)^(\s*zprint:\s*['\"]?)([0-9][0-9.]*)(['\"]?\s*$)"
               #"(?m)^(ZPRINT_VERSION=['\"]?)([0-9][0-9.]*)(['\"]?\s*$)"]}
   {:tool :fd
    :name "fd"
    :patterns [#"(?m)^(\s*FD_VERSION=['\"]?)([0-9][0-9.]*)(['\"]?\s*$)"]}
   {:tool :java
    :name "Java"
    :patterns [#"(?m)^(\s*java-version:\s*['\"]?)([0-9]+\.[0-9]+\.[0-9]+)(['\"]?\s*$)"
               #"(?m)^(JAVA_VERSION=['\"]?)([0-9]+\.[0-9]+\.[0-9]+)(['\"]?\s*$)"]}])

(def checksums
  "Each tool whose download is checked: where the SHA-256 of its archive is written, as a regex whose groups 1
  and 3 surround it (group 2). It follows the version of the tool written in the same file."
  [{:tool :fd
    :pattern #"(?m)^(\s*FD_SHA256=['\"]?)([0-9a-f]{64})(['\"]?\s*$)"}])

(defn version-files
  "The files of `app-dir` that may hold a tool version: `.github/tool-versions.env`, read by its workflows, its
  GitHub workflows and its shell scripts, outside of the directories of dependencies and builds."
  [app-dir]
  (let [skipped #{"node_modules" "target" ".cpcache" ".shadow-cljs" ".git"}]
    (->> (concat (fs/glob app-dir ".github/tool-versions.env")
                 (fs/glob app-dir ".github/workflows/*.{yml,yaml}")
                 (fs/glob app-dir "**.sh"))
         (remove #(some skipped (map str (fs/components (fs/relativize app-dir %)))))
         (map str)
         distinct
         sort)))

(defn occurrences
  "Every tool version written in `text`: `{:tool :version}` each."
  [text]
  (for [{:keys [tool patterns]} tools
        re patterns
        [_ _ version] (re-seq re text)]
    {:tool tool
     :version version}))

(defn java-major [version] (first (str/split version #"\.")))

(defn replace-versions
  "`text` with each version of a tool set to what `latest` gives for it: `(latest tool version)`, `nil` when
  unknown, which leaves the version as it is."
  [text latest]
  (reduce (fn [text {:keys [tool patterns]}]
            (reduce (fn [text re]
                      (str/replace text
                                   re
                                   (fn [[_ before version after]]
                                     (str before (or (latest tool version) version) after))))
                    text
                    patterns))
          text
          tools))

(defn replace-checksums
  "`text` with the SHA-256 of each checked tool set to `(checksum tool version)` of the version of that tool
  written in `text`, `nil` leaving it as it is."
  [text checksum]
  (reduce (fn [text {:keys [tool pattern]}]
            (if-let [sum (some->> (occurrences text)
                                  (some #(when (= tool (:tool %)) (:version %)))
                                  (checksum tool))]
              (str/replace text pattern (fn [[_ before _ after]] (str before sum after)))
              text))
          text
          checksums))

;; ********************************************************************************
;; Latest versions
;; ********************************************************************************

(def ^:private http-client
  (delay (-> (java.net.http.HttpClient/newBuilder)
             (.followRedirects java.net.http.HttpClient$Redirect/NEVER)
             (.connectTimeout (java.time.Duration/ofSeconds 10))
             .build)))

(defn- http-get
  "`{:status :body :location}` of a GET on `url`, redirects not followed; `nil` when it fails."
  [url]
  (try (let [req (-> (java.net.http.HttpRequest/newBuilder (java.net.URI. url))
                     (.timeout (java.time.Duration/ofSeconds 20))
                     (.header "User-Agent" "auto-build")
                     .build)
             resp (.send ^java.net.http.HttpClient @http-client
                         req
                         (java.net.http.HttpResponse$BodyHandlers/ofString))]
         {:status (.statusCode resp)
          :location (.orElse (.firstValue (.headers resp) "location") nil)
          :body (when (= 200 (.statusCode resp)) (.body resp))})
       (catch Exception _ nil)))

(defn- sha256-of-url
  "The SHA-256, in hexadecimal, of what `url` serves, redirects followed; `nil` when it can't be read."
  [url]
  (try (let [client (-> (java.net.http.HttpClient/newBuilder)
                        (.followRedirects java.net.http.HttpClient$Redirect/NORMAL)
                        (.connectTimeout (java.time.Duration/ofSeconds 10))
                        .build)
             req (-> (java.net.http.HttpRequest/newBuilder (java.net.URI. url))
                     (.timeout (java.time.Duration/ofSeconds 60))
                     (.header "User-Agent" "auto-build")
                     .build)
             resp (.send client req (java.net.http.HttpResponse$BodyHandlers/ofByteArray))]
         (when (= 200 (.statusCode resp))
           (->> (.digest (java.security.MessageDigest/getInstance "SHA-256") (.body resp))
                (map #(format "%02x" (bit-and 0xff %)))
                (apply str))))
       (catch Exception _ nil)))

(defn fd-url
  "The archive of fd `version` the workflows install."
  [version]
  (str "https://github.com/sharkdp/fd/releases/download/v"
       version
       "/fd-v"
       version
       "-x86_64-unknown-linux-musl.tar.gz"))

(defn github-latest-tag
  "The tag of the latest release of the GitHub repository `owner/repo`, without its leading `v`; `nil` when it
  can't be read. Read from the redirect of the release page, which GitHub does not rate limit as its API."
  [repo]
  (some->> (http-get (str "https://github.com/" repo "/releases/latest"))
           :location
           (re-find #"/releases/tag/v?([^/?#]+)$")
           second))

(defn latest-clojure-cli
  "The stable version of the Clojure CLI, as its installer publishes it."
  []
  (some->> (http-get "https://download.clojure.org/install/stable.properties")
           :body
           (re-find #"^\s*([0-9][0-9.]*)")
           second))

(defn latest-java
  "The latest Java of the `major` version, as Temurin (Adoptium) publishes it: `major.minor.security`."
  [major]
  (some->>
    (http-get (str "https://api.adoptium.net/v3/assets/latest/"
                   major
                   "/hotspot?os=linux&architecture=x64&image_type=jdk"))
    :body
    (re-find
     #"\"version\"\s*:\s*\{[^}]*?\"major\"\s*:\s*(\d+)[^}]*?\"minor\"\s*:\s*(\d+)[^}]*?\"security\"\s*:\s*(\d+)")
    rest
    (str/join ".")
    not-empty))

(defn latest-fetcher
  "A `(latest tool version)` that reads each latest version once: per tool, and per major version for Java."
  []
  (memoize (fn [tool version]
             (case tool
               :clojure-cli (latest-clojure-cli)
               :babashka (github-latest-tag "babashka/babashka")
               :clj-kondo (github-latest-tag "clj-kondo/clj-kondo")
               :zprint (github-latest-tag "kkinnear/zprint")
               :fd (github-latest-tag "sharkdp/fd")
               :java (latest-java (java-major version))))))

(defn published-fetcher
  "A `(published tool version)` giving when `version` of `tool` was published, `nil` when unknown."
  []
  (memoize
   (fn [tool version]
     (case tool
       :clojure-cli (cooldown/http-date
                     (str "https://download.clojure.org/install/linux-install-" version ".sh"))
       :babashka (cooldown/github-published-on "babashka/babashka" version)
       :clj-kondo (cooldown/github-published-on "clj-kondo/clj-kondo" version)
       :zprint (cooldown/github-published-on "kkinnear/zprint" version)
       :fd (cooldown/github-published-on "sharkdp/fd" version)
       :java (let [[major minor security] (str/split version #"\.")
                   next-version (str major "." minor "." (inc (parse-long security)))]
               (some->> (http-get (str
                                   "https://api.adoptium.net/v3/assets/version/%5B"
                                   version
                                   "%2C"
                                   next-version
                                   "%29?os=linux&architecture=x64&image_type=jdk&release_type=ga"))
                        :body
                        (re-seq #"\"updated_at\"\s*:\s*\"([^\"]+)\"")
                        (map (comp java.time.Instant/parse second))
                        seq
                        (apply min-key #(.toEpochMilli ^java.time.Instant %))))))))

(defn checksum-fetcher
  "A `(checksum tool version)` that reads each SHA-256 once."
  []
  (memoize (fn [tool version]
             (case tool
               :fd (sha256-of-url (fd-url version))))))

;; ********************************************************************************
;; Update
;; ********************************************************************************

(defn update-tool-versions
  "Sets each tool version written in the files of `app-dir` to the latest one, with `latest` (the published
  versions by default), and the SHA-256 of a checked tool to the one of its new version, with `checksum`. A
  latest version that can't be read, or whose SHA-256 can't be, is reported and left as it is: it does not
  stop the other upgrades. A version is adopted once published since 7 days before `now`, `published` giving
  when (socle:REQ-MAJ-007); the 3 and 4 arities do not wait. Returns `nil`."
  ([printers app-dir]
   (update-tool-versions printers
                         app-dir
                         (latest-fetcher)
                         (checksum-fetcher)
                         (published-fetcher)
                         (java.time.Instant/now)))
  ([printers app-dir latest]
   (update-tool-versions printers
                         app-dir
                         latest
                         (constantly nil)
                         (constantly java.time.Instant/EPOCH)
                         (java.time.Instant/now)))
  ([printers app-dir latest checksum]
   (update-tool-versions printers
                         app-dir
                         latest
                         checksum
                         (constantly java.time.Instant/EPOCH)
                         (java.time.Instant/now)))
  ([{:keys [errorln normalln subtitle uri-str]} app-dir latest checksum published now]
   (subtitle "Upgrade the versions of the tools of the chain")
   (let [unknown (atom #{})
         delayed (atom #{})
         checked (set (map :tool checksums))
         latest*
         (fn [tool version]
           (let [v (latest tool version)
                 v (if (and v (not= v version) (not (cooldown/old-enough? (published tool v) now)))
                     (do (swap! delayed conj [tool v]) version)
                     v)
                 v (if (and v (checked tool) (not= v version) (nil? (checksum tool v))) nil v)]
             (when-not v (swap! unknown conj tool))
             v))]
     (doseq [f (version-files app-dir)
             :let [text (slurp f)]
             :when (seq (occurrences text))
             :let [new-text (-> text
                                (replace-versions latest*)
                                (replace-checksums (fn [tool version]
                                                     (when (not= (some #(when (= tool (:tool %))
                                                                          (:version %))
                                                                       (occurrences text))
                                                                 version)
                                                       (checksum tool version)))))]
             :when (not= text new-text)]
       (spit f new-text)
       (doseq [[{:keys [tool version]} {new-version :version}]
               (map vector (occurrences text) (occurrences new-text))
               :when (not= version new-version)]
         (normalln (some #(when (= tool (:tool %)) (:name %)) tools)
                   "is now" (uri-str new-version)
                   "instead of" version
                   "in" (uri-str (str (fs/relativize app-dir f))))))
     (doseq [[tool v] (sort @delayed)]
       (normalln (some #(when (= tool (:tool %)) (:name %)) tools)
                 (uri-str v)
                 "not adopted yet, published less than"
                 cooldown/days
                 "days ago"))
     (doseq [tool @unknown]
       (errorln "Can't read the latest version of"
                (some #(when (= tool (:tool %)) (:name %)) tools)
                "- left as it is")))
   nil))
