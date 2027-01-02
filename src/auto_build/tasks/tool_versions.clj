(ns auto-build.tasks.tool-versions
  "Keeps the tools of a project's chain at their latest version, written in `.github/tool-versions.env`, which its
  workflows and the scripts they run read: Java (`JAVA_VERSION=`), Node.js (`NODE_VERSION=`), the Clojure CLI
  (`CLOJURE_CLI_VERSION=`), babashka (`BB_VERSION=`), clj-kondo (`CLJ_KONDO_VERSION=`), zprint (`ZPRINT_VERSION=`),
  clever-tools (`CLEVER_TOOLS_VERSION=`), the date of the Ubuntu archive its packages come from (`UBUNTU_SNAPSHOT=`),
  the commit of specy (`SPECY_REF=`), and, each with the SHA-256 of its archive (`…_SHA256=`), or of its installer for
  the Clojure CLI (`CLOJURE_CLI_SHA256=`), fd (`FD_VERSION=`),
  Chrome for Testing (`CHROME_VERSION=`), ImageMagick (`IMAGEMAGICK_VERSION=`), the Inter font (`INTER_VERSION=`) and
  shellcheck (`SHELLCHECK_VERSION=`). The same names are followed in its other shell scripts, such as the one building
  a deployment (`CLOJURE_VERSION=`).

  A workflow is never changed: it defines the chain, out of reach of an automatic upgrade (socle:REQ-MAJ-008). A
  version still written in one is told, to be moved to `.github/tool-versions.env`.

  Java and Node.js stay within their major version. Each version is a fixed number; only the number changes, the files
  are not rewritten. A Java version given as its major alone (`'21'`) is left alone, as is a change of major version:
  both are decisions, not upgrades."
  (:require
   [auto-build.os.cmd         :as build-cmd]
   [auto-build.os.git         :as git]
   [auto-build.tasks.cooldown :as cooldown]
   [auto-build.tasks.steps    :as steps]
   [babashka.fs               :as fs]
   [cheshire.core             :as json]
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
               #"(?m)^(JAVA_VERSION=['\"]?)([0-9]+\.[0-9]+\.[0-9]+)(['\"]?\s*$)"]}
   ;; not `node-version:`: a workflow is out of reach of the upgrades (socle:REQ-MAJ-008), it reads the file
   {:tool :node
    :name "Node.js"
    :patterns [#"(?m)^(NODE_VERSION=['\"]?)([0-9]+\.[0-9]+\.[0-9]+)(['\"]?\s*$)"]}
   {:tool :chrome
    :name "Chrome for Testing"
    :patterns [#"(?m)^(\s*CHROME_VERSION=['\"]?)([0-9]+(?:\.[0-9]+){3})(['\"]?\s*$)"]}
   {:tool :imagemagick
    :name "ImageMagick"
    :patterns [#"(?m)^(\s*IMAGEMAGICK_VERSION=['\"]?)([0-9][0-9.]*-[0-9]+)(['\"]?\s*$)"]}
   {:tool :inter
    :name "Inter"
    :patterns [#"(?m)^(\s*INTER_VERSION=['\"]?)([0-9][0-9.]*)(['\"]?\s*$)"]}
   {:tool :shellcheck
    :name "shellcheck"
    :patterns [#"(?m)^(\s*SHELLCHECK_VERSION=['\"]?)([0-9][0-9.]*)(['\"]?\s*$)"]}
   {:tool :clever-tools
    :name "clever-tools"
    :patterns [#"(?m)^(\s*CLEVER_TOOLS_VERSION=['\"]?)([0-9][0-9.]*)(['\"]?\s*$)"]}
   ;; snapshot.ubuntu.com serves the archive as it was at a date: one version of each package
   {:tool :ubuntu-snapshot
    :name "Ubuntu archive"
    :patterns [#"(?m)^(\s*UBUNTU_SNAPSHOT=['\"]?)([0-9]{8}T[0-9]{6}Z)(['\"]?\s*$)"]}
   ;; specy publishes no version: a commit of its main
   {:tool :specy
    :name "specy"
    :patterns [#"(?m)^(\s*SPECY_REF=['\"]?)([0-9a-f]{40})(['\"]?\s*$)"]}])

(defn tool-name "The name of `tool`." [tool] (some #(when (= tool (:tool %)) (:name %)) tools))

(def checksums
  "Each tool whose download is checked: where the SHA-256 of its archive is written, as a regex whose groups 1
  and 3 surround it (group 2). It follows the version of the tool written in the same file."
  [{:tool :fd
    :pattern #"(?m)^(\s*FD_SHA256=['\"]?)([0-9a-f]{64})(['\"]?\s*$)"}
   {:tool :chrome
    :pattern #"(?m)^(\s*CHROME_SHA256=['\"]?)([0-9a-f]{64})(['\"]?\s*$)"}
   {:tool :imagemagick
    :pattern #"(?m)^(\s*IMAGEMAGICK_SHA256=['\"]?)([0-9a-f]{64})(['\"]?\s*$)"}
   {:tool :inter
    :pattern #"(?m)^(\s*INTER_SHA256=['\"]?)([0-9a-f]{64})(['\"]?\s*$)"}
   {:tool :clojure-cli
    :pattern #"(?m)^(\s*CLOJURE_CLI_SHA256=['\"]?)([0-9a-f]{64})(['\"]?\s*$)"}
   {:tool :shellcheck
    :pattern #"(?m)^(\s*SHELLCHECK_SHA256=['\"]?)([0-9a-f]{64})(['\"]?\s*$)"}])

(defn version-files
  "The files of `app-dir` that may hold a tool version: `.github/tool-versions.env`, read by its workflows, its
  GitHub workflows and its shell scripts, outside of the directories of dependencies and builds."
  [app-dir]
  (let [app-dir (steps/real-dir app-dir)
        skipped #{"node_modules" "target" ".cpcache" ".shadow-cljs" ".git"}]
    (->> (concat (fs/glob app-dir ".github/tool-versions.env")
                 (fs/glob app-dir ".github/workflows/*.{yml,yaml}")
                 (fs/glob app-dir "**.sh"))
         (remove #(some skipped (map str (fs/components (fs/relativize app-dir %)))))
         (map str)
         distinct
         sort)))

(defn workflow?
  "Is `file` a workflow of GitHub?"
  [file]
  (boolean (re-find #"\.github/workflows/[^/]+$" (str file))))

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
             resp (.send client req (java.net.http.HttpResponse$BodyHandlers/ofInputStream))]
         ;; read by blocks: the archive of a browser is over 100 MB
         (with-open [in ^java.io.InputStream (.body resp)]
           (when (= 200 (.statusCode resp))
             (->> (let [digest (java.security.MessageDigest/getInstance "SHA-256")
                        buffer (byte-array 65536)]
                    (loop []
                      (let [n (.read in buffer)]
                        (when (pos? n) (.update digest buffer 0 n) (recur))))
                    (.digest digest))
                  (map #(format "%02x" (bit-and 0xff %)))
                  (apply str)))))
       (catch Exception _ nil)))

(defn fd-url
  "The archive of fd `version` the workflows install."
  [version]
  (str "https://github.com/sharkdp/fd/releases/download/v"
       version
       "/fd-v"
       version
       "-x86_64-unknown-linux-musl.tar.gz"))

(defn chrome-url
  "The archive of Chrome for Testing `version` the workflows install."
  [version]
  (str "https://storage.googleapis.com/chrome-for-testing-public/"
       version
       "/linux64/chrome-linux64.zip"))

(defn imagemagick-url
  "The ImageMagick `version` the workflows install."
  [version]
  (str "https://github.com/ImageMagick/ImageMagick/releases/download/"
       version
       "/ImageMagick-"
       version
       "-x86_64.AppImage"))

(defn inter-url
  "The archive of the Inter font `version` the workflows install."
  [version]
  (str "https://github.com/rsms/inter/releases/download/v" version "/Inter-" version ".zip"))

(defn shellcheck-url
  "The archive of shellcheck `version` the workflows install."
  [version]
  (str "https://github.com/koalaman/shellcheck/releases/download/v"
       version
       "/shellcheck-v"
       version
       ".linux.x86_64.tar.gz"))

(defn clojure-cli-url
  "The installer of the Clojure CLI `version`, that a build out of GitHub downloads."
  [version]
  (str "https://github.com/clojure/brew-install/releases/download/" version "/linux-install.sh"))

(def ^:private snapshot-format
  (.withZone (java.time.format.DateTimeFormatter/ofPattern "yyyyMMdd'T'HHmmss'Z'")
             java.time.ZoneOffset/UTC))

(defn snapshot-date
  "The `Instant` of a snapshot of the Ubuntu archive (`20261215T000000Z`)."
  [version]
  (java.time.Instant/from (.parse ^java.time.format.DateTimeFormatter snapshot-format version)))

(defn latest-ubuntu-snapshot
  "The snapshot of the Ubuntu archive to adopt at `now`: the midnight (UTC) since long enough, `version` when it is
  not before. The archive changes every day: its snapshot of today would always be too recent to be adopted."
  [version now]
  (let [candidate (-> ^java.time.Instant now
                      (.minus (java.time.Duration/ofDays cooldown/days))
                      (.truncatedTo java.time.temporal.ChronoUnit/DAYS))]
    (if (.isAfter candidate (snapshot-date version))
      (.format ^java.time.format.DateTimeFormatter snapshot-format candidate)
      version)))

(defn github-latest-tag
  "The tag of the latest release of the GitHub repository `owner/repo`, without its leading `v`; `nil` when it
  can't be read. Read from the redirect of the release page, which GitHub does not rate limit as its API."
  [repo]
  (some->> (http-get (str "https://github.com/" repo "/releases/latest"))
           :location
           (re-find #"/releases/tag/v?([^/?#]+)$")
           second))

(defn feed-commits
  "The commits of `feed`, the Atom feed of a branch GitHub publishes, latest first: `{:sha :date}` each."
  [feed]
  (map (fn [[_ sha date]]
         {:sha sha
          :date (java.time.Instant/parse date)})
       (re-seq #"(?s)Commit/([0-9a-f]{40})</id>.*?<updated>([^<]+)</updated>" (str feed))))

(defn latest-commit
  "Among `commits`, latest first, the latest one published since long enough at `now`; `version` when none is after
  it. `nil` when there is no commit to read."
  [version commits now]
  (when (seq commits)
    (or (->> commits
             (take-while #(not= version (:sha %)))
             (some #(when (cooldown/old-enough? (:date %) now) (:sha %))))
        version)))

(defn- specy-commits
  "The last commits of the main of specy. GitHub does not rate limit this feed as its API."
  []
  (feed-commits (:body (http-get "https://github.com/specy-ai/specy/commits/main.atom"))))

(defn latest-specy-commit
  "The very last commit of the main of specy, however recent; `nil` when it can't be read."
  []
  (:sha (first (specy-commits))))

(defn- npm-package
  "What the npm registry says of `path`, a package or one of its versions; `nil` when it can't be read."
  [path]
  (some-> (http-get (str "https://registry.npmjs.org/" path))
          :body
          json/parse-string))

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

(defn latest-node
  "The latest Node.js of the `major` version and its date, `{:version :date}`, from `index`, the list of the releases
  nodejs.org publishes, latest first."
  [index major]
  (when-let [[_ version date] (re-find (re-pattern (str "\"version\":\"v("
                                                        major
                                                        "\\.[0-9.]+)\",\"date\":\"([0-9-]+)\""))
                                       (str index))]
    {:version version
     :date date}))

(defn node-date
  "The date of the `version` of Node.js in `index`, `nil` when it is not there."
  [index version]
  (second (re-find (re-pattern (str "\"version\":\"v"
                                    (java.util.regex.Pattern/quote version)
                                    "\",\"date\":\"([0-9-]+)\""))
                   (str index))))

(defn- node-index [] (:body (http-get "https://nodejs.org/dist/index.json")))

(defn- version-numbers [version] (mapv parse-long (re-seq #"\d+" version)))

(defn chrome-candidates
  "The versions of Chrome for Testing above `version`, latest first, among `known-good`, whose build (its first three
  numbers) is one of the `stable` versions."
  [version known-good stable]
  (let [build #(vec (take 3 (version-numbers %)))
        stable-builds (set (map build stable))]
    (->> known-good
         distinct
         (filter #(and (stable-builds (build %))
                       (pos? (compare (version-numbers %) (version-numbers version)))))
         (sort-by version-numbers #(compare %2 %1)))))

(defn latest-chrome
  "The latest stable Chrome for Testing published since long enough at `now`, `version` when none is above it. Chrome
  is published every few days: its very latest version would always be too recent to be adopted."
  [version now]
  (let
    [known-good (:body
                 (http-get
                  "https://googlechromelabs.github.io/chrome-for-testing/known-good-versions.json"))
     stable
     (:body
      (http-get
       "https://versionhistory.googleapis.com/v1/chrome/platforms/linux/channels/stable/versions"))
     versions #(map second (re-seq #"\"version\"\s*:\s*\"([0-9.]+)\"" %))]
    (when (and known-good stable)
      (or (->> (chrome-candidates version (versions known-good) (versions stable))
               (filter #(cooldown/old-enough? (cooldown/http-date (chrome-url %)) now))
               first)
          version))))

(def releases
  "The GitHub repository of each tool published by its releases, whose tags are its versions."
  {:babashka "babashka/babashka"
   :clj-kondo "clj-kondo/clj-kondo"
   :zprint "kkinnear/zprint"
   :fd "sharkdp/fd"
   :imagemagick "ImageMagick/ImageMagick"
   :inter "rsms/inter"
   :shellcheck "koalaman/shellcheck"})

(defn between
  "The versions among `published` above `version`, up to `latest`, the latest first: what is above it is no version to
  adopt, a preview for instance. Only the whole versions count, numbers alone."
  [version latest published]
  (->> published
       (filter #(re-matches #"\d+(?:[.-]\d+)*" %))
       distinct
       (filter #(and (pos? (steps/compare-versions % version))
                     (not (pos? (steps/compare-versions % latest)))))
       (sort #(steps/compare-versions %2 %1))))

(defn- github-tags
  "The versions the tags of the GitHub repository `repo` give, without their `v`."
  [repo]
  (let [{:keys [status out-stream]} (build-cmd/as-string (git/cmd "ls-remote" "--tags"
                                                                  "--refs"
                                                                  (str "https://github.com/" repo))
                                                         ".")]
    (when (= :success status) (keep #(second (re-find #"refs/tags/v?(\S+)$" %)) out-stream))))

(defn java-versions
  "The versions of Java, `major.minor.security`, in `answer`, the list of the releases Adoptium publishes."
  [answer]
  (map (fn [{:strs [major minor security]}] (str/join "." [major minor security]))
       (get answer "versions")))

(defn- published-versions
  "Every version of `tool` published, in the major version of `version` for Java and Node.js; `nil` when they can't be
  read, or for a tool whose latest version is already chosen by its date, or whose source gives only one."
  [tool version]
  (case tool
    :node (map second
               (re-seq (re-pattern (str "\"version\":\"v(" (java-major version) "\\.[0-9.]+)\""))
                       (str (node-index))))
    :java (let [major (parse-long (java-major version))]
            (some->
              (http-get
               (str "https://api.adoptium.net/v3/info/release_versions?release_type=ga&page_size=20"
                    "&sort_order=DESC&version=%5B"
                    major
                    "%2C"
                    (inc major)
                    "%29"))
              :body
              json/parse-string
              java-versions))
    :clever-tools (for [[v {:strs [deprecated]}] (get (npm-package "clever-tools") "versions")
                        :when (not deprecated)]
                    v)
    (some-> (releases tool)
            github-tags)))

(defn latest-fetcher
  "A `(latest tool version)` that reads each latest version once: per tool, and per major version for Java and
  Node.js. Its metadata `:versions` is a `(versions tool version)` giving those above `version`, the latest first, for
  [[update-tool-versions]] to choose one when the latest is too recent; for specy, its very last commit and the one old
  enough."
  []
  (let [latest (memoize (fn [tool version]
                          (case tool
                            :clojure-cli (latest-clojure-cli)
                            :java (latest-java (java-major version))
                            :node (:version (latest-node (node-index) (java-major version)))
                            :chrome (latest-chrome version (java.time.Instant/now))
                            :clever-tools (get (npm-package "clever-tools/latest") "version")
                            :ubuntu-snapshot (latest-ubuntu-snapshot version
                                                                     (java.time.Instant/now))
                            :specy (latest-commit version (specy-commits) (java.time.Instant/now))
                            (github-latest-tag (releases tool)))))
        versions (memoize (fn [tool version]
                            (when-let [v (latest tool version)]
                              (if (= :specy tool)
                                (remove #{version nil} (distinct [(latest-specy-commit) v]))
                                (between version v (published-versions tool version))))))]
    (with-meta (fn [tool version] (latest tool version)) {:versions versions})))

(defn published-fetcher
  "A `(published tool version)` giving when `version` of `tool` was published, `nil` when unknown."
  []
  (memoize
   (fn [tool version]
     (case tool
       :clojure-cli (cooldown/http-date
                     (str "https://download.clojure.org/install/linux-install-" version ".sh"))
       :chrome (cooldown/http-date (chrome-url version))
       :clever-tools (some-> (get-in (npm-package "clever-tools") ["time" version])
                             java.time.Instant/parse)
       :ubuntu-snapshot (snapshot-date version)
       :specy (some #(when (= version (:sha %)) (:date %)) (specy-commits))
       :node (some-> (node-date (node-index) version)
                     (str "T00:00:00Z")
                     java.time.Instant/parse)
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
                        (apply min-key #(.toEpochMilli ^java.time.Instant %))))
       (cooldown/github-published-on (releases tool) version)))))

(defn checksum-fetcher
  "A `(checksum tool version)` that reads each SHA-256 once."
  []
  (memoize (fn [tool version]
             (case tool
               :fd (sha256-of-url (fd-url version))
               :chrome (sha256-of-url (chrome-url version))
               :imagemagick (sha256-of-url (imagemagick-url version))
               :inter (sha256-of-url (inter-url version))
               :clojure-cli (sha256-of-url (clojure-cli-url version))
               :shellcheck (sha256-of-url (shellcheck-url version))))))

;; ********************************************************************************
;; Update
;; ********************************************************************************

(defn choose-version
  "The version of a tool to adopt after `version`: the latest among `versions`, the latest first, that is `old-enough?`,
  `version` when none is; or, when `(fixes? version new-version)` for the version so chosen, the oldest of the more
  recent ones that does: a security fix does not wait (socle:REQ-MAJ-007)."
  [version versions old-enough? fixes?]
  (let [[recent [chosen]] (split-with (complement old-enough?) versions)
        chosen (or chosen version)]
    (or (some #(when (fixes? chosen %) %) (reverse recent)) chosen)))

(defn update-tool-versions
  "Sets each tool version written in the files of `app-dir` to the latest one, with `latest` (the published
  versions by default), and the SHA-256 of a checked tool to the one of its new version, with `checksum`. A
  latest version that can't be read, or whose SHA-256 can't be, is reported and left as it is: it does not
  stop the other upgrades. A version is adopted once published since 7 days before `now`, `published` giving
  when, or at once when `(fixes? tool version new-version)`: a security fix (socle:REQ-MAJ-007). While the latest is
  too recent, one between is chosen ([[choose-version]]), when the metadata `:versions` of `latest` gives them, as
  [[latest-fetcher]] does. The 3 and 4 arities do not wait. A version written in a workflow is told, not changed (socle:REQ-MAJ-008). Returns `nil`."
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
  ([printers app-dir latest checksum published now]
   (update-tool-versions printers app-dir latest checksum published now (constantly false)))
  ([{:keys [errorln normalln subtitle uri-str]} app-dir latest checksum published now fixes?]
   (subtitle "Upgrade the versions of the tools of the chain")
   (let [app-dir (steps/real-dir app-dir)
         unknown (atom #{})
         delayed (atom #{})
         ;; the tools whose SHA-256 the project writes: a project that downloads none has none to follow
         checked (let [texts (map slurp (version-files app-dir))]
                   (set (for [{:keys [tool pattern]} checksums
                              :when (some #(re-find pattern %) texts)]
                          tool)))
         versions (:versions (meta latest) (constantly nil))
         latest*
         (fn [tool version]
           (let [newest (latest tool version)
                 v (when newest
                     (choose-version version
                                     (or (seq (versions tool version)) (remove #{version} [newest]))
                                     #(cooldown/old-enough? (published tool %) now)
                                     #(fixes? tool %1 %2)))
                 _ (when (and v (not= v newest)) (swap! delayed conj [tool newest]))
                 v (if (and v (checked tool) (not= v version) (nil? (checksum tool v))) nil v)]
             (when-not v (swap! unknown conj tool))
             v))]
     (doseq [f (version-files app-dir)
             :let [text (slurp f)]
             :when (seq (occurrences text))
             :let [in-workflow? (workflow? f)
                   _ (when in-workflow?
                       (errorln (str/join ", "
                                          (distinct (map (comp tool-name :tool)
                                                         (occurrences text))))
                                "written in" (uri-str (str (fs/relativize app-dir f)))
                                "- a workflow is not upgraded: move the version to"
                                (uri-str ".github/tool-versions.env")))]
             :when (not in-workflow?)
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
