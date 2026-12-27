(ns auto-build.tasks.cooldown
  "The delay before a project adopts a version of an external dependency or tool: published since at least 7 days
  (socle:REQ-MAJ-007). A trapped version is almost always found and withdrawn within days of its publication. A
  security fix does not wait. A commit of an internal dependency can be taken at once; the same delay is the one left to
  take it (`auto-build.tasks.maintenance/lateness`)."
  (:require
   [clojure.string :as str]))

(def days "Days a version waits after its publication before being adopted." 7)

(defn old-enough?
  "Was a version `published` (an `Instant`, `nil` when unknown) at least `days` before `now`? An unknown date is not."
  [published now]
  (boolean (and published
                (not (.isAfter (.plus ^java.time.Instant published (java.time.Duration/ofDays days))
                               now)))))

(defn- http-head
  "`{:status :last-modified}` of a HEAD on `url`, `nil` when it fails."
  [url]
  (try (let [client (-> (java.net.http.HttpClient/newBuilder)
                        (.followRedirects java.net.http.HttpClient$Redirect/NORMAL)
                        (.connectTimeout (java.time.Duration/ofSeconds 10))
                        .build)
             req (-> (java.net.http.HttpRequest/newBuilder (java.net.URI. url))
                     (.method "HEAD" (java.net.http.HttpRequest$BodyPublishers/noBody))
                     (.timeout (java.time.Duration/ofSeconds 20))
                     (.header "User-Agent" "auto-build")
                     .build)
             resp (.send client req (java.net.http.HttpResponse$BodyHandlers/discarding))]
         {:status (.statusCode resp)
          :last-modified (.orElse (.firstValue (.headers resp) "last-modified") nil)})
       (catch Exception _ nil)))

(defn parse-http-date
  "The `Instant` of an HTTP date (`Tue, 15 Dec 2026 12:42:45 GMT`), `nil` when it is not one."
  [s]
  (try (java.time.Instant/from (.parse java.time.format.DateTimeFormatter/RFC_1123_DATE_TIME s))
       (catch Exception _ nil)))

(defn http-date
  "When `url` was last modified, from its `Last-Modified` header; `nil` when it can't be read."
  [url]
  (let [{:keys [status last-modified]} (http-head url)]
    (when (= 200 status)
      (some-> last-modified
              parse-http-date))))

(def maven-repositories ["https://repo.clojars.org/" "https://repo1.maven.org/maven2/"])

(defn pom-path
  "The path of the pom of `lib` (`group/artifact`, or `artifact` alone) at `version` in a Maven repository."
  [lib version]
  (let [[group artifact] (if (str/includes? lib "/") (str/split lib #"/" 2) [lib lib])]
    (str (str/replace group "." "/") "/" artifact "/" version "/" artifact "-" version ".pom")))

(defn maven-published-on
  "When `lib` `version` was published, from the date of its pom in Clojars or Maven Central; `nil` when unknown."
  [lib version]
  (some #(http-date (str % (pom-path lib version))) maven-repositories))

(defn release-date
  "The publication date of a GitHub release page `html`, its first `datetime`."
  [html]
  (some-> (re-find #"datetime=\"([^\"]+)\"" (str html))
          second
          java.time.Instant/parse))

(defn github-published-on
  "When the release `version` of the GitHub repository `repo` was published, its tag being `version` or `v<version>`;
  `nil` when unknown."
  [repo version]
  (some (fn [tag]
          (try (let [client (-> (java.net.http.HttpClient/newBuilder)
                                (.followRedirects java.net.http.HttpClient$Redirect/NORMAL)
                                .build)
                     req (-> (java.net.http.HttpRequest/newBuilder
                              (java.net.URI. (str "https://github.com/" repo "/releases/tag/" tag)))
                             (.header "User-Agent" "auto-build")
                             (.timeout (java.time.Duration/ofSeconds 20))
                             .build)
                     resp (.send client req (java.net.http.HttpResponse$BodyHandlers/ofString))]
                 (when (= 200 (.statusCode resp)) (release-date (.body resp))))
               (catch Exception _ nil)))
        [(str "v" version) version]))
