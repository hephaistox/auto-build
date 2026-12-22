(ns auto-build.tasks.links
  "Fails when a link to another site, in what a project deploys, does not answer (socle:REQ-CHD-010).

  - The addresses are read in the text files of the directories deployed: every one in a page, a sitemap, a manifest or
    a plain text, the quoted and `url(...)` ones in a stylesheet, a script or a source of the server, where the
    others are comments.
  - Each is asked once, whatever the number of files citing it, redirects followed. The addresses of the project itself
    and the identifiers of vocabularies (`http://www.w3.org/2000/svg`), which no browser asks, are left out.
  - A site not answering is tried again for two minutes; a refusal (4xx or 999), twice; a limit of requests (429), after the
    delay the site asks for.
  - A permanent redirect is told, for the link to be updated, and does not fail.

  A site refusing automated requests is declared in `links-ignore.edn`, `{\"https://...\" \"its reason\"}`: it is still
  asked, once, then told, not failed on, and is to be checked by hand."
  (:require
   [auto-build.os.exit-codes :as build-exit-codes]
   [babashka.fs              :as fs]
   [clojure.edn              :as edn]
   [clojure.string           :as str])
  (:import (java.net URI)
           (java.net.http HttpClient HttpRequest HttpResponse HttpResponse$BodyHandlers)
           (java.time Duration)))

(def vocabulary
  "The addresses naming a vocabulary, never asked by a browser; the other pages of these sites are links as any."
  #"https?://(www\.w3\.org/(\d{4}|XML)/|schema\.org(/|$)|www\.sitemaps\.org/schemas/).*")

(def markup-extensions
  "Files where every address counts, in an attribute or in the text."
  #{"html" "xml" "txt" "svg" "webmanifest" "json"})

(def code-extensions
  "Files where only the quoted and `url(...)` addresses count."
  #{"css" "js" "mjs"})

(def ^:private quoted
  ;; a backslash ends an address: in a string of the code, it escapes the quote closing it
  #"\"(https?://[^\"\s\\]+)[\"\\]|'(https?://[^'\s\\]+)['\\]|`(https?://[^`\s\\]+)[`\\]|\((https?://[^)\"'\s\\]+)\)")

(def ^:private anywhere (re-pattern (str quoted "|(https?://[^\\s\"'<>)\\\\]+)")))

(defn addresses
  "The addresses the `text` of a file of `extension` cites, without their fragment, HTML entities decoded."
  [extension text]
  (->> (re-seq (if (markup-extensions extension) anywhere quoted) text)
       (map #(some identity (rest %)))
       (map #(-> %
                 (str/replace #"&(quot|#34|#39|apos|lt|gt);.*$" "")
                 (str/replace #"&(amp|#38);" "&")
                 (str/replace #"#.*$" "")
                 (str/replace #"[.,;]+$" "")))
       distinct))

(defn- host [address] (try (.getHost (URI. address)) (catch Exception _ nil)))

(defn kind
  "`:own` for an address of `own-hosts`, their `www.` included, of a vocabulary or of the computer itself; `:composed` for one
  a script completes when it runs (`https://a.org/${id}`), which can't be asked; `:other` for one of another site."
  [own-hosts address]
  (let [h (some-> (host address)
                  str/lower-case)]
    (cond
      (str/includes? address "${") :composed
      (and h
           (or (re-matches vocabulary address)
               (contains? (set own-hosts) (str/replace h #"^www\." ""))
               (re-matches #"localhost|127\.0\.0\.1" h)))
      :own
      :else :other)))

(defn cited
  "`{address #{file ...}}` of the addresses cited in the text files of `dirs` and in `files`, paths from `app-dir`."
  [app-dir dirs files]
  (let [extensions (into markup-extensions code-extensions)
        deployed (for [dir dirs
                       f (fs/glob (fs/path app-dir dir) "**" {:hidden true})
                       :when (and (fs/regular-file? f) (extensions (fs/extension f)))]
                   f)]
    (reduce (fn [acc [address file]] (update acc address (fnil conj (sorted-set)) file))
            (sorted-map)
            (for [f (concat deployed (map #(fs/path app-dir %) files))
                  address (addresses (fs/extension f) (slurp (str f)))]
              [address (str (fs/relativize app-dir f))]))))

(def ^:private client
  (delay (-> (HttpClient/newBuilder)
             (.connectTimeout (Duration/ofSeconds 20))
             .build)))

(defn- ask
  "`{:status :location :retry-after}` of `address`, or `{:error message}`; redirects are not followed, nor the page read."
  [address]
  (try (let [req (-> (HttpRequest/newBuilder (URI. address))
                     (.timeout (Duration/ofSeconds 20))
                     (.header "User-Agent" "Mozilla/5.0 (compatible; link-check)")
                     (.header "Accept" "text/html,*/*")
                     .build)
             ^HttpResponse resp
             (.send ^HttpClient @client req (HttpResponse$BodyHandlers/ofInputStream))
             header (fn [n] (.orElse (.firstValue (.headers resp) n) nil))]
         (.close ^java.io.InputStream (.body resp))
         {:status (.statusCode resp)
          :location (header "location")
          :retry-after (header "retry-after")})
       (catch Exception e
         {:error (or (ex-message e) (str (class e)))
          :malformed? (instance? java.net.URISyntaxException e)})))

(defn follow
  "The last response of `address`, asked with `ask`, 10 redirects at most; `:moved` is where a permanent one leads."
  [ask address]
  (loop [current address
         hops 0
         moved nil]
    (let [{:keys [status location]
           :as r}
          (ask current)
          following (when (and status (<= 300 status 399) location)
                      (try (str (.resolve (URI. current) ^String location))
                           (catch Exception _ nil)))]
      (cond
        (nil? following) (assoc r :ok? (boolean (and status (<= 200 status 299))) :moved moved)
        (= 10 hops) {:ok? false
                     :error "too many redirects"}
        ;; permanent from the address cited on: after a temporary redirect, the link is still the right one
        :else (recur following
                     (inc hops)
                     (if (and (#{301 308} status) (or (zero? hops) moved)) following moved))))))

(defn pauses
  "The seconds to wait before each new try, given the response `r`: a refusal is a 4xx or a status out of the standard, as the 999
  of LinkedIn."
  [{:keys [status malformed?]}]
  (cond
    malformed? []
    (= 429 status) [15 30 45 60]
    (and status (or (<= 400 status 499) (<= 600 status))) [5 15]
    :else [5 15 40 60]))

(defn check
  "The response of `address`, tried again until it succeeds or its `pauses` are over, `sleep` waiting some seconds."
  [ask sleep address]
  (loop [attempt 0]
    (let [{:keys [status retry-after ok?]
           :as r}
          (follow ask address)
          pause (nth (pauses r) attempt nil)
          asked (when (= 429 status)
                  (some-> retry-after
                          str/trim
                          parse-long
                          (max 1)
                          (min 60)))]
      (if (or ok? (nil? pause)) r (do (sleep (or asked pause)) (recur (inc attempt)))))))

(defn classify
  "The `results`, `{:address :ok? :moved ...}` each, split into `:failed`, `:declared` (failed, but in `ignored`) and
  `:moved`."
  [results ignored]
  (let [failed (remove :ok? results)]
    {:failed (remove #(contains? ignored (:address %)) failed)
     :declared (filter #(contains? ignored (:address %)) failed)
     :moved (filter #(and (:ok? %) (:moved %)) results)}))

(defn links
  "Asks every address to another site cited by what `app-dir` deploys: the text files of `:dirs`, and the `:files`, sources of
  a server that builds pages or reads another site. `:own-hosts` are the hosts of the project, without `www.`.
  Returns an exit code: 1 when an address not declared in `links-ignore.edn` does not answer with success, or when a
  directory to read is missing."
  [{:keys [title errorln normalln uri-str]} app-dir {:keys [dirs files own-hosts]}]
  (title "Links to other sites")
  (if-let [missing (seq (remove #(fs/exists? (fs/path app-dir %)) (concat dirs files)))]
    (do (errorln "Not found, so its links can't be checked:" (str/join ", " missing))
        build-exit-codes/invalid-state)
    (let [ignore-file (fs/path app-dir "links-ignore.edn")
          ignored (if (fs/exists? ignore-file) (edn/read-string (slurp (str ignore-file))) {})
          {:keys [other composed]} (group-by #(kind own-hosts (key %)) (cited app-dir dirs files))
          results (doall (pmap (fn [[address in]]
                                 ;; one try is enough for a site declared: it can't fail
                                 (assoc (if (contains? ignored address)
                                          (follow ask address)
                                          (check ask #(Thread/sleep (long (* 1000 %))) address))
                                        :address address
                                        :in in))
                               other))
          {:keys [failed declared moved]} (classify results ignored)
          where (fn [in]
                  (str "in "
                       (str/join ", " (take 3 in))
                       (when (< 3 (count in)) (str " and " (- (count in) 3) " more"))))
          why #(or (:status %) (:error %))]
      (normalln (count other) "links to other sites checked")
      (doseq [[address in] composed]
        (normalln "Not checked, completed by a script when it runs:" (uri-str address) (where in)))
      (doseq [{:keys [address moved in]} moved]
        (normalln "Moved for good, to update:" (uri-str address) "->" (uri-str moved) (where in)))
      (doseq [{:keys [address in]
               :as r}
              declared]
        (normalln "Declared, to check by hand:"
                  (uri-str address)
                  (why r)
                  (where in)
                  "-"
                  (get ignored address)))
      (doseq [{:keys [address in]
               :as r}
              failed]
        (errorln "Not answering:" (uri-str address) (why r) (where in)))
      (if (seq failed) build-exit-codes/general-errors build-exit-codes/ok))))
