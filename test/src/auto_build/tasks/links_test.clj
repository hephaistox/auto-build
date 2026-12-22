(ns auto-build.tasks.links-test
  (:require
   [auto-build.os.exit-codes :as build-exit-codes]
   [auto-build.tasks.links   :as sut]
   [babashka.fs              :as fs]
   [clojure.string           :as str]
   [clojure.test             :refer [deftest is testing]]))

(deftest addresses-test
  (testing
    "REQ-MNT-025 every address of a page, once, without its fragment nor the punctuation around it"
    (is
     (= ["https://a.org/x?b=1&c=2"
         "https://b.org/l'ami"
         "https://c.org/1.png"
         "https://c.org/2.png"
         "https://d.org/"
         "https://e.org/"
         "https://f.org"]
        (sut/addresses
         "html"
         (str
          "<a href=\"https://a.org/x?b=1&amp;c=2#top\">A</a><a href='https://a.org/x?b=1&c=2'>A</a>"
          "<a href=\"https://b.org/l'ami\">B</a>"
          "<img srcset=\"https://c.org/1.png 1x, https://c.org/2.png 2x\">"
          "<i data-x=\"{&quot;u&quot;:&quot;https://d.org/&quot;}\"></i>"
          "<script type=\"application/ld+json\">{\"url\":\"https://e.org/\"}</script>"
          "<p>See https://f.org.</p>")))))
  (testing "REQ-MNT-025 the addresses of a sitemap"
    (is (= ["https://a.org/"] (sut/addresses "xml" "<loc>https://a.org/</loc>"))))
  (testing
    "REQ-MNT-025 only the quoted and url(...) ones of a stylesheet, a script or a server source"
    (is (= ["https://a.org/f.woff2"]
           (sut/addresses "css"
                          "/* https://licence.org */ @font-face{src:url(https://a.org/f.woff2)}")))
    (is (= ["https://a.org/" "https://b.org/${id}"]
           (sut/addresses
            "js"
            "// https://doc.org\nfetch('https://a.org/'); fetch(`https://b.org/${id}`)")))
    (is (= ["https://a.org/x"]
           (sut/addresses "clj" ";; https://doc.org\n(def url \"https://a.org/x\")")))
    (is (= ["https://a.org/" "https://b.org/"]
           (sut/addresses "clj" "\"<a href=\\\"https://a.org/\\\"><a href='https://b.org/'>\""))
        "an address in the HTML a server writes, its quotes escaped")))

(deftest kind-test
  (testing "REQ-MNT-025 the project's own addresses and the vocabularies are not asked"
    (is (= [:own :own :other :other :own :own :other :own :composed]
           (map #(sut/kind ["mine.fr"] %)
                ["https://mine.fr/a"
                 "https://www.mine.fr/a"
                 "https://app.mine.fr/"
                 "https://notmine.fr/"
                 "http://www.w3.org/2000/svg"
                 "https://schema.org"
                 "https://www.w3.org/TR/WCAG22/"
                 "http://localhost:3000/"
                 "https://a.org/${id}"]))))
  (testing "REQ-MNT-025 an address that can't be read is asked, so it fails, not skipped"
    (is (= :other (sut/kind ["mine.fr"] "https://a b|.org/")))))

(deftest cited-test
  (testing "REQ-MNT-025 each address once, with the files citing it, fonts and images not read"
    (let [dir (fs/create-temp-dir)]
      (fs/create-dirs (fs/path dir "public" "sub"))
      (spit (str (fs/path dir "public" "a.html")) "<a href=\"https://a.org/\">")
      (spit (str (fs/path dir "public" "sub" "b.html")) "<a href=\"https://a.org/#x\">")
      (spit (str (fs/path dir "public" "c.png")) "https://image.org/")
      (spit (str (fs/path dir "server.clj")) "\"https://s.org/\"")
      (is (= {"https://a.org/" #{"public/a.html" "public/sub/b.html"}
              "https://s.org/" #{"server.clj"}}
             (sut/cited dir ["public"] ["server.clj"]))))))

(deftest follow-test
  (let [site {"https://a.org/old" {:status 301
                                   :location "/new"}
              "https://a.org/new" {:status 200}
              "https://a.org/tmp" {:status 302
                                   :location "https://a.org/old"}
              "https://a.org/loop" {:status 302
                                    :location "https://a.org/loop"}
              "https://a.org/gone" {:status 301
                                    :location "https://a.org/404"}}
        ask #(get site % {:status 404})]
    (testing "REQ-MNT-025 redirects are followed, a permanent one is told"
      (is (= [true "https://a.org/new"] ((juxt :ok? :moved) (sut/follow ask "https://a.org/old"))))
      (is (= [true nil] ((juxt :ok? :moved) (sut/follow ask "https://a.org/tmp")))
          "the address cited is still the right one"))
    (testing "REQ-MNT-025 a redirect to a dead page, or without end, fails"
      (is (= [false 404] ((juxt :ok? :status) (sut/follow ask "https://a.org/gone"))))
      (is (= [false "too many redirects"]
             ((juxt :ok? :error) (sut/follow ask "https://a.org/loop")))))))

(defn- checked
  "`[ok? seconds-waited]` of an address giving `responses` in turn, the last one for ever."
  [& responses]
  (let [left (atom responses)
        waited (atom [])
        ask (fn [_]
              (let [r (first @left)]
                (when (next @left) (swap! left next))
                r))]
    [(:ok? (sut/check ask #(swap! waited conj %) "https://a.org/")) @waited]))

(deftest check-test
  (testing "REQ-MNT-025 a success is not asked again" (is (= [true []] (checked {:status 200}))))
  (testing "REQ-MNT-025 a site not answering is tried again for two minutes"
    (is (= [true [5 15]] (checked {:error "timeout"} {:status 503} {:status 200})))
    (is (= [false [5 15 40 60]] (checked {:error "timeout"}))))
  (testing "REQ-MNT-025 a refusal is tried again twice"
    (is (= [false [5 15]] (checked {:status 404})))
    (is (= [false [5 15]] (checked {:status 999}))))
  (testing "REQ-MNT-025 an address badly written is not tried again"
    (is (= [false []]
           (checked {:error "Illegal character"
                     :malformed? true}))))
  (testing "REQ-MNT-025 a limit of requests waits what the site asks for, 60 s at most"
    (is (= [true [7 60 45]]
           (checked {:status 429
                     :retry-after "7"}
                    {:status 429
                     :retry-after "3600"}
                    {:status 429
                     :retry-after "Wed, 21 Oct 2026 07:28:00 GMT"}
                    {:status 200})))))

(deftest classify-test
  (testing "REQ-MNT-025 a site declared is told, not failed on; a moved link does not fail"
    (is (= {:failed ["dead"]
            :declared ["robots"]
            :moved ["moved"]}
           (update-vals (sut/classify [{:address "ok"
                                        :ok? true}
                                       {:address "dead"
                                        :ok? false}
                                       {:address "robots"
                                        :ok? false}
                                       {:address "moved"
                                        :ok? true
                                        :moved "there"}]
                                      {"robots" "refuses robots"
                                       "ok" "answers now"})
                        #(map :address %))))))

(deftest links-test
  (let [dir (fs/create-temp-dir)
        said (atom [])
        say (fn [& xs] (swap! said conj (str/join " " xs)))
        printers {:title say
                  :normalln say
                  :errorln say
                  :uri-str identity}]
    (testing "REQ-MNT-025 a directory not found fails: nothing would be checked"
      (is (= build-exit-codes/invalid-state (sut/links printers dir {:dirs ["public"]})))
      (is (str/includes? (last @said) "public")))
    (testing "REQ-MNT-025 without any link to another site, it succeeds"
      (fs/create-dirs (fs/path dir "public"))
      (spit (str (fs/path dir "public" "a.html")) "<a href=\"https://mine.fr/\">")
      (is (= build-exit-codes/ok
             (sut/links printers
                        dir
                        {:dirs ["public"]
                         :own-hosts ["mine.fr"]})))
      (is (= "0 links to other sites checked" (last @said))))))
