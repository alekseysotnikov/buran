(ns buran.core-test
  (:require
    [buran.core :refer :all]
    [clojure.test :refer :all])
  (:import [com.sun.net.httpserver HttpExchange HttpHandler HttpServer]
           [java.io ByteArrayInputStream File FileOutputStream StringWriter]
           [java.net InetSocketAddress URL]
           [java.nio.charset StandardCharsets]))


(def short-feed {:info    {:feed-type "atom_1.0"
                           :title     "Feed title"}
                 :entries [{:title       "Entry title"
                            :description {:value "entry description"}}]})


(def short-feed-str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\r\n<feed xmlns=\"http://www.w3.org/2005/Atom\">\r\n  <title>Feed title</title>\r\n  <subtitle />\r\n  <entry>\r\n    <title>Entry title</title>\r\n    <author>\r\n      <name />\r\n    </author>\r\n    <summary>entry description</summary>\r\n  </entry>\r\n</feed>\r\n")


(def ^:private unicode-title (str "caf" \u00e9))


(def ^:private latin1-misdecoded-title (str "caf" \u00c3 \u00a9))


(def ^:private unicode-feed-str
  (str "<?xml version=\"1.0\"?>"
       "<feed xmlns=\"http://www.w3.org/2005/Atom\">"
       "<title>" unicode-title "</title>"
       "<entry><title>E</title></entry></feed>"))


(defn- write-http-response
  [^HttpExchange exchange content-type body]
  (let [headers (.getResponseHeaders exchange)
        bytes   (.getBytes ^String body StandardCharsets/UTF_8)]
    (when content-type
      (.set headers "Content-Type" ^String content-type))
    (.sendResponseHeaders exchange 200 (alength bytes))
    (with-open [os (.getResponseBody exchange)]
      (.write os bytes))))


(defn- with-http-server
  [path handler f]
  (let [^HttpServer server (HttpServer/create (InetSocketAddress. "127.0.0.1" 0) 0)]
    (.createContext server path
                    (reify HttpHandler
                      (handle [_ exchange]
                        (try
                          (handler exchange)
                          (finally
                            (.close ^HttpExchange exchange))))))
    (.start server)
    (try
      (f (str "http://127.0.0.1:" (.getPort (.getAddress server)) path))
      (finally
        (.stop server 0)))))


(deftest produce-feed
  (let [expected "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\r\n<feed xmlns=\"http://www.w3.org/2005/Atom\"><title>Feed title</title><subtitle /><entry><title>Entry title</title><author><name /></author><summary>entry description</summary></entry></feed>\r\n"]
    (testing "Produce the feed to various types"
      (is (= expected (produce {:feed         short-feed
                                :pretty-print false})))
      (is (instance? org.w3c.dom.Document (produce {:feed short-feed
                                                    :to   :w3cdom})))
      (is (instance? org.jdom2.Document (produce {:feed short-feed
                                                  :to   :jdom}))))
    (testing "Produce the feed to a file"
      (let [pathname "target/feed.xml"]
        (produce {:feed         short-feed
                  :to           pathname
                  :pretty-print false})
        (is (= expected (slurp pathname))))
      (let [pathname "target/feed2.xml"]
        (produce {:feed         short-feed
                  :to           (File. pathname)
                  :pretty-print false})
        (is (= expected (slurp pathname)))))))


(deftest produce-pretty-printed-feed
  (testing "Producing pretty printed feed"
    (is (= (produce short-feed)
           "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\r\n<feed xmlns=\"http://www.w3.org/2005/Atom\">\r\n  <title>Feed title</title>\r\n  <subtitle />\r\n  <entry>\r\n    <title>Entry title</title>\r\n    <author>\r\n      <name />\r\n    </author>\r\n    <summary>entry description</summary>\r\n  </entry>\r\n</feed>\r\n"))))


(deftest shrink-feed
  (is (= {:a {:aa 1}
          :b {:ba -1
              :bb 2}
          :k "abc"}
         (shrink {:a {:aa 1}
                  :b {:ba -1
                      :bb 2
                      :bc nil
                      :bd ""
                      :be []
                      :bf {}
                      :bg {:ga nil}
                      :bh [nil]
                      :bi [{}]
                      :bj [{:ja nil}]}
                  :c nil
                  :d ""
                  :e []
                  :f {}
                  :g {:ga nil}
                  :h [nil]
                  :i [{}]
                  :j [{:ja nil}]
                  :k "abc"
                  :l [{:a []}]}))))


(deftest shrink-preserves-false-and-drops-empty-sets
  (is (= {:flag   false
          :nested {:ok false}
          :items  [false 1]
          :k      "abc"}
         (shrink {:flag          false
                  :nested        {:ok false :empty nil}
                  :items         [false 1 nil "" []]
                  :empty-set     #{}
                  :set-with-nils #{nil}
                  :k             "abc"})))
  (is (= #{false 1}
         (shrink #{false 1 nil "" #{}}))))

(deftest shrink-preserves-collection-types-and-metadata
  (testing "maps preserve concrete type and metadata"
    (let [meta-map (with-meta {:a "" :b 1} {:source :test})
          shrunk   (shrink meta-map)]
      (is (= {:b 1} shrunk))
      (is (instance? clojure.lang.PersistentArrayMap shrunk))
      (is (= {:source :test} (meta shrunk))))
    (let [hash-map (into {} (map (fn [i] [(keyword (str "k" i)) (if (even? i) nil i)])
                                 (range 20)))
          expected (into {} (map (fn [i] [(keyword (str "k" i)) i])
                                 (filter odd? (range 20))))
          shrunk   (shrink hash-map)]
      (is (= expected shrunk))
      (is (instance? clojure.lang.PersistentHashMap shrunk))))
  (testing "sorted collections preserve order and type"
    (let [shrunk (shrink (sorted-map "b" "" "a" 1 "c" nil))]
      (is (= (sorted-map "a" 1) shrunk))
      (is (= ["a"] (vec (keys shrunk))))
      (is (instance? clojure.lang.PersistentTreeMap shrunk)))
    (let [shrunk (shrink (sorted-set 3 1 2))]
      (is (= #{1 2 3} shrunk))
      (is (= [1 2 3] (vec shrunk)))
      (is (instance? clojure.lang.PersistentTreeSet shrunk)))
    (let [shrunk (shrink (sorted-set "b" "" "a"))]
      (is (= #{"a" "b"} shrunk))
      (is (= ["a" "b"] (vec shrunk)))))
  (testing "vectors, sets, lists, and lazy seqs match existing behavior"
    (let [v (with-meta [1 "" nil] {:m 1})
          shrunk (shrink v)]
      (is (= [1] shrunk))
      (is (instance? clojure.lang.PersistentVector shrunk))
      (is (= {:m 1} (meta shrunk))))
    (let [s (with-meta #{1 "" nil} {:m 1})
          shrunk (shrink s)]
      (is (= #{1} shrunk))
      (is (instance? clojure.lang.PersistentHashSet shrunk))
      (is (= {:m 1} (meta shrunk))))
    (let [shrunk (shrink (list 1 "" nil 2 false))]
      (is (= '(false 2 1) shrunk))
      (is (instance? clojure.lang.PersistentList shrunk)))
    (let [shrunk (shrink (map identity [1 "" nil 2 false]))]
      (is (= '(false 2 1) shrunk))
      (is (instance? clojure.lang.PersistentList shrunk)))))

(deftest combine-feeds-test
  (is (= {:info    {:feed-type "atom_1.0"
                    :title     "Feed title"}
          :entries '({:description {:value "entry description"}
                      :title       "Entry title"}
                     {:description {:value "entry description 2"}
                      :title       "Entry title 2"})}
         (combine-feeds {:info    {:feed-type "atom_1.0"
                                   :title     "Feed title"}
                         :entries [{:title       "Entry title"
                                    :description {:value "entry description"}}]}
                        {:info    {:feed-type "atom_1.0"
                                   :title     "Feed title 2"}
                         :entries [{:title       "Entry title 2"
                                    :description {:value "entry description 2"}}]}))))


(deftest consume-from-string
  (is (= short-feed (shrink (consume short-feed-str))))
  (is (= short-feed (shrink (consume {:from short-feed-str})))))


(deftest consume-from-input-stream
  (testing "from InputStream"
    (is (= short-feed (shrink (consume {:from (ByteArrayInputStream. (.getBytes short-feed-str "UTF-8"))})))))
  (testing "from a thunk returning InputStream"
    (is (= short-feed (shrink (consume {:from #(ByteArrayInputStream. (.getBytes short-feed-str "UTF-8"))}))))))


(deftest consume-http-test
  (testing "from input stream"
    (is (= short-feed (shrink (consume-http {:from (ByteArrayInputStream. (.getBytes short-feed-str))}))))))


(deftest consume-http-file-charset-options
  (let [file (File. "target/unicode-feed.xml")]
    (with-open [out (FileOutputStream. file)]
      (.write out (.getBytes ^String unicode-feed-str StandardCharsets/UTF_8)))
    (testing "File source honors :default-encoding"
      (is (= unicode-title
             (get-in (consume-http {:from file :default-encoding "UTF-8"})
                     [:info :title])))
      (is (not= unicode-title
                (get-in (consume-http {:from file})
                        [:info :title]))))))


(deftest consume-http-url-charset-options
  (testing "URL sources honor :default-encoding"
    (with-http-server "/feed.xml"
      #(write-http-response % "application/xml" unicode-feed-str)
      (fn [url]
        (is (= unicode-title
               (get-in (consume-http {:from url :default-encoding "UTF-8"})
                       [:info :title])))
        (is (not= unicode-title
                  (get-in (consume-http {:from url})
                          [:info :title]))))))
  (testing "URL sources honor :lenient"
    (let [utf8-prolog-feed (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
                                "<feed xmlns=\"http://www.w3.org/2005/Atom\">"
                                "<title>" unicode-title "</title>"
                                "<entry><title>E</title></entry></feed>")]
      (with-http-server "/strict.xml"
        #(write-http-response % "application/xml; charset=ISO-8859-1" utf8-prolog-feed)
        (fn [url]
          (is (= unicode-title
                 (get-in (consume-http {:from url})
                         [:info :title])))
          (is (= latin1-misdecoded-title
                 (get-in (consume-http {:from url :lenient false})
                         [:info :title]))))))))


(deftest consume-http-url-headers
  (with-http-server "/header.xml"
    (fn [^HttpExchange exchange]
      (if (= "yes" (.getFirst (.getRequestHeaders exchange) "X-Test"))
        (write-http-response exchange "application/atom+xml; charset=UTF-8" short-feed-str)
        (.sendResponseHeaders exchange 400 -1)))
    (fn [url]
      (doseq [from [url (URL. url)]]
        (is (= "Feed title"
               (get-in (consume-http {:from from :headers {"X-Test" "yes"}})
                       [:info :title])))))))


(deftest consume-http-input-stream-content-type
  (let [stream       #(ByteArrayInputStream. (.getBytes ^String unicode-feed-str StandardCharsets/UTF_8))
        content-type "application/atom+xml; charset=UTF-8"]
    (testing "top-level :content-type"
      (is (= unicode-title
             (get-in (consume-http {:from (stream) :content-type content-type})
                     [:info :title]))))
    (testing "content type in :headers with keyword, string and mixed-case keys"
      (doseq [headers [{:content-type content-type}
                       {"Content-Type" content-type}
                       {"content-type" content-type}]]
        (is (= unicode-title
               (get-in (consume-http {:from (stream) :headers headers})
                       [:info :title])))))
    (testing "top-level :content-type wins over :headers"
      (is (not= unicode-title
                (get-in (consume-http {:from (stream)
                                       :content-type "application/atom+xml; charset=US-ASCII"
                                       :headers {"Content-Type" content-type}})
                        [:info :title]))))))


(deftest negative-consume-http
  (let [{:keys [error message]} (consume-http "invalid://url")]
    (is (instance? Throwable error))
    (is (= "unknown protocol: invalid" message)))
  (let [{:keys [error message]} (consume-http {:from "invalid://url"})]
    (is (instance? Throwable error))
    (is (= "unknown protocol: invalid" message))))


(deftest negative-consume
  (testing "throwable"
    (is (instance? Throwable (try
                               (consume {:throw-exception true
                                         :from            "<invalid rss>"})
                               (catch Throwable e
                                 e)))))
  (testing "map with an exception"
    (let [{:keys [error message]} (consume {:throw-exception false
                                            :from            "<invalid rss>"})]
      (is (instance? Throwable error))
      (is (string? message)))))


(deftest consume-produce-roundtrip
  (is (= short-feed (-> short-feed
                        produce
                        consume
                        shrink)))
  (is (= short-feed-str (-> short-feed-str
                            consume
                            shrink
                            produce))))


(deftest feed-description-roundtrip
  (testing "missing Atom subtitle keeps a nil description"
    (let [xml      "<?xml version=\"1.0\" encoding=\"UTF-8\"?><feed xmlns=\"http://www.w3.org/2005/Atom\"><title>T</title><entry><title>E</title></entry></feed>"
          feed     (consume xml)
          produce' (fn [feed pretty-print]
                     (produce {:feed feed :pretty-print pretty-print}))]
      (is (nil? (get-in feed [:info :description])))
      (doseq [pretty-print [false true]]
        (let [produced  (produce' feed pretty-print)
              roundtrip (consume produced)]
          (is (nil? (get-in roundtrip [:info :description])))
          (is (= produced (produce' roundtrip pretty-print)))))))
  (testing "explicit empty Atom subtitle maps to nil"
    (let [feed (consume "<?xml version=\"1.0\" encoding=\"UTF-8\"?><feed xmlns=\"http://www.w3.org/2005/Atom\"><title>T</title><subtitle></subtitle><entry><title>E</title></entry></feed>")]
      (is (nil? (get-in feed [:info :description]))))))


(deftest consume-produce-preserves-text-whitespace
  (let [atom-summary  "  entry  text\n line  "
        atom-content  "  content  text\n line  "
        rss-feed-desc "feed  desc \n here "
        rss-item-desc "  item  desc \n line  "
        atom-xml      (str "<feed xmlns=\"http://www.w3.org/2005/Atom\"><title>T</title><entry><title>E</title>"
                           "<summary>" atom-summary "</summary>"
                           "<content type=\"html\">" atom-content "</content>"
                           "</entry></feed>")
        rss-xml       (str "<rss version=\"2.0\"><channel><title>T</title><link>http://x</link>"
                           "<description>" rss-feed-desc "</description>"
                           "<item><title>E</title><description>" rss-item-desc "</description></item>"
                           "</channel></rss>")]
    (doseq [pretty-print [false true]]
      (let [feed      (consume atom-xml)
            produced  (produce {:feed feed :pretty-print pretty-print})
            roundtrip (consume produced)]
        (is (= atom-summary (-> feed :entries first :description :value)))
        (is (= atom-summary (-> roundtrip :entries first :description :value)))
        (is (= atom-content (-> feed :entries first :contents first :value)))
        (is (= atom-content (-> roundtrip :entries first :contents first :value)))
        (is (.contains ^String produced atom-summary))
        (is (.contains ^String produced atom-content)))
      (let [feed      (consume rss-xml)
            produced  (produce {:feed feed :pretty-print pretty-print})
            roundtrip (consume produced)]
        (is (= rss-feed-desc (get-in feed [:info :description])))
        (is (= rss-feed-desc (get-in roundtrip [:info :description])))
        (is (= rss-item-desc (-> feed :entries first :description :value)))
        (is (= rss-item-desc (-> roundtrip :entries first :description :value)))
        (is (.contains ^String produced rss-feed-desc))
        (is (.contains ^String produced rss-item-desc))))))


(deftest consume-produce-preserves-foreign-markup-whitespace
  (let [xml                (str "<feed xmlns=\"http://www.w3.org/2005/Atom\" xmlns:w=\"urn:w\">"
                                "<title>T</title>"
                                "<w:block>\n  <w:child/>\n</w:block>"
                                "<w:period>\n\thourly\t</w:period>"
                                "<w:mixed>a  b\n c</w:mixed>"
                                "<entry><title>E</title></entry></feed>")
        feed               (consume xml)
        expected-fragments ["<w:block xmlns:w=\"urn:w\">\n  <w:child />\n</w:block>"
                            "<w:period xmlns:w=\"urn:w\">\n\thourly\t</w:period>"
                            "<w:mixed xmlns:w=\"urn:w\">a  b\n c</w:mixed>"]]
    (doseq [pretty-print [false true]]
      (let [produced       (produce {:feed feed :pretty-print pretty-print})
            roundtrip      (consume produced)
            produced-again (produce {:feed roundtrip :pretty-print pretty-print})]
        (doseq [fragment expected-fragments]
          (is (.contains ^String produced fragment)))
        (is (= produced produced-again))))))


(deftest produce-text-fidelity-targets
  (let [xml      (str "<feed xmlns=\"http://www.w3.org/2005/Atom\" xmlns:w=\"urn:w\">"
                      "<title>T</title>"
                      "<w:period>\n\thourly\t</w:period>"
                      "<entry><title>E</title></entry></feed>")
        feed     (consume xml)
        expected (produce {:feed feed :pretty-print false})
        path     "target/text-fidelity.xml"
        file     (File. path)
        writer   (StringWriter.)]
    (produce {:feed feed :to path :pretty-print false})
    (is (= expected (slurp path)))
    (produce {:feed feed :to file :pretty-print false})
    (is (= expected (slurp file)))
    (produce {:feed feed :to writer :pretty-print false})
    (is (= expected (str writer)))))


(def real-feed '{:info    {:description    "most recent 30 from stackoverflow.com"
                           :feed-type      "atom_1.0"
                           :link           "https://stackoverflow.com/questions/tagged/?tagnames=clojure&sort=active"
                           :links          ({:href   "https://stackoverflow.com/feeds/tag?tagnames=clojure"
                                             :length 0
                                             :rel    "self"
                                             :type   "application/atom+xml"}
                                            {:href   "https://stackoverflow.com/questions/tagged/?tagnames=clojure&sort=active"
                                             :length 0
                                             :rel    "alternate"
                                             :type   "text/html"})
                           :published-date #inst "2020-02-22T16:12:21.000-00:00"
                           :title          "Active questions tagged clojure - Stack Overflow"
                           :uri            "https://stackoverflow.com/feeds/tag?tagnames=clojure"}
                 :entries [{:author         "Jim"
                            :authors        ({:name "Jim"
                                              :uri  "https://stackoverflow.com/users/5673289"})
                            :categories     ({:name         "bidi"
                                              :taxonomy-uri "https://stackoverflow.com/tags"}
                                             {:name         "ring"
                                              :taxonomy-uri "https://stackoverflow.com/tags"}
                                             {:name         "clojure"
                                              :taxonomy-uri "https://stackoverflow.com/tags"}
                                             {:name         "server"
                                              :taxonomy-uri "https://stackoverflow.com/tags"}
                                             {:name         "web"
                                              :taxonomy-uri "https://stackoverflow.com/tags"})
                            :description    {:type  "html"
                                             :value "I am learning Clojure for the web..."}
                            :link           "https://stackoverflow.com/questions/60234899/simple-web-app-of-bidi-ring-and-lein-gives-a-500-error"
                            :links          ({:href   "https://stackoverflow.com/questions/60234899/simple-web-app-of-bidi-ring-and-lein-gives-a-500-error"
                                              :length 0
                                              :rel    "alternate"})
                            :published-date #inst "2020-02-15T00:05:23.000-00:00"
                            :title          "Simple web app of Bidi, Ring and Lein gives a 500 error"
                            :updated-date   #inst "2020-02-15T00:47:32.000-00:00"
                            :uri            "https://stackoverflow.com/q/60234899"}

                           {:author         "Bob"
                            :authors        ({:name "Bob"
                                              :uri  "https://stackoverflow.com/users/5440125"})
                            :categories     ({:name         "cider"
                                              :taxonomy-uri "https://stackoverflow.com/tags"}
                                             {:name         "clojure"
                                              :taxonomy-uri "https://stackoverflow.com/tags"})
                            :description    {:type  "html"
                                             :value "The default cider-test-report reporter is ..."}
                            :link           "https://stackoverflow.com/questions/60235197/how-to-use-the-eftest-library-with-cider-test-report"
                            :links          ({:href   "https://stackoverflow.com/questions/60235197/how-to-use-the-eftest-library-with-cider-test-report"
                                              :length 0
                                              :rel    "alternate"})
                            :published-date #inst "2020-02-15T01:08:30.000-00:00"
                            :title          "How to use the eftest library with cider-test-report?"
                            :updated-date   #inst "2020-02-15T01:08:30.000-00:00"
                            :uri            "https://stackoverflow.com/q/60235197"}
                           {:author         "Bob"
                            :authors        ({:name "Bob"
                                              :uri  "https://stackoverflow.com/users/5440125"})
                            :categories     ({:name         "clojure"
                                              :taxonomy-uri "https://stackoverflow.com/tags"}
                                             {:name         "regex"
                                              :taxonomy-uri "https://stackoverflow.com/tags"})
                            :description    {:type  "html"
                                             :value "Suppose I want to unmap all the namespaces..."}
                            :link           "https://stackoverflow.com/questions/60243053/how-to-return-namespaces-by-regex-in-clojure"
                            :enclosures     [{:url    "https://someurl"
                                              :type   "png"
                                              :length 0}]
                            :links          ({:href   "https://someurl"
                                              :length 0
                                              :rel    "enclosure"
                                              :type   "png"}
                                             {:href   "https://stackoverflow.com/questions/60243053/how-to-return-namespaces-by-regex-in-clojure"
                                              :length 0
                                              :rel    "alternate"})
                            :published-date #inst "2020-02-15T20:56:55.000-00:00"
                            :title          "How to return namespaces by regex in clojure?"
                            :updated-date   #inst "2020-02-15T23:34:26.000-00:00"
                            :uri            "https://stackoverflow.com/q/60243053"}]})


(deftest real-feed-roundtrip
  (is (= real-feed (-> real-feed
                       produce
                       consume
                       shrink
                       produce
                       consume
                       shrink))))


(deftest empty-rss-description-roundtrip
  (let [xml      (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
                      "<rss version=\"2.0\"><channel>"
                      "<title>Feed title</title>"
                      "<link>https://example.com</link>"
                      "<description></description>"
                      "<item><title>Entry title</title>"
                      "<description>Entry description</description></item>"
                      "</channel></rss>")
        parsed   (consume xml)
        produced (produce {:feed            parsed
                           :pretty-print    false
                           :throw-exception true})
        reparsed (consume produced)]
    (is (nil? (get-in parsed [:info :description])))
    (is (string? produced))
    (is (nil? (get-in reparsed [:info :description])))
    (is (= parsed reparsed))))


(deftest feed-utilities
  (is (= 2 (count (:entries (filter-entries #(= "Bob" (:author %)) real-feed)))))
  (is (= ["Bob" "Bob" "Jim"] (->> (sort-entries-by :author real-feed)
                                  :entries
                                  (map :author)))))


(def foreign-markup-feed-str
  (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
       "<feed xmlns=\"http://www.w3.org/2005/Atom\" xmlns:foo=\"urn:foo\" xmlns:xlink=\"http://www.w3.org/1999/xlink\">"
       "<title>Feed</title>"
       "<foo:feed-extra foo:a=\"1\">hello</foo:feed-extra>"
       "<entry><title>Entry</title>"
       "<foo:entry-extra xlink:href=\"http://example.com\">"
       "before<foo:child>inside</foo:child>after<!-- comment --><![CDATA[cdata<text>]]>"
       "</foo:entry-extra>"
       "<foo:empty/>"
       "<group xmlns=\"urn:grp\"><inner>hi</inner></group>"
       "</entry></feed>"))


(def expected-feed-foreign-markup
  [[:foo/feed-extra {:foo/a "1" :xmlns/foo "urn:foo"} "hello"]])


(def expected-entry-foreign-markup
  [[:foo/entry-extra {:xlink/href  "http://example.com"
                      :xmlns/foo   "urn:foo"
                      :xmlns/xlink "http://www.w3.org/1999/xlink"}
    "before"
    [:foo/child {} "inside"]
    "after"
    [:!-- " comment "]
    "cdata<text>"]
   [:foo/empty {:xmlns/foo "urn:foo"}]
   [:group {:xmlns "urn:grp"} [:inner {} "hi"]]])


(deftest foreign-markup-convert
  (testing "consume converts feed and entry foreign markup to Hiccup"
    (let [parsed (consume foreign-markup-feed-str)]
      (is (= expected-feed-foreign-markup (:foreign-markup parsed)))
      (is (= expected-entry-foreign-markup
             (:foreign-markup (first (:entries parsed)))))))
  (testing "produce converts Hiccup back and round-trips"
    (let [parsed   (consume foreign-markup-feed-str)
          reparsed (consume (produce {:feed         parsed
                                      :pretty-print false}))]
      (is (= expected-feed-foreign-markup (:foreign-markup reparsed)))
      (is (= expected-entry-foreign-markup
             (:foreign-markup (first (:entries reparsed)))))))
  (testing "consume preserves whitespace text nodes exactly"
    (let [xml    (str "<feed xmlns=\"http://www.w3.org/2005/Atom\" xmlns:w=\"urn:w\">"
                      "<title>T</title><entry><title>E</title>"
                      "<w:block>\n  <w:child/>\n</w:block>"
                      "</entry></feed>")
          parsed (consume xml)]
      (is (= [[:w/block {:xmlns/w "urn:w"} "\n  " [:w/child {}] "\n"]]
             (:foreign-markup (first (:entries parsed))))))))


(deftest foreign-markup-dropped-content
  (let [xml    (str "<feed xmlns=\"http://www.w3.org/2005/Atom\" xmlns:w=\"urn:w\">"
                    "<title>T</title><entry><title>E</title>"
                    "<w:block><?pi data?><w:child/></w:block>"
                    "</entry></feed>")
        parsed (consume xml)]
    (is (= [[:w/block {:xmlns/w "urn:w"} [:w/child {}]]]
           (:foreign-markup (first (:entries parsed)))))))


(deftest foreign-markup-produce
  (let [feed-with #(hash-map :info           {:feed-type "atom_1.0"
                                              :title     "Feed"}
                             :entries        []
                             :foreign-markup %)]
    (testing "nil and empty vector mean no foreign markup"
      (doseq [value [nil []]]
        (is (nil? (:foreign-markup
                    (consume (produce {:feed (feed-with value)})))))))
    (testing "attrs map is optional in Hiccup forms"
      (let [parsed (consume (produce {:feed (feed-with [[:plain "text"]
                                                        [:empty]])}))]
        (is (= [[:plain {} "text"] [:empty {}]]
               (:foreign-markup parsed)))))
    (testing "attribute values are coerced and nil values omitted"
      (let [parsed (consume (produce {:feed (feed-with [[:plain {:a nil
                                                                 :b 1
                                                                 :c true}]])}))]
        (is (= [[:plain {:b "1" :c "true"}]]
               (:foreign-markup parsed)))))
    (testing "Hiccup comments and mixed content"
      (let [form   [[:block {} "a" [:!-- " note "] "b"]]
            parsed (consume (produce {:feed         (feed-with form)
                                      :pretty-print false}))]
        (is (= form (:foreign-markup parsed)))))))


(deftest foreign-markup-after-shrink
  (let [shrunk (shrink {:foreign-markup [[:plain {} "text"] [:empty {}]]})]
    (is (= {:foreign-markup [[:plain "text"] [:empty]]} shrunk))
    (let [parsed (consume (produce {:feed {:info           {:feed-type "atom_1.0"
                                                            :title     "Feed"}
                                           :entries        []
                                           :foreign-markup (:foreign-markup shrunk)}}))]
      (is (= [[:plain {} "text"] [:empty {}]]
             (:foreign-markup parsed))))))


(deftest foreign-markup-validation
  (let [feed-with #(hash-map :info           {:feed-type "atom_1.0"
                                              :title     "Feed"}
                             :entries        []
                             :foreign-markup %)]
    (testing "malformed foreign markup fails fast"
      (doseq [value [[:plain {} "text"]
                     [["plain" {} "text"]]
                     [[:plain {:x [1 2]}]]
                     [[:foo/bar {} "text"]]
                     [[:plain {:foo/attr "v"}]]
                     [[:!-- "top-level comment"]]]]
        (is (thrown? clojure.lang.ExceptionInfo
                     (produce {:feed            (feed-with value)
                               :throw-exception true})))
        (let [{:keys [error message]} (produce {:feed (feed-with value)})]
          (is (instance? Throwable error))
          (is (string? message)))))))

(defn- atom-feed-with-links [links]
  (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
       "<feed xmlns=\"http://www.w3.org/2005/Atom\">"
       "<title>Feed</title>"
       "<id>urn:feed</id>"
       "<updated>2020-01-01T00:00:00Z</updated>"
       links
       "</feed>"))


(deftest atom-self-link-normalization
  (let [self-url      "https://example.com/feed.atom"
        alternate-url "https://example.com/"
        self-link     (str "<link rel=\"self\" href=\"" self-url "\"/>")
        alt-link      (str "<link rel=\"alternate\" href=\"" alternate-url "\"/>")]
    (testing "self and alternate links keep first alternate as feed link"
      (let [parsed (consume (atom-feed-with-links (str self-link alt-link)))]
        (is (= alternate-url (get-in parsed [:info :link])))
        (is (= #{self-url alternate-url}
               (set (map :href (get-in parsed [:info :links])))))
        (is (= #{"self" "alternate"}
               (set (map :rel (get-in parsed [:info :links])))))))
    (testing "self link without alternate leaves feed link nil"
      (let [parsed (consume (atom-feed-with-links self-link))]
        (is (nil? (get-in parsed [:info :link])))
        (is (= [self-url] (map :href (get-in parsed [:info :links]))))))
    (testing "alternate link without self is still used as feed link"
      (let [parsed (consume (atom-feed-with-links alt-link))]
        (is (= alternate-url (get-in parsed [:info :link])))))))


(defn- atom-feed-with-namespaces [extra-namespaces]
  (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
       "<feed xmlns=\"http://www.w3.org/2005/Atom\""
       (apply str (for [i (range extra-namespaces)]
                    (format " xmlns:n%d=\"urn:example:%d\"" i i)))
       ">"
       "<title>Feed</title>"
       "<id>urn:feed</id>"
       "<updated>2020-01-01T00:00:00Z</updated>"
       "</feed>"))


(deftest namespace-limit
  (testing "feed at the default namespace limit parses"
    (is (= "Feed" (get-in (consume (atom-feed-with-namespaces 99))
                          [:info :title]))))
  (testing "feed over the default namespace limit returns an error map"
    (let [result (consume (atom-feed-with-namespaces 100))]
      (is (instance? Throwable (:error result)))
      (is (re-find #"more than 100 distinct namespaces" (:message result)))))
  (testing "feed over the default namespace limit throws when requested"
    (is (thrown-with-msg? Exception
                          #"more than 100 distinct namespaces"
                          (consume {:from            (atom-feed-with-namespaces 100)
                                    :throw-exception true})))))


(deftest xml-healer-dos-regression
  (let [xml        (str "<?xml version=\"1.0\"?>"
                        "<rss version=\"2.0\"><channel>"
                        "<title>x</title>"
                        "<item><description>x<"
                        (apply str (repeat 400000 "["))
                        "</description></item>"
                        "</channel></rss>")
        start      (System/nanoTime)
        _          (consume xml)
        elapsed-ms (/ (- (System/nanoTime) start) 1e6)]
    (is (< elapsed-ms 5000)
        (str "XML healing took " elapsed-ms " ms"))))


(def ^:private doctype-feed-str
  (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
       "<!DOCTYPE feed>"
       "<feed xmlns=\"http://www.w3.org/2005/Atom\">"
       "<title>Feed</title>"
       "<id>urn:feed</id>"
       "<updated>2020-01-01T00:00:00Z</updated>"
       "</feed>"))


(deftest allow-doctypes-isolation
  (doseq [_ (range 2)]
    (testing "DOCTYPE is rejected when doctypes are not allowed"
      (let [result (consume {:from doctype-feed-str :allow-doctypes false})]
        (is (instance? Throwable (:error result)))))
    (testing "DOCTYPE is accepted when doctypes are allowed"
      (is (= "Feed"
             (get-in (consume {:from            doctype-feed-str
                               :allow-doctypes  true
                               :throw-exception true})
                     [:info :title]))))))


(deftest compact-timezone-offset
  (let [xml    (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
                    "<feed xmlns=\"http://www.w3.org/2005/Atom\">"
                    "<title>Feed</title><id>urn:feed</id>"
                    "<entry><title>Entry</title>"
                    "<updated>2005-07-19T17:00:42+0230</updated>"
                    "</entry></feed>")
        parsed (consume xml)]
    (is (= #inst "2005-07-19T14:30:42.000-00:00"
           (-> parsed :entries first :updated-date)))))


(deftest rfc822-english-dates-with-non-us-locale
  (let [rss-with-date #(str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
                            "<rss version=\"2.0\"><channel><title>Feed</title>"
                            "<item><title>Entry</title>"
                            "<pubDate>" % "</pubDate></item></channel></rss>")
        expected       #inst "1970-01-01T00:00:02.000-00:00"]
    (testing "English RFC 822 date falls back to US locale"
      (is (= expected
             (-> (consume {:from   (rss-with-date "Thu, 01 Jan 1970 00:00:02 GMT")
                           :locale java.util.Locale/ITALIAN})
                 :entries first :published-date))))
    (testing "localized RFC 822 date still parses with given locale"
      (is (= expected
             (-> (consume {:from   (rss-with-date "gio, 01 gen 1970 00:00:02 GMT")
                           :locale java.util.Locale/ITALIAN})
                 :entries first :published-date))))))


(deftest atom-03-base64-content-whitespace
  (let [xml    (str "<?xml version=\"1.0\" encoding=\"utf-8\"?>\n"
                    "<feed version=\"0.3\" xmlns=\"http://purl.org/atom/ns#\">\n"
                    "<title>Feed</title>\n"
                    "<modified>2000-01-01T00:00:00Z</modified>\n"
                    "<entry><title>Entry</title><id>urn:entry</id>\n"
                    "<issued>2000-01-01T00:00:00Z</issued>\n"
                    "<modified>2000-01-01T00:00:00Z</modified>\n"
                    "<content type=\"text/html\" mode=\"base64\">\n"
                    "      RXhhbXBs\n      ZSA8Yj5B\n      dG9tPC9i\n      Pg==\n"
                    "</content></entry></feed>\n")
        parsed (consume xml)]
    (is (= "Example <b>Atom</b>"
           (-> parsed :entries first :contents first :value)))))


(deftest consume-http-user-agent-default-and-override
  (let [seen (atom [])]
    (with-http-server
      "/ua.xml"
      (fn [^HttpExchange exchange]
        (swap! seen conj (.getFirst (.getRequestHeaders exchange) "User-Agent"))
        (write-http-response exchange "application/atom+xml; charset=UTF-8"
                             short-feed-str))
      (fn [url]
        (testing "default User-Agent is buran"
          (is (= "Feed title"
                 (get-in (consume-http url) [:info :title]))))
        (testing "custom User-Agent overrides default"
          (is (= "Feed title"
                 (get-in (consume-http {:from    url
                                        :headers {"User-Agent" "custom-test-agent"}})
                         [:info :title]))))
        (is (= ["buran" "custom-test-agent"] @seen))))))


(deftest validate-option-is-accepted-no-op
  (doseq [validate [false true]]
    (is (= "Feed title"
           (get-in (consume {:from            short-feed-str
                             :validate        validate
                             :throw-exception true})
                   [:info :title])))))


(deftest consume-throw-exception-carries-parse-error-category
  (let [e (try
            (consume {:from            "<invalid rss>"
                      :throw-exception true})
            (catch Throwable t t))]
    (is (= :buran/parse-error (:type (ex-data e))))
    (is (instance? Throwable (.getCause e)))
    (is (.startsWith (.getMessage e) "Invalid XML:"))))


(deftest produce-throw-exception-carries-generate-error-category
  (let [e (try
            (produce {:feed            {:info {}}
                      :throw-exception true})
            (catch Throwable t t))]
    (is (= :buran/generate-error (:type (ex-data e))))
    (is (= "Feed type cannot be null" (.getMessage e)))))


(deftest produce-invalid-hiccup-keeps-data-category
  (let [e (try
            (produce {:feed            {:info            {:feed-type "atom_1.0"
                                                          :title     "Feed"}
                                        :entries         []
                                        :foreign-markup [:plain {} "text"]}
                      :throw-exception true})
            (catch Throwable t t))]
    (is (= :buran.data/invalid-hiccup (:type (ex-data e))))
    (is (= "Hiccup form must be a vector" (.getMessage e)))))
