(ns buran.differential-test
  (:require [buran.core :as current]
            [buran.oracle.core :as oracle]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer :all])
  (:import [com.sun.net.httpserver HttpExchange HttpHandler HttpServer]
           [java.io ByteArrayInputStream File Reader StringReader]
           [java.net InetSocketAddress URL]
           [java.nio.charset StandardCharsets]
           [java.util Date Locale TimeZone]
           [javax.xml.parsers DocumentBuilderFactory]
           [org.jdom2 Document]
           [org.jdom2.input SAXBuilder]
           [org.xml.sax InputSource]))

(def ^:private feed-types
  ["atom_0.3" "atom_1.0"
   "rss_0.9" "rss_0.91N" "rss_0.91U"
   "rss_0.92" "rss_0.93" "rss_0.94"
   "rss_1.0" "rss_2.0"])

(def ^:private short-feed-str
  (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\r\n"
       "<feed xmlns=\"http://www.w3.org/2005/Atom\">\r\n"
       "  <title>Feed title</title>\r\n"
       "  <subtitle />\r\n"
       "  <entry>\r\n"
       "    <title>Entry title</title>\r\n"
       "    <author>\r\n"
       "      <name />\r\n"
       "    </author>\r\n"
       "    <summary>entry description</summary>\r\n"
       "  </entry>\r\n"
       "</feed>\r\n"))

(defn- with-pinned-defaults [f]
  (let [original-time-zone (TimeZone/getDefault)
        original-locale    (Locale/getDefault)]
    (try
      (TimeZone/setDefault (TimeZone/getTimeZone "UTC"))
      (Locale/setDefault (Locale/US))
      (f)
      (finally
        (TimeZone/setDefault original-time-zone)
        (Locale/setDefault original-locale)))))

(use-fixtures :each with-pinned-defaults)

(defn- fixture-files []
  (->> (.listFiles (io/file "test/buran/fixtures"))
       (filter #(.endsWith (.getName ^File %) ".xml"))
       (sort-by #(.getName ^File %))))

(defn- normalize-outcome [x]
  (if (and (map? x)
           (contains? x :message)
           (instance? Throwable (:error x)))
    {:error-message (:message x)}
    x))

(defn- outcome [f]
  (try
    (normalize-outcome (f))
    (catch Throwable t
      {:thrown-message (.getMessage t)})))

(defn- brief [x]
  (cond
    (string? x) (str "string[" (count x) "] "
                     (pr-str (subs x 0 (min 80 (count x)))))
    (map? x)    (str "map[" (count x) "] keys "
                     (pr-str (sort (map str (keys x)))))
    (sequential? x) (str (class x) " count " (count x))
    :else       (pr-str x)))

(defn- assert-parity [label oracle-outcome current-outcome]
  (is (= oracle-outcome current-outcome)
      (str label " oracle=" (brief oracle-outcome)
           " current=" (brief current-outcome))))

(defn- consume-both [label options]
  (assert-parity label
                 (outcome #(oracle/consume options))
                 (outcome #(current/consume options))))

(deftest differential-fixture-parsing
  (doseq [^File fixture (fixture-files)]
    (consume-both (str "parse " (.getName fixture))
                  {:from            (slurp fixture)
                   :throw-exception true})))

(deftest differential-fixture-production
  (doseq [^File fixture (fixture-files)]
    (let [parsed (oracle/consume {:from            (slurp fixture)
                                  :throw-exception true})]
      (doseq [feed-type feed-types
              pretty?   [false true]]
        (let [feed   (assoc-in parsed [:info :feed-type] feed-type)
              label  (str "produce " (.getName fixture) " " feed-type
                          " pretty=" pretty?)
              options {:feed            feed
                       :pretty-print    pretty?
                       :throw-exception true}]
          (assert-parity label
                         (outcome #(oracle/produce options))
                         (outcome #(current/produce options))))))))

(defn- xml-bytes [xml]
  (.getBytes ^String xml StandardCharsets/UTF_8))

(defn- jdom-document [xml]
  (.build (SAXBuilder.) (StringReader. ^String xml)))

(defn- w3c-dom-document [xml]
  (let [^DocumentBuilderFactory factory (DocumentBuilderFactory/newInstance)]
    (.parse (.newDocumentBuilder factory)
            (InputSource. (StringReader. ^String xml)))))

(deftest differential-input-matrix
  (let [file (File/createTempFile "buran-diff-input" ".xml")]
    (.deleteOnExit file)
    (spit file short-feed-str :encoding "UTF-8")
    (let [cases
          [["String"        #(identity short-feed-str)]
           ["File"          #(identity file)]
           ["Reader"        #(StringReader. ^String short-feed-str)]
           ["InputStream"   #(ByteArrayInputStream. (xml-bytes short-feed-str))]
           ["W3C DOM"       #(w3c-dom-document short-feed-str)]
           ["JDOM2"         #(jdom-document short-feed-str)]
           ["SAX InputSource" #(InputSource. (StringReader. ^String short-feed-str))]
           ["thunk String"  #(fn [] short-feed-str)]
           ["thunk InputStream"
            #(fn [] (ByteArrayInputStream. (xml-bytes short-feed-str)))]]]
      (doseq [[label make-input] cases]
        (assert-parity label
                       (outcome #(oracle/consume {:from            (make-input)
                                                  :throw-exception true}))
                       (outcome #(current/consume {:from            (make-input)
                                                   :throw-exception true})))))))

(deftest differential-options
  (testing "validate option is accepted"
    (doseq [validate [false true]]
      (consume-both (str "validate=" validate)
                    {:from            short-feed-str
                     :validate        validate
                     :throw-exception true})))
  (testing "allow-doctypes option"
    (let [doctype-feed (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
                            "<!DOCTYPE feed>"
                            "<feed xmlns=\"http://www.w3.org/2005/Atom\">"
                            "<title>Feed</title><id>urn:feed</id>"
                            "<updated>2020-01-01T00:00:00Z</updated></feed>")]
      (doseq [allow? [false true]]
        (consume-both (str "allow-doctypes=" allow?)
                      {:from           doctype-feed
                       :allow-doctypes allow?
                       :throw-exception true}))))
  (testing "xml-healer-on option"
    (let [leading-comment (str "<!-- leading comment -->\n" short-feed-str)]
      (doseq [healer? [false true]]
        (consume-both (str "xml-healer-on=" healer?)
                      {:from          leading-comment
                       :xml-healer-on healer?
                       :throw-exception true}))))
  (testing "locale option"
    (let [rss (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
                   "<rss version=\"2.0\"><channel>"
                   "<title>Feed</title><link>http://example.com/</link>"
                   "<description>Desc</description>"
                   "<item><title>Item</title>"
                   "<pubDate>gio, 01 gen 1970 00:00:02 GMT</pubDate>"
                   "</item></channel></rss>")]
      (consume-both "locale=IT"
                    {:from            rss
                     :locale          Locale/ITALIAN
                     :throw-exception true}))))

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

(deftest differential-http
  (let [requests (atom [])]
    (with-http-server
      "/feed.xml"
      (fn [^HttpExchange exchange]
        (swap! requests conj {"x-test"     (.getFirst (.getRequestHeaders exchange) "X-Test")
                              "user-agent" (.getFirst (.getRequestHeaders exchange) "User-Agent")})
        (write-http-response exchange "application/atom+xml; charset=UTF-8"
                             short-feed-str))
      (fn [url]
        (testing "URL string with custom headers"
          (assert-parity "http url string"
                         (outcome #(oracle/consume-http {:from url
                                                         :headers {"X-Test" "yes"}}))
                         (outcome #(current/consume-http {:from url
                                                          :headers {"X-Test" "yes"}}))))
        (testing "URL object with custom User-Agent"
          (assert-parity "http url object"
                         (outcome #(oracle/consume-http {:from    (URL. url)
                                                         :headers {"User-Agent" "custom-test-agent"
                                                                   "X-Test"       "yes"}}))
                         (outcome #(current/consume-http {:from    (URL. url)
                                                          :headers {"User-Agent" "custom-test-agent"
                                                                    "X-Test"       "yes"}}))))
        (let [seen @requests]
          (is (= 4 (count seen)))
          (is (every? #(= "yes" (get % "x-test")) seen))
          (is (every? #(seq (get % "user-agent")) seen))
          (is (= 2 (count (filter #(= "custom-test-agent"
                                      (get % "user-agent"))
                                  seen))))))))
  (testing "InputStream with content type"
    (assert-parity "http input stream content type"
                   (outcome #(oracle/consume-http
                              {:from         (ByteArrayInputStream.
                                              (xml-bytes short-feed-str))
                               :content-type "application/atom+xml; charset=UTF-8"}))
                   (outcome #(current/consume-http
                              {:from         (ByteArrayInputStream.
                                              (xml-bytes short-feed-str))
                               :content-type "application/atom+xml; charset=UTF-8"}))))
  (testing "File default encoding"
    (let [file (File/createTempFile "buran-diff-http" ".xml")]
      (.deleteOnExit file)
      (spit file short-feed-str :encoding "UTF-8")
      (assert-parity "http file default encoding"
                     (outcome #(oracle/consume-http {:from file}))
                     (outcome #(current/consume-http {:from file})))
      (assert-parity "http file UTF-8 encoding"
                     (outcome #(oracle/consume-http {:from             file
                                                     :default-encoding "UTF-8"}))
                     (outcome #(current/consume-http {:from             file
                                                      :default-encoding "UTF-8"}))))))

(deftest differential-engine-errors
  (doseq [[label xml options]
          [["invalid xml"
            "<invalid rss>"
            {}]
           ["doctype rejected"
            (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
                 "<!DOCTYPE feed>"
                 "<feed xmlns=\"http://www.w3.org/2005/Atom\">"
                 "<title>Feed</title><id>urn:feed</id>"
                 "<updated>2020-01-01T00:00:00Z</updated></feed>")
            {:allow-doctypes false}]
           ["missing atom subtitle"
            (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
                 "<feed xmlns=\"http://www.w3.org/2005/Atom\">"
                 "<title>T</title><entry><title>E</title></entry></feed>")
            {}]]]
    (consume-both label
                  (merge {:from            xml
                          :throw-exception false}
                         options))
    (assert-parity (str label " throw-exception")
                   (outcome #(oracle/consume (merge {:from            xml
                                                     :throw-exception true}
                                                    options)))
                   (outcome #(current/consume (merge {:from            xml
                                                      :throw-exception true}
                                                     options)))))
  (testing "unknown protocol"
    (assert-parity "unknown protocol"
                   (outcome #(oracle/consume-http "invalid://url"))
                   (outcome #(current/consume-http "invalid://url"))))
  (testing "invalid hiccup"
    (let [feed {:info           {:feed-type "atom_1.0"
                                 :title     "Feed"}
                :entries        []
                :foreign-markup [:plain {} "text"]}]
      (assert-parity "invalid hiccup"
                     (outcome #(oracle/produce {:feed feed}))
                     (outcome #(current/produce {:feed feed})))))
  (testing "missing file remains structural"
    (doseq [[label f] [["oracle" #(oracle/consume {:from "/no/such/buran-feed.xml"})]
                       ["current" #(current/consume {:from "/no/such/buran-feed.xml"})]]]
      (let [result (f)]
        (is (= #{:message :error} (set (keys result))) label)
        (is (instance? Throwable (:error result)) label)
        (is (and (string? (:message result))
                 (seq (:message result))) label)))))
