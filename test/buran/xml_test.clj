(ns buran.xml-test
  (:require [buran.xml :as xml]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer :all]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop])
  (:import [java.io ByteArrayInputStream ByteArrayOutputStream File FileOutputStream
            StringReader]
           [java.net URL URLClassLoader]
           [java.nio.charset Charset StandardCharsets]
           [javax.xml.parsers DocumentBuilderFactory]
           [org.jdom2 Document]
           [org.xml.sax InputSource]))

(defn- prefixed-bytes [prefix ^bytes body]
  (let [out (ByteArrayOutputStream.)]
    (doseq [b prefix]
      (.write out (int b)))
    (.write out body)
    (.toByteArray out)))

(defn- encode-bytes [^String s ^String charset]
  (.getBytes s (Charset/forName charset)))

(defn- root ^org.jdom2.Element [^Document doc]
  (.getRootElement doc))

(defn- root-child-text [^Document doc child]
  (.getText (.getChild (root doc) ^String child)))

(defn- thrown-message [f]
  (try
    (f)
    (is false "expected exception")
    nil
    (catch Throwable e
      (.getMessage e))))

(defn- temporary-properties-dir [content]
  (let [dir (doto (File/createTempFile "buran-rome-properties" "")
              (.delete))]
    (.mkdir dir)
    (.deleteOnExit dir)
    (let [file (File. dir "rome.properties")]
      (.deleteOnExit file)
      (spit file content :encoding "ISO-8859-1"))
    dir))

(defn- with-rome-properties [contents f]
  (let [dirs   (mapv temporary-properties-dir contents)
        urls   (into-array URL (map #(.toURL (.toURI ^File %)) dirs))
        loader (URLClassLoader. urls (.getContextClassLoader (Thread/currentThread)))
        thread (Thread/currentThread)
        old    (.getContextClassLoader thread)]
    (try
      (.setContextClassLoader thread loader)
      (f)
      (finally
        (.setContextClassLoader thread old)
        (.close loader)))))

(deftest charset-detection
  (testing "XML prolog declares ISO-8859-1"
    (let [text "<?xml version=\"1.0\" encoding=\"ISO-8859-1\"?><feed><title>caf\u00e9</title></feed>"
          data (encode-bytes text "ISO-8859-1")
          doc  (xml/parse (ByteArrayInputStream. data) {:xml-healer-on false})]
      (is (= "caf\u00e9" (root-child-text doc "title")))))

  (testing "UTF-8 BOM is consumed and stream decodes as UTF-8"
    (let [text "<?xml version=\"1.0\"?><feed><title>caf\u00e9</title></feed>"
          data (prefixed-bytes [0xEF 0xBB 0xBF] (encode-bytes text "UTF-8"))
          doc  (xml/parse (ByteArrayInputStream. data) {:xml-healer-on false})]
      (is (= "caf\u00e9" (root-child-text doc "title")))))

  (testing "UTF-16BE BOM"
    (let [text "<?xml version=\"1.0\" encoding=\"UTF-16\"?><feed><title>caf\u00e9</title></feed>"
          data (prefixed-bytes [0xFE 0xFF] (encode-bytes text "UTF-16BE"))
          doc  (xml/parse (ByteArrayInputStream. data) {:xml-healer-on false})]
      (is (= "caf\u00e9" (root-child-text doc "title")))))

  (testing "UTF-16LE BOM"
    (let [text "<?xml version=\"1.0\" encoding=\"UTF-16\"?><feed><title>caf\u00e9</title></feed>"
          data (prefixed-bytes [0xFF 0xFE] (encode-bytes text "UTF-16LE"))
          doc  (xml/parse (ByteArrayInputStream. data) {:xml-healer-on false})]
      (is (= "caf\u00e9" (root-child-text doc "title")))))

  (testing "default encoding fallback when no BOM or prolog declaration"
    (let [text "<?xml version=\"1.0\"?><feed><title>caf\u00e9</title></feed>"
          data (encode-bytes text "ISO-8859-1")
          r    (xml/input-stream-reader (ByteArrayInputStream. data) true "ISO-8859-1")]
      (is (str/includes? (slurp r) "caf\u00e9")))))

(deftest http-charset-detection
  (let [text "<?xml version=\"1.0\" encoding=\"UTF-8\"?><feed><title>caf\u00e9</title></feed>"
        data (encode-bytes text "UTF-8")]
    (testing "lenient HTTP detection prefers XML prolog encoding"
      (let [r (xml/http-stream-reader (ByteArrayInputStream. data)
                                      "application/xml; charset=ISO-8859-1"
                                      true
                                      "US-ASCII")]
        (is (str/includes? (slurp r) "caf\u00e9"))))
    (testing "strict HTTP detection uses content-type charset"
      (let [r (xml/http-stream-reader (ByteArrayInputStream. data)
                                      "application/xml; charset=ISO-8859-1"
                                      false
                                      "US-ASCII")]
        (is (str/includes? (slurp r) "caf\u00c3\u00a9")))))
  (testing "invalid MIME type error message parity"
    (let [text "<?xml version=\"1.0\" encoding=\"UTF-8\"?><feed><title>T</title></feed>"
          data (encode-bytes text "UTF-8")
          msg  (thrown-message
                #(xml/http-stream-reader (ByteArrayInputStream. data)
                                         "text/plain"
                                         false
                                         "US-ASCII"))]
      (is (= "Invalid encoding, CT-MIME [text/plain] CT-Enc [null] BOM [null] XML guess [UTF-8] XML prolog [UTF-8], Invalid MIME"
             msg)))))

(deftest xml-healer
  (testing "leading whitespace and comments before XML prolog are trimmed"
    (let [text (str " \r\n\t<!-- leading comment -->\n  "
                    "<?xml version=\"1.0\"?><feed><title>T</title></feed>")]
      (is (= "T" (root-child-text (xml/parse text) "title")))
      (with-redefs [buran.xml/parse xml/parse]
        (is (re-find #"^Invalid XML"
                     (thrown-message #(xml/parse text {:xml-healer-on false})))))))

  (testing "HTML named entities and bare ampersands are healed"
    (let [doc (xml/parse "<feed><title>A &copy; B &nbsp; C & D</title></feed>")]
      (is (= "A \u00a9 B \u00a0 C & D"
             (root-child-text doc "title")))))

  (testing "healing preserves CDATA content"
    (let [doc (xml/parse "<feed><title><![CDATA[<not-a-tag>]]></title></feed>")]
      (is (= "<not-a-tag>" (root-child-text doc "title")))))

  (testing "healing does not become quadratic on many bracket characters"
    (let [text  (str "<feed><title>x" (apply str (repeat 400000 "[")) "</title></feed>")
          start (System/nanoTime)
          _     (xml/parse text)
          ms    (/ (- (System/nanoTime) start) 1e6)]
      (is (< ms 5000) (str "healing took " ms " ms")))))

(def ^:private doctype-feed
  (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
       "<!DOCTYPE feed>"
       "<feed><title>Feed</title></feed>"))

(deftest doctype-policy
  (testing "DOCTYPE is rejected by default with ROME message parity"
    (let [msg (thrown-message #(xml/parse doctype-feed))]
      (is (str/starts-with?
           msg
           "Invalid XML: Error on line 1: DOCTYPE is disallowed when the feature \"http://apache.org/xml/features/disallow-doctype-decl\" set to true."))))
  (testing "DOCTYPE is allowed when requested"
    (is (= "Feed" (root-child-text (xml/parse doctype-feed {:allow-doctypes true})
                                   "title"))))
  (testing "DOCTYPE setting does not leak between parses"
    (dotimes [_ 2]
      (is (= "Feed" (root-child-text (xml/parse doctype-feed {:allow-doctypes true})
                                     "title")))
      (is (str/starts-with? (thrown-message #(xml/parse doctype-feed
                                                        {:allow-doctypes false}))
                            "Invalid XML:")))))

(deftest xml-external-entity-isolation
  (let [secret-file (File/createTempFile "buran-xxe-secret" ".txt")
        secret      "buran-secret-entity-content"]
    (.deleteOnExit secret-file)
    (spit secret-file secret)
    (let [xml-text (str "<?xml version=\"1.0\"?>\n"
                        "<!DOCTYPE feed [<!ENTITY xxe SYSTEM \""
                        (.toURI secret-file)
                        "\">]>\n"
                        "<feed><title>&xxe;</title></feed>")
          result   (try
                     (let [doc (xml/parse xml-text {:allow-doctypes true})]
                       (str "parsed:" (root-child-text doc "title")))
                     (catch Throwable e
                       (str "error:" (.getMessage e))))]
      (is (not (str/includes? result secret))))))

(defn- atom-feed-with-namespaces [extra]
  (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
       "<feed"
       (apply str (for [i (range extra)]
                    (format " xmlns:n%d=\"urn:example:%d\"" i i)))
       "><title>Feed</title></feed>"))

(deftest namespace-limit
  (testing "feed at default namespace limit parses"
    (is (= "Feed" (root-child-text (xml/parse (atom-feed-with-namespaces 100))
                                   "title"))))
  (testing "feed over default limit reports ROME message"
    (let [msg (thrown-message #(xml/parse (atom-feed-with-namespaces 101)))]
      (is (str/includes? msg "Invalid XML: Error on line 1: Document declares more than 100 distinct namespaces."))
      (is (str/includes? msg "property 'xml.namespaces.max' in a rome.properties file on the classpath")))))

(deftest namespace-limit-configuration
  (testing "classpath rome.properties raises the limit"
    (with-rome-properties ["xml.namespaces.max=105"]
      #(do
         (is (= "Feed" (root-child-text (xml/parse (atom-feed-with-namespaces 105))
                                        "title")))
         (let [msg (thrown-message (fn [] (xml/parse (atom-feed-with-namespaces 106))))]
           (is (str/includes? msg "Invalid XML: Error on line 1: Document declares more than 105 distinct namespaces."))))))

  (testing "negative configured value disables the limit"
    (with-rome-properties ["xml.namespaces.max = -1"]
      #(is (= "Feed" (root-child-text (xml/parse (atom-feed-with-namespaces 150))
                                      "title")))))

  (testing "malformed configured value uses ROME error behavior and message"
    (with-rome-properties ["xml.namespaces.max=not-a-number"]
      #(let [e (try
                 (xml/parse (atom-feed-with-namespaces 1))
                 nil
                 (catch Throwable e e))]
         (is (instance? IllegalStateException e))
         (is (instance? NumberFormatException (.getCause e)))
         (is (= "Invalid value 'not-a-number' for xml.namespaces.max in rome.properties, an integer is required"
                (.getMessage e))))))

  (testing "properties file without the key leaves the default limit of 100"
    (with-rome-properties ["other.property=true"]
      #(do
         (is (= "Feed" (root-child-text (xml/parse (atom-feed-with-namespaces 100))
                                        "title")))
         (is (str/includes? (thrown-message (fn [] (xml/parse (atom-feed-with-namespaces 101))))
                            "Document declares more than 100 distinct namespaces.")))))

  (testing "last rome.properties resource wins"
    (with-rome-properties ["xml.namespaces.max=1" "xml.namespaces.max=120"]
      #(is (= "Feed" (root-child-text (xml/parse (atom-feed-with-namespaces 120))
                                      "title"))))
    (with-rome-properties ["xml.namespaces.max=120" "xml.namespaces.max=1"]
      #(is (str/includes? (thrown-message (fn [] (xml/parse (atom-feed-with-namespaces 2))))
                          "Document declares more than 1 distinct namespaces.")))))

(deftest namespace-limit-distinct-prefix-uri-pairs
  (testing "repeated declaration of the same prefix/URI pair is counted once"
    (with-rome-properties ["xml.namespaces.max=1"]
      #(let [feed (str "<?xml version=\"1.0\"?><feed>"
                       (apply str (repeat 150 "<item xmlns:n0=\"urn:example:0\"/>"))
                       "</feed>")]
         (is (= "feed" (.getName (root (xml/parse feed))))))))

  (testing "same prefix with different URIs is counted separately"
    (with-rome-properties ["xml.namespaces.max=1"]
      #(is (str/includes?
            (thrown-message
             (fn [] (xml/parse (str "<?xml version=\"1.0\"?><feed>"
                                    "<item xmlns:p=\"urn:example:1\"/>"
                                    "<item xmlns:p=\"urn:example:2\"/>"
                                    "</feed>"))))
            "Document declares more than 1 distinct namespaces."))))

  (testing "count is reset for every parse"
    (with-rome-properties ["xml.namespaces.max=5"]
      #(dotimes [_ 2]
         (is (= "Feed" (root-child-text (xml/parse (atom-feed-with-namespaces 5))
                                        "title")))))))

(deftest namespace-limit-explicit-option
  (testing "max-1, max, and max+1 boundaries"
    (is (= "Feed" (root-child-text (xml/parse (atom-feed-with-namespaces 2)
                                              {:max-namespaces 3})
                                   "title")))
    (is (= "Feed" (root-child-text (xml/parse (atom-feed-with-namespaces 3)
                                              {:max-namespaces 3})
                                   "title")))
    (let [msg (thrown-message #(xml/parse (atom-feed-with-namespaces 4)
                                          {:max-namespaces 3}))]
      (is (str/includes? msg
                         "Invalid XML: Error on line 1: Document declares more than 3 distinct namespaces."))))
  (testing "negative max-namespaces disables the limit"
    (is (= "Feed" (root-child-text (xml/parse (atom-feed-with-namespaces 150)
                                              {:max-namespaces -1})
                                   "title"))))
  (testing "explicit option overrides classpath rome.properties"
    (with-rome-properties ["xml.namespaces.max=1"]
      #(is (= "Feed" (root-child-text (xml/parse (atom-feed-with-namespaces 5)
                                                 {:max-namespaces 5})
                                      "title"))))
    (with-rome-properties ["xml.namespaces.max=100"]
      (fn []
        (is (str/includes?
             (thrown-message #(xml/parse (atom-feed-with-namespaces 2)
                                         {:max-namespaces 1}))
             "Document declares more than 1 distinct namespaces.")))))
  (testing "explicit option bypasses malformed classpath configuration"
    (with-rome-properties ["xml.namespaces.max=not-a-number"]
      #(is (= "Feed" (root-child-text (xml/parse (atom-feed-with-namespaces 1)
                                                 {:max-namespaces 5})
                                      "title"))))))

(deftest namespace-limit-property
  (let [rng      (java.util.Random. 424242)
        prefixes ["p" "q" "r"]
        uris     ["urn:example:a" "urn:example:b" "urn:example:c"]]
    (dotimes [_ 100]
      (let [decl-count (.nextInt rng 8)
            declarations (vec (repeatedly decl-count
                                          #(let [prefix (nth prefixes (.nextInt rng (count prefixes)))
                                                 uri    (nth uris (.nextInt rng (count uris)))]
                                             [prefix uri])))
            distinct     (count (set declarations))
            max          (dec (.nextInt rng 7))
            feed         (str "<?xml version=\"1.0\"?><feed><title>Feed</title>"
                              (apply str (for [[prefix uri] declarations]
                                           (format "<item xmlns:%s=\"%s\"/>" prefix uri)))
                              "</feed>")
            exceeded?    (and (not (neg? max)) (> distinct max))]
        (if exceeded?
          (is (str/includes?
               (thrown-message #(xml/parse feed {:max-namespaces max}))
               (format "Document declares more than %d distinct namespaces." max)))
          (is (= "Feed" (root-child-text (xml/parse feed {:max-namespaces max})
                                         "title"))))))))

(deftest invalid-xml-error
  (let [e (try
            (xml/parse "<invalid rss>")
            nil
            (catch Throwable e e))]
    (is (instance? clojure.lang.ExceptionInfo e))
    (is (= :buran/parse-error (:type (ex-data e))))
    (is (= "Invalid XML: Error on line 1: Attribute name \"rss\" associated with an element type \"invalid\" must be followed by the ' = ' character."
           (.getMessage e)))))

(deftest input-types
  (let [xml-text "<?xml version=\"1.0\"?><feed><title>T</title></feed>"
        file     (File/createTempFile "buran-xml-input" ".xml")]
    (.deleteOnExit file)
    (spit file xml-text :encoding "UTF-8")
    (let [factory (DocumentBuilderFactory/newInstance)
          w3c-doc (.parse (.newDocumentBuilder factory) (InputSource. (StringReader. xml-text)))
          jdom-doc (xml/parse (StringReader. xml-text))]
      (doseq [[label source] [["String" xml-text]
                              ["File" file]
                              ["Reader" (StringReader. xml-text)]
                              ["InputStream" (ByteArrayInputStream. (encode-bytes xml-text "UTF-8"))]
                              ["W3C DOM" w3c-doc]
                              ["JDOM" jdom-doc]
                              ["SAX InputSource" (InputSource. (StringReader. xml-text))]]]
        (testing label
          (is (= "T" (root-child-text (xml/parse source) "title")))))))
  (testing "missing file is not wrapped as XML parse error"
    (is (thrown? java.io.FileNotFoundException
                 (xml/parse (File. "/no/such/buran-xml-file.xml"))))))

(deftest xml-healer-edge-cases
  (testing "leading whitespace, comments, and processing instructions"
    (let [heal #'xml/heal-string]
      (is (= "" (heal "")))
      (is (= "" (heal "   \n\t")))
      (is (= "<?xml version=\"1.0\"?><feed/>"
             (heal " \n\t<!-- c -->\n <?xml version=\"1.0\"?><feed/>")))
      (is (= "<feed/>" (heal "<!--x--><!--y--><feed/>")))
      (is (= "<?pi data?><feed/>" (heal "<?pi data?><feed/>")))
      (is (= "<!--x--" (heal "<!--x--")))
      (is (= "<!" (heal "<!")))
      (is (= "<!-x" (heal "<!-x")))))

  (testing "named entities, numeric references, and bare ampersands"
    (let [heal #'xml/heal-string]
      (is (= "<feed><title>A &#169; B &#160; C &amp; D &bogus; &#169; &amp;amp &#x26;</title></feed>"
             (heal "<feed><title>A &copy; B &nbsp; C & D &bogus; &#169; &amp &#x26;</title></feed>")))
      (is (= "<feed>&amp; apos</feed>" (heal "<feed>& apos</feed>")))
      (is (= "<feed>&amp;a-b</feed>" (heal "<feed>&a-b</feed>")))
      (is (= "<feed>&;</feed>" (heal "<feed>&;</feed>")))
      (is (= "<feed>&amp;</feed>" (heal "<feed>&</feed>")))
      (is (= "<feed>&#38; &#38; &#60;</feed>"
             (heal "<feed>&amp; &amp; &lt;</feed>")))
      (is (= "<feed>&COPY; &Copy;</feed>"
             (heal "<feed>&COPY; &Copy;</feed>")))
      (is (= "<feed>&amp;foo" (heal "<feed>&foo")))))

  (testing "CDATA content and closing-bracket handling"
    (let [heal #'xml/heal-string]
      (is (= "<![CDATA[abc]]>" (heal "<![CDATA[abc]]>")))
      (is (= "<feed><title><![CDATA[<not-a-tag> &#169; & &#38; ]]></title></feed>"
             (heal "<feed><title><![CDATA[<not-a-tag> &copy; & &amp; ]]></title></feed>")))
      (is (= "<feed><![CDATA[abc]]]>& </feed>"
             (heal "<feed><![CDATA[abc]]]>& </feed>")))
      (is (= "<feed><![CDATA[abc]]>& </feed>"
             (heal "<feed><![CDATA[abc]]>& </feed>")))
      (is (= "<feed><![CDATA[abc]]>&#38;</feed>"
             (heal "<feed><![CDATA[abc]]>&amp;</feed>")))
      (is (= "<feed><![CDATA[abc]]]><x/></feed>"
             (heal "<feed><![CDATA[abc]]]><x/></feed>")))))

  (testing "parsed text preserves healer semantics"
    (is (= "A \u00a9 B & C<x>&#38;"
           (root-child-text
            (xml/parse " \n<!-- c -->\n<?xml version=\"1.0\"?><feed><title>A &copy; B & C<![CDATA[<x>&amp;]]></title></feed>")
            "title")))
    (is (= "abc]" (root-child-text
                   (xml/parse "<feed><title><![CDATA[abc]]]></title></feed>")
                   "title")))
    (is (= "abc]]" (root-child-text
                    (xml/parse "<feed><title><![CDATA[abc]]]]></title></feed>")
                    "title")))
    (is (= "t" (root-child-text
                (xml/parse "<!--x--><!--y--><?pi data?><feed><title>t</title></feed>")
                "title")))
    (is (= "Invalid XML: Error on line 1: The entity \"bogus\" was referenced, but not declared."
           (thrown-message #(xml/parse "<feed><title>&bogus;</title></feed>"))))))

(deftest doctype-after-leading-comment
  (let [text (str " \n<!-- c -->\n<?xml version=\"1.0\"?>"
                  "<!DOCTYPE feed><feed><title>Feed</title></feed>")]
    (is (= "Feed" (root-child-text (xml/parse text {:allow-doctypes true})
                                   "title")))
    (is (str/starts-with? (thrown-message #(xml/parse text))
                          "Invalid XML: Error on line 1: DOCTYPE is disallowed"))))

(def ^:private healer-entity-token-cases
  [["abc" "abc"]
   ["123" "123"]
   ["a b" "a b"]
   ["&copy;" "&#169;"]
   ["&nbsp;" "&#160;"]
   ["&amp;" "&#38;"]
   ["&lt;" "&#60;"]
   ["&quot;" "&#34;"]
   ["&#169;" "&#169;"]
   ["&#x26;" "&#x26;"]
   ["&bogus;" "&bogus;"]
   ["&COPY;" "&COPY;"]
   ["&" "&amp;"]])

(defspec healer-normalizes-text-entities-property 100
  (prop/for-all [tokens (gen/vector (gen/elements healer-entity-token-cases) 0 10)]
                (let [input    (str "<feed><title>"
                                    (str/join " " (map first tokens))
                                    "</title></feed>")
                      expected (str "<feed><title>"
                                    (str/join " " (map second tokens))
                                    "</title></feed>")]
                  (= expected (#'xml/heal-string input)))))

(def ^:private healer-alphabet
  ["<" ">" "&" ";" "/" "!" "-" "[" "]" " " "\n" "\t"
   "a" "b" "c" ";" "#" "1" "?" "'" "\"" "="])

(defspec healer-reaching-fixed-point-property 200
  (prop/for-all [chars (gen/vector (gen/elements healer-alphabet) 0 40)]
                (let [passes (inc (count chars))
                      healed (loop [i 0
                                    s (apply str chars)]
                               (if (< i passes)
                                 (recur (inc i) (#'xml/heal-string s))
                                 s))]
                  (= healed (#'xml/heal-string healed)))))

(def ^:private cdata-alphabet
  ["<" ">" "&" ";" "a" " " "\n"])

(defspec healer-preserves-cdata-property 100
  (prop/for-all [chars (gen/vector (gen/elements cdata-alphabet) 0 30)]
                (let [text (str "<feed><title><![CDATA["
                                (apply str chars)
                                "]]></title></feed>")]
                  (= text (#'xml/heal-string text)))))

(def ^:private leading-noise-pieces
  [" " "\n" "\t" "\r\n" "<!-- c -->" "<!--x-->"])

(defspec healer-trims-leading-noise-property 100
  (prop/for-all [pieces (gen/vector (gen/elements leading-noise-pieces) 0 5)]
                (= "<feed/>"
                   (#'xml/heal-string (str (apply str pieces) "<feed/>")))))

(def ^:private encoding-cases
  [{:charset "UTF-8" :prolog "UTF-8" :bom [0xEF 0xBB 0xBF]
    :http-charset "UTF-8"
    :chars ["a" "Z" " " "\u00e9" "\u65e5" "\u20ac"]}
   {:charset "UTF-8" :prolog "UTF-8" :bom nil
    :http-charset "UTF-8"
    :chars ["a" "Z" " " "\u00e9" "\u65e5" "\u20ac"]}
   {:charset "UTF-16BE" :prolog "UTF-16" :bom [0xFE 0xFF]
    :http-charset "UTF-16"
    :chars ["a" "Z" " " "\u00e9" "\u65e5" "\u20ac"]}
   {:charset "UTF-16LE" :prolog "UTF-16" :bom [0xFF 0xFE]
    :http-charset "UTF-16"
    :chars ["a" "Z" " " "\u00e9" "\u65e5" "\u20ac"]}
   {:charset "ISO-8859-1" :prolog "ISO-8859-1" :bom nil
    :http-charset "ISO-8859-1"
    :chars ["a" "Z" " " "\u00e9" "\u00fc" "\u00a3" "\u00a9"]}])

(def ^:private encoding-mimes
  ["application/xml" "text/xml" "application/atom+xml" "text/feed+xml"])

(def ^:private encoding-sample-gen
  (gen/let [case-map (gen/elements encoding-cases)
            mime     (gen/elements encoding-mimes)
            chars    (gen/vector (gen/elements (:chars case-map)) 0 12)]
    {:case case-map :mime mime :title (apply str chars)}))

(defn- encode-encoding-case [case-map ^String xml-text]
  (let [body (encode-bytes xml-text (:charset case-map))]
    (if-let [bom (:bom case-map)]
      (prefixed-bytes bom body)
      body)))

(defspec encoding-detection-round-trip-property 100
  (prop/for-all [{:keys [case mime title]} encoding-sample-gen]
                (let [xml-text  (str "<?xml version=\"1.0\" encoding=\""
                                     (:prolog case)
                                     "\"?><feed><title>"
                                     title
                                     "</title></feed>")
                      bytes     (encode-encoding-case case xml-text)
                      raw-text  (slurp (xml/input-stream-reader (ByteArrayInputStream. bytes)))
                      http-text (slurp (xml/http-stream-reader
                                        (ByteArrayInputStream. bytes)
                                        (str mime "; charset=" (:http-charset case))
                                        false
                                        "US-ASCII"))]
                  (and (= xml-text raw-text)
                       (= xml-text http-text)))))

(def ^:private namespace-limit-prefixes ["" "p" "q" "r"])
(def ^:private namespace-limit-uris ["urn:a" "urn:b" "urn:c" "urn:d"])
(def ^:private namespace-limit-decls-gen
  (gen/vector
   (gen/let [prefix (gen/elements namespace-limit-prefixes)
             uri    (gen/elements namespace-limit-uris)]
     [prefix uri])
   0 10))

(defspec namespace-limit-property-check 100
  (prop/for-all [decls namespace-limit-decls-gen
                 max-ns (gen/elements [-2 -1 0 1 2 3 4 5 6 7 8])]
                (let [feed (str "<?xml version=\"1.0\"?><feed><title>Feed</title>"
                                (apply str
                                       (for [[prefix uri] decls]
                                         (if (empty? prefix)
                                           (format "<item xmlns=\"%s\"/>" uri)
                                           (format "<item xmlns:%s=\"%s\"/>" prefix uri))))
                                "</feed>")
                      distinct-count (count (set decls))
                      exceeded?      (and (not (neg? max-ns)) (> distinct-count max-ns))]
                  (if exceeded?
                    (let [e (try
                              (xml/parse feed {:max-namespaces max-ns})
                              nil
                              (catch Throwable t t))]
                      (and (instance? clojure.lang.ExceptionInfo e)
                           (= :buran/parse-error (:type (ex-data e)))
                           (str/includes?
                            (.getMessage e)
                            (format "Document declares more than %d distinct namespaces."
                                    max-ns))))
                    (= "Feed"
                       (root-child-text (xml/parse feed {:max-namespaces max-ns}) "title"))))))

(deftest input-type-healing-parity
  (let [xml-text (str " \n<!-- c -->\n<?xml version=\"1.0\"?>"
                      "<feed><title>A &copy; B & C<![CDATA[<x>&amp;]]></title></feed>")
        expected (root-child-text (xml/parse xml-text) "title")
        file     (doto (File/createTempFile "buran-xml-parity" ".xml")
                   (.deleteOnExit))]
    (spit file xml-text :encoding "UTF-8")
    (doseq [[label source] [["File" file]
                            ["Reader" (StringReader. xml-text)]
                            ["InputStream" (ByteArrayInputStream. (encode-bytes xml-text "UTF-8"))]]]
      (testing label
        (is (= expected (root-child-text (xml/parse source) "title")))))
    (testing "malformed input error parity across source types"
      (let [bad "<invalid rss>"
            expected-error (thrown-message #(xml/parse bad))]
        (is (str/starts-with? expected-error "Invalid XML: Error on line 1: Attribute name"))
        (is (= expected-error
               (thrown-message #(xml/parse (StringReader. bad)))))
        (is (= expected-error
               (thrown-message #(xml/parse (ByteArrayInputStream. (encode-bytes bad "UTF-8"))))))))))
