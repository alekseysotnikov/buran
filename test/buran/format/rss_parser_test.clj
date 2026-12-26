(ns buran.format.rss-parser-test
  (:require [buran.format :as format]
            [buran.format.common :as common]
            [buran.xml :as xml]
            [clojure.string :as str]
            [clojure.test :refer :all])
  (:import [java.util Locale TimeZone]
           [org.jdom2 Document Element Namespace]))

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

(defn- document
  ([s] (document s {}))
  ([s opts] (xml/parse s opts)))

(defn- parse-feed
  ([s] (parse-feed s {}))
  ([s opts] (format/parse (document s opts) Locale/US)))

(defn- root-element [s]
  (.getRootElement ^Document (document s)))

(def ^:private no-ns Namespace/NO_NAMESPACE)

(deftest dc-module-parser-maps-all-rome-fields
  (let [root (root-element
              (str "<root xmlns:dc=\"http://purl.org/dc/elements/1.1/\" "
                   "xmlns:rdf=\"http://www.w3.org/1999/02/22-rdf-syntax-ns#\" "
                   "xmlns:taxo=\"http://purl.org/rss/1.0/modules/taxonomy/\">"
                   "<dc:title>Title 1</dc:title>"
                   "<dc:title>Title 2</dc:title>"
                   "<dc:creator>A</dc:creator>"
                   "<dc:creator>B</dc:creator>"
                   "<dc:subject>Plain</dc:subject>"
                   "<dc:subject>"
                   "<rdf:Description>"
                   "<taxo:topic rdf:resource=\"urn:taxonomy\"/>"
                   "<rdf:value>Typed</rdf:value>"
                   "</rdf:Description>"
                   "</dc:subject>"
                   "<dc:description>Desc</dc:description>"
                   "<dc:publisher>Pub</dc:publisher>"
                   "<dc:contributor>Contrib</dc:contributor>"
                   "<dc:date>2020-01-02T03:04:05Z</dc:date>"
                   "<dc:type>Text</dc:type>"
                   "<dc:format>text/plain</dc:format>"
                   "<dc:identifier>id-1</dc:identifier>"
                   "<dc:source>Src</dc:source>"
                   "<dc:language>en</dc:language>"
                   "<dc:relation>Rel</dc:relation>"
                   "<dc:coverage>Cov</dc:coverage>"
                   "<dc:rights>Copy</dc:rights>"
                   "</root>"))
        module (common/parse-dc-module root Locale/US)]
    (is (= common/dc-uri (:uri module)))
    (is (= ["Title 1" "Title 2"] (:titles module)))
    (is (= ["A" "B"] (:creators module)))
    (is (= [{:name "Plain" :taxonomy-uri nil}
            {:name "Typed" :taxonomy-uri "urn:taxonomy"}]
           (:subjects module)))
    (is (= ["Desc"] (:descriptions module)))
    (is (= ["Pub"] (:publishers module)))
    (is (= ["Contrib"] (:contributors module)))
    (is (= [#inst "2020-01-02T03:04:05.000-00:00"] (:dates module)))
    (is (= ["Text"] (:types module)))
    (is (= ["text/plain"] (:formats module)))
    (is (= ["id-1"] (:identifiers module)))
    (is (= ["Src"] (:sources module)))
    (is (= ["en"] (:languages module)))
    (is (= ["Rel"] (:relations module)))
    (is (= ["Cov"] (:coverages module)))
    (is (= ["Copy"] (:rights module))))
  (is (nil? (common/parse-dc-module
             (root-element "<root xmlns:dc=\"http://purl.org/dc/elements/1.1/\"><dc:x/></root>")
             Locale/US))))

(deftest sy-module-parser-fields-and-validation
  (let [root (root-element
              (str "<root xmlns:sy=\"http://purl.org/rss/1.0/modules/syndication/\">"
                   "<sy:updatePeriod> hourly </sy:updatePeriod>"
                   "<sy:updateFrequency> 3 </sy:updateFrequency>"
                   "<sy:updateBase>2020-01-02T03:04:05Z</sy:updateBase>"
                   "</root>"))
        module (common/parse-sy-module root Locale/US)]
    (is (= common/sy-uri (:uri module)))
    (is (= "hourly" (:update-period module)))
    (is (= 3 (:update-frequency module)))
    (is (= #inst "2020-01-02T03:04:05.000-00:00" (:update-base module))))
  (is (nil? (common/parse-sy-module (root-element "<root/>") Locale/US)))
  (is (thrown-with-msg?
       IllegalArgumentException #"Invalid period \[sometimes\]"
       (common/parse-sy-module
        (root-element
         "<root xmlns:sy=\"http://purl.org/rss/1.0/modules/syndication/\"><sy:updatePeriod>sometimes</sy:updatePeriod></root>")
        Locale/US)))
  (is (thrown? NumberFormatException
               (common/parse-sy-module
                (root-element
                 "<root xmlns:sy=\"http://purl.org/rss/1.0/modules/syndication/\"><sy:updateFrequency>x</sy:updateFrequency></root>")
                Locale/US))))

(deftest module-parser-activation-and-ordering
  (let [root (root-element
              (str "<root xmlns:dc=\"http://purl.org/dc/elements/1.1/\" "
                   "xmlns:sy=\"http://purl.org/rss/1.0/modules/syndication/\">"
                   "<sy:updatePeriod>daily</sy:updatePeriod>"
                   "<dc:creator>A</dc:creator>"
                   "</root>"))
        modules (common/parse-modules root [common/sy-uri common/dc-uri] Locale/US)]
    (is (= [common/sy-uri common/dc-uri] (mapv :uri modules)))
    (is (= [common/dc-uri]
           (mapv :uri (common/parse-modules root [common/dc-uri] Locale/US))))
    (is (= [] (common/parse-modules root [] Locale/US)))
    (is (= [] (common/parse-modules
               (root-element
                "<root xmlns:dc=\"http://purl.org/dc/elements/1.1/\"><dc:unknown>x</dc:unknown></root>")
               [common/dc-uri] Locale/US)))))

(deftest foreign-markup-extraction-preserves-order-and-excludes-handled-namespaces
  (let [root (root-element
              (str "<root xmlns:dc=\"http://purl.org/dc/elements/1.1/\" "
                   "xmlns:x=\"urn:x\">"
                   "<a>same-ns</a>"
                   "<x:first x:a=\"1\">one</x:first>"
                   "<dc:creator>Author</dc:creator>"
                   "<x:second>two</x:second>"
                   "</root>"))
        markup (common/extract-foreign-markup
                root no-ns [{:uri common/dc-uri}])]
    (is (= 2 (count markup)))
    (is (every? #(instance? Element %) markup))
    (is (= ["first" "second"] (mapv #(.getName ^Element %) markup)))
    (is (= ["urn:x" "urn:x"] (mapv #(.getNamespaceURI ^Element %) markup)))
    (is (nil? (.getParent ^Element (first markup)))))
  (testing "unparsed module namespace remains foreign markup"
    (let [root (root-element
                "<root xmlns:dc=\"http://purl.org/dc/elements/1.1/\"><dc:creator>A</dc:creator></root>")]
      (is (= ["creator"]
             (mapv #(.getName ^Element %)
                   (common/extract-foreign-markup root no-ns [])))))))

(deftest rss20-dc-modules-content-and-foreign-markup
  (let [feed (parse-feed
              (str "<rss version=\"2.0\">"
                   "<channel>"
                   "<title>T</title><link>https://example.com/</link><description>D</description>"
                   "<dc:creator xmlns:dc=\"http://purl.org/dc/elements/1.1/\">Feed Author</dc:creator>"
                   "<dc:subject xmlns:dc=\"http://purl.org/dc/elements/1.1/\">DC Cat</dc:subject>"
                   "<x:channel xmlns:x=\"urn:x\">Channel Foreign</x:channel>"
                   "<item>"
                   "<title>I</title><link>https://example.com/1</link>"
                   "<dc:creator xmlns:dc=\"http://purl.org/dc/elements/1.1/\">Entry Author</dc:creator>"
                   "<content:encoded xmlns:content=\"http://purl.org/rss/1.0/modules/content/\">Encoded</content:encoded>"
                   "<x:entry xmlns:x=\"urn:x\">Entry Foreign</x:entry>"
                   "</item>"
                   "</channel>"
                   "</rss>"))
        entry (first (:entries feed))]
    (is (= "Feed Author" (get-in feed [:info :author])))
    (is (= [{:name "DC Cat" :taxonomy-uri nil}]
           (vec (get-in feed [:info :categories]))))
    (is (= [[:x/channel {:xmlns/x "urn:x"} "Channel Foreign"]]
           (:foreign-markup feed)))
    (is (= "Entry Author" (:author entry)))
    (is (= [{:mode nil :type "html" :value "Encoded"}]
           (vec (:contents entry))))
    (is (= [[:x/entry {:xmlns/x "urn:x"} "Entry Foreign"]]
           (:foreign-markup entry)))))

(deftest rss10-sy-module-activation-and-error
  (let [feed (parse-feed
              (str "<rdf:RDF xmlns:rdf=\"http://www.w3.org/1999/02/22-rdf-syntax-ns#\" "
                   "xmlns=\"http://purl.org/rss/1.0/\" "
                   "xmlns:sy=\"http://purl.org/rss/1.0/modules/syndication/\">"
                   "<channel rdf:about=\"https://example.com/feed.rdf\">"
                   "<title>T</title><link>https://example.com/</link><description>D</description>"
                   "<sy:updatePeriod>daily</sy:updatePeriod>"
                   "<sy:updateFrequency>2</sy:updateFrequency>"
                   "</channel>"
                   "</rdf:RDF>"))]
    (is (= "rss_1.0" (get-in feed [:info :feed-type])))
    (is (= "https://example.com/feed.rdf" (get-in feed [:info :uri]))))
  (let [e (try
            (parse-feed
             (str "<rdf:RDF xmlns:rdf=\"http://www.w3.org/1999/02/22-rdf-syntax-ns#\" "
                  "xmlns=\"http://purl.org/rss/1.0/\" "
                  "xmlns:sy=\"http://purl.org/rss/1.0/modules/syndication/\">"
                  "<channel><title>T</title><link>L</link><description>D</description>"
                  "<sy:updatePeriod>sometimes</sy:updatePeriod>"
                  "</channel></rdf:RDF>"))
            nil
            (catch clojure.lang.ExceptionInfo ex ex))]
    (is (= :buran/parse-error (:type (ex-data e))))
    (is (= "Invalid period [sometimes]" (.getMessage e)))))

(deftest rss090-parses-rdf-root-channel-image-textinput-and-items
  (let [feed (parse-feed
              (str "<rdf:RDF xmlns:rdf=\"http://www.w3.org/1999/02/22-rdf-syntax-ns#\" "
                   "xmlns=\"http://my.netscape.com/rdf/simple/0.9/\">"
                   "<channel>"
                   "<title>T</title><link>https://example.com/</link><description>D</description>"
                   "<x:note xmlns:x=\"urn:x\">Feed Foreign</x:note>"
                   "</channel>"
                   "<image>"
                   "<title>Img</title><url>https://example.com/i.png</url>"
                   "<link>https://example.com/</link>"
                   "</image>"
                   "<textinput>"
                   "<title>Search</title><description>Find</description>"
                   "<name>q</name><link>https://example.com/search</link>"
                   "</textinput>"
                   "<item>"
                   "<title>I</title><link>https://example.com/1</link>"
                   "<description>Ignored</description>"
                   "<content:encoded xmlns:content=\"http://purl.org/rss/1.0/modules/content/\">Ignored</content:encoded>"
                   "<x:entry xmlns:x=\"urn:x\">Entry Foreign</x:entry>"
                   "</item>"
                   "</rdf:RDF>"))]
    (is (= "rss_0.9" (get-in feed [:info :feed-type])))
    (is (= "T" (get-in feed [:info :title])))
    (is (= "https://example.com/" (get-in feed [:info :link])))
    (is (= "D" (get-in feed [:info :description])))
    (is (= {:title "Img" :url "https://example.com/i.png" :width -1
            :description nil :height -1 :link "https://example.com/"}
           (get-in feed [:info :image])))
    (is (= [[:x/note {:xmlns/x "urn:x"} "Feed Foreign"]]
           (:foreign-markup feed)))
    (let [entry (first (:entries feed))]
      (is (= "I" (:title entry)))
      (is (= "https://example.com/1" (:uri entry)))
      (is (= "https://example.com/1" (:link entry)))
      (is (nil? (:description entry)))
      (is (= () (:contents entry)))
      (is (= [[:x/entry {:xmlns/x "urn:x"} "Entry Foreign"]]
             (:foreign-markup entry))))))

(deftest rss091-userland-parses-extended-channel-image-and-item-fields
  (let [feed (parse-feed
              (str "<rss version=\"0.91\">"
                   "<channel>"
                   "<title>T</title><link>L</link><description>D</description>"
                   "<language>en-US</language>"
                   "<rating>R</rating>"
                   "<copyright>C</copyright>"
                   "<pubDate>Mon, 01 Jan 2020 10:00:00 GMT</pubDate>"
                   "<lastBuildDate>Tue, 02 Jan 2020 11:00:00 GMT</lastBuildDate>"
                   "<docs>https://example.com/docs</docs>"
                   "<generator>Gen</generator>"
                   "<managingEditor>ed@example.com</managingEditor>"
                   "<webMaster>web@example.com</webMaster>"
                   "<skipHours><hour>0</hour><hour>23</hour></skipHours>"
                   "<skipDays><day> MONDAY </day><day>sunday</day></skipDays>"
                   "<image>"
                   "<title>Img</title><url>https://example.com/i.png</url>"
                   "<link>https://example.com/</link>"
                   "<width>88</width><height>bad</height><description>Logo</description>"
                   "</image>"
                   "<textInput>"
                   "<title>Search</title><description>Find</description>"
                   "<name>q</name><link>https://example.com/search</link>"
                   "</textInput>"
                   "<item>"
                   "<title>I</title><link>https://example.com/1</link>"
                   "<description>Plain &amp; simple</description>"
                   "<pubDate>Wed, 03 Jan 2020 12:00:00 GMT</pubDate>"
                   "<content:encoded xmlns:content=\"http://purl.org/rss/1.0/modules/content/\">Body</content:encoded>"
                   "</item>"
                   "</channel>"
                   "</rss>"))]
    (is (= "rss_0.91U" (get-in feed [:info :feed-type])))
    (is (= "en-US" (get-in feed [:info :language])))
    (is (= "C" (get-in feed [:info :copyright])))
    (is (= #inst "2020-01-01T10:00:00.000-00:00" (get-in feed [:info :published-date])))
    (is (= "https://example.com/docs" (get-in feed [:info :docs])))
    (is (= "Gen" (get-in feed [:info :generator])))
    (is (= "ed@example.com" (get-in feed [:info :author])))
    (is (= "web@example.com" (get-in feed [:info :web-master])))
    (is (= {:title "Img" :url "https://example.com/i.png" :width 88
            :description "Logo" :height -1 :link "https://example.com/"}
           (get-in feed [:info :image])))
    (let [entry (first (:entries feed))]
      (is (= "I" (:title entry)))
      (is (= {:mode nil :type "text/plain" :value "Plain & simple"} (:description entry)))
      (is (= [{:mode nil :type "html" :value "Body"}] (vec (:contents entry))))
      (is (= #inst "2020-01-03T12:00:00.000-00:00" (:published-date entry))))))

(deftest rss091-validation-edges
  (testing "skipHours range validation"
    (is (= "Invalid hour [25]"
           (try
             (parse-feed "<rss version=\"0.91\"><channel><skipHours><hour>25</hour></skipHours></channel></rss>")
             (catch clojure.lang.ExceptionInfo e (.getMessage e))))))
  (testing "skipDays validates and normalizes"
    (let [feed (parse-feed
                "<rss version=\"0.91\"><channel><skipDays><day> MONDAY </day></skipDays></channel></rss>")]
      (is (= "rss_0.91U" (get-in feed [:info :feed-type]))))
    (is (= "Invalid day [funday]"
           (try
             (parse-feed "<rss version=\"0.91\"><channel><skipDays><day>Funday</day></skipDays></channel></rss>")
             (catch clojure.lang.ExceptionInfo e (.getMessage e)))))))

(deftest rss091-netscape-uses-lowercase-textinput-and-netscape-type
  (let [feed (parse-feed
              (str "<?xml version=\"1.0\"?>"
                   "<!DOCTYPE rss PUBLIC \"-//Netscape Communications//DTD RSS 0.91//EN\" "
                   "\"http://my.netscape.com/publish/formats/rss-0.91.dtd\">"
                   "<rss version=\"0.91\"><channel>"
                   "<title>T</title><link>L</link><description>D</description>"
                   "<image><title>Img</title><url>U</url><link>L</link>"
                   "<width>10</width><height>20</height><description>Logo</description></image>"
                   "<textinput><title>Search</title><description>Find</description>"
                   "<name>q</name><link>https://example.com/search</link></textinput>"
                   "</channel></rss>")
              {:allow-doctypes true})]
    (is (= "rss_0.91N" (get-in feed [:info :feed-type])))
    (is (= 10 (get-in feed [:info :image :width])))
    (is (= 20 (get-in feed [:info :image :height])))))

(deftest rss092-094-parser-extension-quirks
  (testing "RSS 0.92 cloud source enclosures categories and mixed description"
    (let [feed (parse-feed
                (str "<rss version=\"0.92\"><channel>"
                     "<title>T</title><link>L</link><description>D</description>"
                     "<cloud domain=\"example.com\" port=\" 8080 \" path=\"/rpc\" "
                     "registerProcedure=\"notify\" protocol=\"xml-rpc\"/>"
                     "<item>"
                     "<title>I</title><link>https://example.com/1</link>"
                     "<description type=\"text/html\">Hello <b>bold</b><![CDATA[ & cdata]]></description>"
                     "<source url=\"https://source.example.com/feed.xml\">Source Name</source>"
                     "<enclosure url=\"https://example.com/a.mp3\" length=\"bad\" type=\"audio/mpeg\"/>"
                     "<enclosure url=\"https://example.com/b.mp3\" length=\"12\" type=\"audio/ogg\"/>"
                     "<category domain=\"urn:cats\">Cat</category>"
                     "<category>   </category>"
                     "</item>"
                     "</channel></rss>"))
          entry (first (:entries feed))]
      (is (= "rss_0.92" (get-in feed [:info :feed-type])))
      (is (= {:mode nil :type "text/html" :value "Hello <b>bold</b> & cdata"}
             (:description entry)))
      (is (= [{:url "https://example.com/a.mp3" :type "audio/mpeg" :length 0}
              {:url "https://example.com/b.mp3" :type "audio/ogg" :length 12}]
             (vec (:enclosures entry))))
      (is (= [{:name "Cat" :taxonomy-uri "urn:cats"}]
             (vec (:categories entry))))))
  (testing "RSS 0.93 description type override and pubDate"
    (let [feed (parse-feed
                (str "<rss version=\"0.93\"><channel><title>T</title><link>L</link><description>D</description>"
                     "<item><title>I</title><link>L1</link>"
                     "<description type=\"text/plain\">Plain</description>"
                     "<pubDate>Mon, 01 Jan 2020 10:00:00 GMT</pubDate>"
                     "<expirationDate>Tue, 02 Jan 2020 10:00:00 GMT</expirationDate>"
                     "</item></channel></rss>"))
          entry (first (:entries feed))]
      (is (= {:mode nil :type "text/plain" :value "Plain"} (:description entry)))
      (is (= #inst "2020-01-01T10:00:00.000-00:00" (:published-date entry)))))
  (testing "RSS 0.94 channel categories merge, author and guid mapping"
    (let [feed (parse-feed
                (str "<rss version=\"0.94\"><channel>"
                     "<title>T</title><link>L</link><description>D</description>"
                     "<category domain=\"urn:feed\">Feed Cat</category>"
                     "<dc:subject xmlns:dc=\"http://purl.org/dc/elements/1.1/\">DC Cat</dc:subject>"
                     "<item><title>I1</title><link>https://example.com/1</link>"
                     "<author>Item Author</author>"
                     "<guid isPermaLink=\"true\">urn:item:1</guid>"
                     "<comments>https://example.com/1#comments</comments>"
                     "</item>"
                     "<item><title>I2</title><link>https://example.com/2</link>"
                     "<guid isPermaLink=\"false\">urn:item:2</guid>"
                     "</item>"
                     "</channel></rss>"))
          [e1 e2] (:entries feed)]
      ;; RSS 0.94 has no configured module parsers, so dc:subject is foreign markup.
      (is (= [{:name "Feed Cat" :taxonomy-uri "urn:feed"}]
             (vec (get-in feed [:info :categories]))))
      (is (= "Item Author" (:author e1)))
      (is (= "urn:item:1" (:uri e1)))
      (is (= "https://example.com/1" (:link e1)))
      (is (= "https://example.com/1#comments" (:comments e1)))
      (is (= "urn:item:2" (:uri e2)))
      (is (= "https://example.com/2" (:link e2))))))

(deftest rss20-parser-fields-and-guid-quirks
  (let [feed (parse-feed
              (str "<rss version=\"2.0\"><channel>"
                   "<title>T</title><link>L</link>"
                   "<item><title>No desc</title><link>https://example.com/1</link>"
                   "<author>Author</author>"
                   "<guid isPermaLink=\"TRUE\">urn:1</guid>"
                   "<comments>https://example.com/1#c</comments>"
                   "</item>"
                   "</channel></rss>"))
        entry (first (:entries feed))]
    (is (= "rss_2.0" (get-in feed [:info :feed-type])))
    (is (nil? (get-in feed [:info :description])))
    (is (= "Author" (:author entry)))
    (is (= "urn:1" (:uri entry)))
    (is (= "https://example.com/1" (:link entry)))
    (is (= "https://example.com/1#c" (:comments entry)))))

(deftest rss20-wns-normalizes-feed-type-and-uses-namespace
  (let [feed (parse-feed
              (str "<rss version=\"2.0\" xmlns=\"http://backend.userland.com/rss2\">"
                   "<channel><title>T</title><link>L</link><description>D</description>"
                   "<item><title>I</title><link>https://example.com/1</link>"
                   "<description>Entry</description>"
                   "<enclosure url=\"https://example.com/a.mp3\" length=\"1\" type=\"audio/mpeg\"/>"
                   "<category>Cat</category>"
                   "</item></channel></rss>"))
        entry (first (:entries feed))]
    (is (= "rss_2.0" (get-in feed [:info :feed-type])))
    (is (= "T" (get-in feed [:info :title])))
    (is (= "I" (:title entry)))
    (is (= "https://example.com/1" (:link entry)))
    (is (= {:mode nil :type "text/html" :value "Entry"} (:description entry)))
    ;; ROME's RSS092 code reads enclosures/categories without a namespace; in
    ;; backend-namespace documents those elements are not matched.
    (is (= () (:enclosures entry)))
    (is (= () (:categories entry)))))

(deftest rss10-parses-rdf-about-description-content-and-modules
  (let [feed (parse-feed
              (str "<rdf:RDF xmlns:rdf=\"http://www.w3.org/1999/02/22-rdf-syntax-ns#\" "
                   "xmlns=\"http://purl.org/rss/1.0/\" "
                   "xmlns:dc=\"http://purl.org/dc/elements/1.1/\">"
                   "<channel rdf:about=\"https://example.com/feed.rdf\">"
                   "<title>T</title><link>https://example.com/</link><description>D</description>"
                   "<dc:creator>Feed Author</dc:creator>"
                   "</channel>"
                   "<item rdf:about=\"https://example.com/1\">"
                   "<title>I</title><link>https://example.com/other</link>"
                   "<description>Entry desc</description>"
                   "<content:encoded xmlns:content=\"http://purl.org/rss/1.0/modules/content/\">Encoded</content:encoded>"
                   "<dc:creator>Entry Author</dc:creator>"
                   "</item>"
                   "</rdf:RDF>"))
        entry (first (:entries feed))]
    (is (= "rss_1.0" (get-in feed [:info :feed-type])))
    (is (= "https://example.com/feed.rdf" (get-in feed [:info :uri])))
    (is (= "Feed Author" (get-in feed [:info :author])))
    (is (= "https://example.com/1" (:uri entry)))
    (is (= "https://example.com/other" (:link entry)))
    (is (= {:mode nil :type "text/plain" :value "Entry desc"} (:description entry)))
    (is (= [{:mode nil :type "html" :value "Encoded"}] (vec (:contents entry))))
    (is (= "Entry Author" (:author entry)))))
