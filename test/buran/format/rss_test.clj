(ns buran.format.rss-test
  (:require [buran.format :as format]
            [buran.output :as output]
            [buran.xml :as xml]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer :all])
  (:import [java.io File]
           [java.util Locale TimeZone]
           [org.jdom2 Document]
           [org.jdom2.input SAXBuilder]))

(def ^:private rss-feed-types
  ["rss_0.9" "rss_0.91N" "rss_0.91U" "rss_0.92"
   "rss_0.93" "rss_0.94" "rss_1.0" "rss_2.0"])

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

(defn- parse-xml [^String s & [{:keys [allow-doctypes]}]]
  (format/parse (xml/parse s {:allow-doctypes (boolean allow-doctypes)})
                (Locale/US)))

(defn- golden-files []
  (->> (.listFiles (io/file "test/buran/golden"))
       (filter #(and (.isFile ^File %)
                     (.endsWith (.getName ^File %) ".edn")
                     (not= "edge-cases.edn" (.getName ^File %))))
       (sort-by #(.getName ^File %))))

(defn- rss-goldens []
  (->> (golden-files)
       (map (fn [^File f] [(.getName f) (edn/read-string (slurp f))]))
       (filter (fn [[_ g]] (str/starts-with? (get-in g [:parsed :info :feed-type]) "rss_")))))

(defn- generated-xml [feed pretty?]
  (let [document (format/generate feed)
        encoding (get-in feed [:info :encoding])]
    (output/output document {:pretty-print pretty?
                             :encoding     encoding})))

(deftest fixture-rss-parsing-matches-golden
  (doseq [[file-name golden] (rss-goldens)]
    (let [fixture (io/file "test/buran/fixtures" (:fixture golden))
          actual  (parse-xml (slurp fixture))]
      (testing file-name
        (is (= (:parsed golden) actual))))))

(deftest fixture-rss-generation-matches-golden
  (doseq [[file-name golden] (rss-goldens)
          feed-type rss-feed-types
          pretty? [false true]]
    (let [feed     (assoc-in (:parsed golden) [:info :feed-type] feed-type)
          expected (get (:outputs golden) [feed-type pretty?])
          actual   (try
                     (generated-xml feed pretty?)
                     (catch Throwable t
                       {:error-message (.getMessage t)}))]
      (testing (str file-name " " feed-type " pretty=" pretty?)
        (is (= expected actual))))))

(deftest rss-version-detection
  (let [channel "<channel><title>T</title><link>L</link><description>D</description><item><title>I</title><link>IL</link></item></channel>"]
    (is (= "rss_0.91U"
           (get-in (parse-xml (str "<rss version=\"0.91\">" channel "</rss>"))
                   [:info :feed-type])))
    (is (= "rss_0.91N"
           (get-in (parse-xml
                    (str "<?xml version=\"1.0\"?>"
                         "<!DOCTYPE rss PUBLIC \"-//Netscape Communications//DTD RSS 0.91//EN\" "
                         "\"http://my.netscape.com/publish/formats/rss-0.91.dtd\">"
                         "<rss version=\"0.91\">" channel "</rss>")
                    {:allow-doctypes true})
                   [:info :feed-type])))
    (doseq [[version expected] [["0.92" "rss_0.92"]
                                ["0.93" "rss_0.93"]
                                ["0.94" "rss_0.94"]
                                ["2.0" "rss_2.0"]
                                [nil "rss_2.0"]]]
      (let [open (if version
                   (str "<rss version=\"" version "\">")
                   "<rss>")]
        (is (= expected
               (get-in (parse-xml (str open channel "</rss>"))
                       [:info :feed-type]))
            (str "version " version))))))

(deftest rss20-with-namespace-detects-as-rss20
  (let [xml-str (str "<?xml version=\"1.0\"?>"
                     "<rss version=\"2.0\" xmlns=\"http://backend.userland.com/rss2\">"
                     "<channel><title>T</title><link>L</link>"
                     "<description>D</description></channel></rss>")
        parsed  (parse-xml xml-str)]
    (is (= "rss_2.0" (get-in parsed [:info :feed-type])))
    (is (= "T" (get-in parsed [:info :title])))))

(deftest rss10-rdf-detection-and-uri
  (let [xml-str (str "<?xml version=\"1.0\"?>"
                     "<rdf:RDF xmlns:rdf=\"http://www.w3.org/1999/02/22-rdf-syntax-ns#\" "
                     "xmlns=\"http://purl.org/rss/1.0/\">"
                     "<channel rdf:about=\"https://example.com/feed.rdf\">"
                     "<title>T</title><link>https://example.com/</link>"
                     "<description>D</description>"
                     "<items><rdf:Seq><rdf:li rdf:resource=\"https://example.com/1\"/></rdf:Seq></items>"
                     "</channel>"
                     "<item rdf:about=\"https://example.com/1\">"
                     "<title>I</title><link>https://example.com/1</link>"
                     "<description>Entry desc</description>"
                     "<content:encoded xmlns:content=\"http://purl.org/rss/1.0/modules/content/\">Encoded</content:encoded>"
                     "</item></rdf:RDF>")
        parsed  (parse-xml xml-str)]
    (is (= "rss_1.0" (get-in parsed [:info :feed-type])))
    (is (= "https://example.com/feed.rdf" (get-in parsed [:info :uri])))
    (let [entry (first (:entries parsed))]
      (is (= "https://example.com/1" (:uri entry)))
      (is (= "https://example.com/1" (:link entry)))
      (is (= {:mode nil :type "text/plain" :value "Entry desc"}
             (:description entry)))
      (is (= [{:mode nil :type "html" :value "Encoded"}]
             (vec (:contents entry))))
      (is (nil? (:foreign-markup entry))))))

(deftest rss20-mixed-description-and-guid
  (let [xml-str (str "<rss version=\"2.0\"><channel><title>T</title><link>L</link><description>D</description>"
                     "<item><title>I</title><link>https://example.com/i</link>"
                     "<description>Hello <b>bold</b><![CDATA[ & cdata]]></description>"
                     "<guid isPermaLink=\"false\">urn:item:1</guid>"
                     "<enclosure url=\"https://example.com/a.mp3\" length=\"12\" type=\"audio/mpeg\"/>"
                     "<category domain=\"https://example.com/cats\">Cat</category>"
                     "<category>   </category>"
                     "<dc:creator xmlns:dc=\"http://purl.org/dc/elements/1.1/\">DC Author</dc:creator>"
                     "</item></channel></rss>")
        parsed  (parse-xml xml-str)
        entry   (first (:entries parsed))]
    (is (= "https://example.com/i" (:link entry)))
    (is (= "urn:item:1" (:uri entry)))
    (is (= "text/html" (get-in entry [:description :type])))
    (is (= "Hello <b>bold</b> & cdata" (get-in entry [:description :value])))
    (is (= "DC Author" (:author entry)))
    (is (= [{:url "https://example.com/a.mp3" :type "audio/mpeg" :length 12}]
           (vec (:enclosures entry))))
    (is (= [{:name "Cat" :taxonomy-uri "https://example.com/cats"}]
           (vec (:categories entry))))
    (is (nil? (:foreign-markup entry)))))

(deftest rss-generates-description-atom-link-and-modules
  (let [feed {:info {:feed-type "rss_2.0"
                     :title "T"
                     :link "https://example.com/"
                     :description nil
                     :language "en"
                     :copyright "Copy"
                     :published-date #inst "2020-01-01T00:00:00.000-00:00"
                     :author "Feed Author"
                     :categories [{:name "Cat" :taxonomy-uri nil}]}
              :entries [{:title "I"
                         :link "https://example.com/1"
                         :author ""
                         :published-date #inst "2020-01-02T00:00:00.000-00:00"
                         :categories [{:name "Entry Cat" :taxonomy-uri nil}]
                         :enclosures [{:url "https://example.com/a" :type "audio/mpeg" :length 5}]
                         :contents [{:mode nil :type "html" :value "<p>Body</p>"}]
                         :foreign-markup [[:custom/x {:xmlns/custom "urn:custom"} "v"]]}]
              :foreign-markup [[:atom/link {:xmlns/atom "http://www.w3.org/2005/Atom"
                                            :href "self" :rel "self"}]]}
        dom  (format/generate feed)
        xml-s (output/output dom {:pretty-print false
                                  :encoding "UTF-8"})]
    (is (instance? Document dom))
    (is (str/includes? xml-s "<description />"))
    (is (str/includes? xml-s "<atom:link xmlns:atom=\"http://www.w3.org/2005/Atom\" href=\"self\" rel=\"self\" />"))
    (is (str/includes? xml-s "<category>Cat</category>"))
    (is (str/includes? xml-s "<dc:subject>Cat</dc:subject>"))
    (is (str/includes? xml-s "<dc:creator>Feed Author</dc:creator>"))
    (is (str/includes? xml-s "<dc:date>2020-01-01T00:00:00Z</dc:date>"))
    (is (str/includes? xml-s "<dc:rights>Copy</dc:rights>"))
    (is (str/includes? xml-s "<dc:language>en</dc:language>"))
    (is (str/includes? xml-s "<guid>https://example.com/1</guid>"))
    (is (str/includes? xml-s "<custom:x xmlns:custom=\"urn:custom\">v</custom:x>"))))

(deftest rss-generation-validation-errors
  (testing "invalid feed type"
    (is (thrown? clojure.lang.ExceptionInfo
                 (format/generate {:info {:feed-type "rss_9.9"}})))
    (is (= "Invalid feed type [rss_9.9]"
           (try
             (format/generate {:info {:feed-type "rss_9.9"}})
             (catch Throwable t (.getMessage t))))))
  (testing "RSS 2.0 missing channel title"
    (is (= "Invalid rss_2.0 feed, missing channel title"
           (try
             (format/generate {:info {:feed-type "rss_2.0"}
                               :entries []})
             (catch Throwable t (.getMessage t))))))
  (testing "RSS 0.9 item count"
    (is (str/starts-with?
         (try
           (format/generate {:info {:feed-type "rss_0.9"
                                    :title "T" :link "L" :description "D"}
                             :entries []})
           (catch Throwable t (.getMessage t)))
         "Invalid rss_0.9 feed, item count is 0"))))

(deftest rss-stylesheet-is-prepended
  (let [feed {:info {:feed-type "rss_2.0"
                     :title "T" :link "L" :description "D"
                     :style-sheet "https://example.com/feed.xsl"}
              :entries []}
        dom  (format/generate feed)
        xml-s (output/output dom {:pretty-print false :encoding "UTF-8"})]
    (is (str/starts-with?
         xml-s
         "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\r\n<?xml-stylesheet type=\"text/xsl\" href=\"https://example.com/feed.xsl\"?>"))))

(deftest rss20-channel-generator-categories-description-and-namespaces
  (let [feed {:info {:feed-type "rss_2.0"
                     :title "T"
                     :link "https://example.com/"
                     :description nil
                     :generator "Gen"
                     :categories [{:name "Cat" :taxonomy-uri nil}]
                     :image {:title "Img"
                             :url "https://example.com/i.png"
                             :link "https://example.com/"
                             :width 88
                             :height 31}}
              :entries []}
        xml  (output/output (format/generate feed)
                            {:pretty-print false :encoding "UTF-8"})]
    (is (str/starts-with?
         xml
         "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\r\n<rss xmlns:dc=\"http://purl.org/dc/elements/1.1/\" version=\"2.0\">"))
    (is (str/includes? xml "<description />"))
    (is (str/includes? xml "<generator>Gen</generator>"))
    (is (str/includes? xml "<category>Cat</category>"))
    (is (str/includes? xml "<dc:subject>Cat</dc:subject>"))
    (is (str/includes? xml "<image><title>Img</title><url>https://example.com/i.png</url><link>https://example.com/</link><width>88</width><height>31</height></image>"))
    (doseq [unused ["xmlns:content=" "xmlns:rdf=" "xmlns:taxo=" "xmlns:sy="]]
      (is (not (str/includes? xml unused)) unused))))

(deftest rss20-item-author-comments-guid-enclosures
  (let [feed {:info {:feed-type "rss_2.0"
                     :title "T" :link "L" :description "D"}
              :entries [{:title "I"
                         :link "https://example.com/i"
                         :uri "urn:i"
                         :authors [{:name "A" :email "a@example.com" :uri nil}]
                         :comments "https://example.com/i#c"
                         :enclosures [{:url "https://example.com/1"
                                       :type "audio/mpeg" :length 1}
                                      {:url "https://example.com/2"
                                       :type "audio/ogg" :length 2}]}]}
        xml  (output/output (format/generate feed)
                            {:pretty-print false :encoding "UTF-8"})]
    (is (str/includes? xml "<item><title>I</title><link>https://example.com/i</link>"))
    (is (str/includes? xml "<enclosure url=\"https://example.com/1\" length=\"1\" type=\"audio/mpeg\" />"))
    (is (str/includes? xml "<enclosure url=\"https://example.com/2\" length=\"2\" type=\"audio/ogg\" />"))
    (is (str/includes? xml "<author>a@example.com</author>"))
    (is (str/includes? xml "<comments>https://example.com/i#c</comments>"))
    (is (str/includes? xml "<guid isPermaLink=\"false\">urn:i</guid>"))))

(defn- generation-error [feed]
  (try
    (format/generate feed)
    nil
    (catch Throwable t t)))

(defn- generation-error-message [feed]
  (some-> (generation-error feed) .getMessage))

(deftest rss090-root-ordering-image-textinput-and-foreign-markup
  (let [feed {:info {:feed-type  "rss_0.9"
                     :encoding   "UTF-8"
                     :title      "T"
                     :link       "L"
                     :description "D"
                     :image      {:title "Img" :url "U" :link "IL"
                                  :width 88 :height 31 :description "Ignored"}
                     :text-input {:title "Search" :description "Find"
                                  :name "q" :link "SL"}}
              :entries [{:title "I"
                         :link "IL"
                         :description {:type "text/html" :value "Ignored"}
                         :contents [{:mode nil :type "html" :value "Ignored"}]
                         :foreign-markup [[:x/entry {:xmlns/x "urn:x"} "Entry Foreign"]]}]
              :foreign-markup [[:x/note {:xmlns/x "urn:x"} "Feed Foreign"]]}
        xml (generated-xml feed false)]
    (is (= (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\r\n"
                "<rdf:RDF xmlns:rdf=\"http://www.w3.org/1999/02/22-rdf-syntax-ns#\""
                " xmlns=\"http://my.netscape.com/rdf/simple/0.9/\">"
                "<channel><title>T</title><link>L</link><description>D</description></channel>"
                "<image><title>Img</title><url>U</url><link>IL</link></image>"
                "<textInput><title>Search</title><description>Find</description>"
                "<name>q</name><link>SL</link></textInput>"
                "<item><title>I</title><link>IL</link>"
                "<x:entry xmlns:x=\"urn:x\">Entry Foreign</x:entry></item>"
                "<x:note xmlns:x=\"urn:x\">Feed Foreign</x:note></rdf:RDF>\r\n")
           xml))
    (is (not (str/includes? xml "content:encoded")))
    (is (not (str/includes? xml "xmlns:content=")))))

(deftest rss091-userland-fields-ordering-content-and-doctype
  (let [feed {:info {:feed-type       "rss_0.91U"
                     :encoding        "UTF-8"
                     :title           "T"
                     :link            "L"
                     :description     "D"
                     :language        "en-US"
                     :rating          "12345678901234567890"
                     :copyright       "C"
                     :published-date  #inst "2020-01-01T00:00:00.000-00:00"
                     :last-build-date #inst "2020-01-02T00:00:00.000-00:00"
                     :docs            "Docs"
                     :managing-editor "Ed"
                     :web-master      "Web"
                     :generator       "Gen"
                     :skip-hours      [1 24]
                     :skip-days       ["Monday" "Tuesday"]
                     :image           {:title "Img" :url "U" :link "IL"
                                       :width 88 :height 31 :description "Logo"}
                     :text-input      {:title "Search" :description "Find"
                                       :name "q" :link "SL"}}
              :entries [{:title "I"
                         :link "https://example.com/1"
                         :description {:type "text/plain" :value "Plain"}
                         :contents [{:mode nil :type "html" :value "<p>Body</p>"}]
                         :foreign-markup [[:x/entry {:xmlns/x "urn:x"} "Entry Foreign"]]}]
              :foreign-markup [[:x/note {:xmlns/x "urn:x"} "Feed Foreign"]]}
        xml (generated-xml feed false)]
    (is (= (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\r\n"
                "<rss xmlns:content=\"http://purl.org/rss/1.0/modules/content/\" version=\"0.91\">"
                "<channel><title>T</title><link>L</link><description>D</description>"
                "<language>en-US</language><rating>12345678901234567890</rating>"
                "<copyright>C</copyright>"
                "<pubDate>Wed, 01 Jan 2020 00:00:00 GMT</pubDate>"
                "<lastBuildDate>Thu, 02 Jan 2020 00:00:00 GMT</lastBuildDate>"
                "<docs>Docs</docs><managingEditor>Ed</managingEditor>"
                "<webMaster>Web</webMaster>"
                "<skipHours><hour>1</hour><hour>24</hour></skipHours>"
                "<skipDays><day>Monday</day><day>Tuesday</day></skipDays>"
                "<image><title>Img</title><url>U</url><link>IL</link>"
                "<width>88</width><height>31</height><description>Logo</description></image>"
                "<textInput><title>Search</title><description>Find</description>"
                "<name>q</name><link>SL</link></textInput>"
                "<item><title>I</title><link>https://example.com/1</link>"
                "<x:entry xmlns:x=\"urn:x\">Entry Foreign</x:entry>"
                "<description>Plain</description>"
                "<content:encoded>&lt;p&gt;Body&lt;/p&gt;</content:encoded></item>"
                "</channel></rss>\r\n")
           xml))
    (is (not (str/includes? xml "x:note")))
    (is (not (str/includes? xml "<generator>")))))

(deftest rss091-userland-purges-unused-content-namespace
  (let [feed {:info {:feed-type "rss_0.91U"
                     :encoding "UTF-8"
                     :title "T" :link "L" :description "D" :language "en"}
              :entries [{:title "I" :link "IL"}]}
        xml (generated-xml feed false)]
    (is (= (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\r\n"
                "<rss version=\"0.91\"><channel><title>T</title><link>L</link>"
                "<description>D</description><language>en</language>"
                "<item><title>I</title><link>IL</link></item></channel></rss>\r\n")
           xml))))

(deftest rss091-netscape-doctype-textinput-and-hour-format
  (let [feed {:info {:feed-type "rss_0.91N"
                     :encoding "UTF-8"
                     :title "T" :link "L" :description "D" :language "en"
                     :skip-hours [0 23]
                     :text-input {:title "Search" :description "Find"
                                  :name "q" :link "SL"}}
              :entries [{:title "I" :link "IL"}]
              :foreign-markup [[:x/note {:xmlns/x "urn:x"} "Feed Foreign"]]}
        xml (generated-xml feed false)]
    (is (= (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\r\n"
                "<!DOCTYPE rss PUBLIC \"-//Netscape Communications//DTD RSS 0.91//EN\""
                " \"http://my.netscape.com/publish/formats/rss-0.91.dtd\">"
                "<rss version=\"0.91\"><channel><title>T</title><link>L</link>"
                "<description>D</description><language>en</language>"
                "<skipHours><hour>0</hour><hour>23</hour></skipHours>"
                "<textinput><title>Search</title><description>Find</description>"
                "<name>q</name><link>SL</link></textinput>"
                "<item><title>I</title><link>IL</link></item></channel></rss>\r\n")
           xml))))

(deftest rss092-094-generator-fields-versioning-and-validation
  (let [base     {:info {:feed-type "rss_0.92"
                         :encoding "UTF-8"
                         :title "T" :link "L" :description "D"
                         :language "en"}
                  :entries [{:title "I"
                             :link "IL"
                             :description {:type "text/html" :value "Hello"}
                             :categories [{:name "Cat" :taxonomy-uri "urn:cat"}]
                             :enclosures [{:url "https://example.com/a"
                                           :type "audio/mpeg" :length 1}
                                          {:url "https://example.com/b"
                                           :type "audio/ogg" :length 2}]
                             :published-date #inst "2020-01-02T00:00:00.000-00:00"}]}
        message-of (fn [feed]
                     (let [e (generation-error feed)]
                       (is (= :buran/generate-error (:type (ex-data e))))
                       (.getMessage e)))]
    (testing "RSS 0.92 caps enclosures and omits pubDate"
      (is (= (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\r\n"
                  "<rss version=\"0.92\"><channel><title>T</title><link>L</link>"
                  "<description>D</description><language>en</language>"
                  "<item><title>I</title><link>IL</link>"
                  "<description>Hello</description>"
                  "<enclosure url=\"https://example.com/a\" length=\"1\" type=\"audio/mpeg\" />"
                  "<category domain=\"urn:cat\">Cat</category></item>"
                  "</channel></rss>\r\n")
             (generated-xml base false))))
    (testing "RSS 0.93 emits all enclosures and item pubDate"
      (let [feed (assoc-in base [:info :feed-type] "rss_0.93")]
        (is (= (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\r\n"
                    "<rss version=\"0.93\"><channel><title>T</title><link>L</link>"
                    "<description>D</description><language>en</language>"
                    "<item><title>I</title><link>IL</link>"
                    "<description>Hello</description>"
                    "<enclosure url=\"https://example.com/a\" length=\"1\" type=\"audio/mpeg\" />"
                    "<enclosure url=\"https://example.com/b\" length=\"2\" type=\"audio/ogg\" />"
                    "<category domain=\"urn:cat\">Cat</category>"
                    "<pubDate>Thu, 02 Jan 2020 00:00:00 GMT</pubDate></item>"
                    "</channel></rss>\r\n")
               (generated-xml feed false)))))
    (testing "RSS 0.94 adds description type and no expirationDate"
      (let [feed (assoc-in base [:info :feed-type] "rss_0.94")]
        (is (= (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\r\n"
                    "<rss version=\"0.94\"><channel><title>T</title><link>L</link>"
                    "<description>D</description><language>en</language>"
                    "<item><title>I</title><link>IL</link>"
                    "<description type=\"text/html\">Hello</description>"
                    "<enclosure url=\"https://example.com/a\" length=\"1\" type=\"audio/mpeg\" />"
                    "<enclosure url=\"https://example.com/b\" length=\"2\" type=\"audio/ogg\" />"
                    "<category domain=\"urn:cat\">Cat</category>"
                    "<pubDate>Thu, 02 Jan 2020 00:00:00 GMT</pubDate></item>"
                    "</channel></rss>\r\n")
               (generated-xml feed false)))))
    (testing "RSS 0.92-0.94 relaxed validation messages"
      (doseq [feed-type ["rss_0.92" "rss_0.93" "rss_0.94"]]
        (let [feed (assoc-in base [:info :feed-type] feed-type)
              min-feed (assoc-in (dissoc feed :entries) [:info :title] nil)]
          (is (= (str "Invalid " feed-type " feed, missing channel title")
                 (message-of min-feed)))
          (is (nil? (generation-error
                     (-> feed
                         (assoc-in [:info :title] "")
                         (assoc :entries [])))))
          (is (= (str "Invalid " feed-type " feed, missing image url")
                 (message-of (assoc-in feed [:info :image] {:title "Img"}))))
          (is (= (str "Invalid " feed-type " feed, missing textInput name")
                 (message-of (assoc-in feed [:info :text-input]
                                       {:title "S" :description "D" :link "SL"}))))))
      (let [feed (assoc-in base [:info :feed-type] "rss_0.92")]
        (is (nil? (generation-error
                   (assoc feed :entries [{:link "IL"}]))))))))

(deftest rss10-generator-rdf-structure-modules-and-validation
  (let [feed {:info {:feed-type "rss_1.0"
                     :encoding "UTF-8"
                     :uri "https://example.com/feed.rdf"
                     :title "T" :link "L" :description "D"}
              :entries [{:title "I" :link "IL" :uri "urn:i"
                         :description {:type "text/plain" :value "Desc"}
                         :contents [{:mode nil :type "html" :value "<p>Body</p>"}]}]
              :foreign-markup [[:x/note {:xmlns/x "urn:x"} "Feed Foreign"]]}
        xml  (generated-xml feed false)]
    (testing "RSS 1.0 RDF root, channel Seq, item fields, content and foreign markup"
      (is (= (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\r\n"
                  "<rdf:RDF xmlns:rdf=\"http://www.w3.org/1999/02/22-rdf-syntax-ns#\""
                  " xmlns=\"http://purl.org/rss/1.0/\""
                  " xmlns:content=\"http://purl.org/rss/1.0/modules/content/\">"
                  "<channel rdf:about=\"https://example.com/feed.rdf\">"
                  "<title>T</title><link>L</link><description>D</description>"
                  "<items><rdf:Seq><rdf:li rdf:resource=\"urn:i\" /></rdf:Seq></items>"
                  "</channel>"
                  "<item rdf:about=\"urn:i\"><title>I</title><link>IL</link>"
                  "<description>Desc</description>"
                  "<content:encoded>&lt;p&gt;Body&lt;/p&gt;</content:encoded>"
                  "</item>"
                  "<x:note xmlns:x=\"urn:x\">Feed Foreign</x:note>"
                  "</rdf:RDF>\r\n")
             xml)))
    (testing "RSS 1.0 module generation and validation"
      (let [message-of (fn [f]
                         (let [e (generation-error f)]
                           (is (= :buran/generate-error (:type (ex-data e))))
                           (.getMessage e)))
            with-author (assoc-in feed [:entries 0 :author] "Entry Author")
            xml2 (generated-xml with-author false)]
        (is (str/includes? xml2 "<dc:creator>Entry Author</dc:creator></item>"))
        (is (and (str/includes? xml2
                                " xmlns:content=\"http://purl.org/rss/1.0/modules/content/\"")
                 (str/includes? xml2
                                " xmlns:dc=\"http://purl.org/dc/elements/1.1/\">")))
        (is (= "Invalid rss_1.0 feed, missing channel title"
               (message-of (assoc-in feed [:info :title] nil))))
        (is (= "Invalid rss_1.0 feed, missing image link"
               (message-of (assoc-in feed [:info :image]
                                     {:title "Img" :url "U"}))))
        (is (= "Invalid rss_1.0 feed, missing textInput link"
               (message-of (assoc-in feed [:info :text-input]
                                     {:title "S" :description "D" :name "q"}))))
        (is (= "Invalid rss_1.0 feed, missing item link"
               (message-of (assoc feed :entries [{:title "I"}]))))))))

(deftest rss090-and-rss091-validation-messages
  (let [rss090 {:info {:feed-type "rss_0.9"
                       :title "T" :link "L" :description "D"}
                :entries [{:title "I" :link "IL"}]}
        rss091 {:info {:feed-type "rss_0.91U"
                       :title "T" :link "L" :description "D" :language "en"}
                :entries [{:title "I" :link "IL"}]}
        message-of (fn [feed]
                     (let [e (generation-error feed)]
                       (is (= :buran/generate-error (:type (ex-data e))))
                       (.getMessage e)))]
    (testing "RSS 0.90 limits and item count"
      (is (= "Invalid rss_0.9 feed, channel titleexceeds 40 length"
             (message-of
              (assoc-in rss090 [:info :title] (apply str (repeat 41 "x"))))))
      (is (= "Invalid rss_0.9 feed, textInput descriptionexceeds 100 length"
             (message-of
              (assoc-in rss090 [:info :text-input]
                        {:title "S" :description (apply str (repeat 101 "x"))
                         :name "q" :link "SL"}))))
      (is (= "Invalid rss_0.9 feed, item count is 0 it must be between 1 an 15"
             (message-of (assoc rss090 :entries []))))
      (is (= "Invalid rss_0.9 feed, item count is 16 it must be between 1 an 15"
             (message-of
              (assoc rss090 :entries (vec (repeat 16 {:title "I" :link "IL"})))))))
    (testing "RSS 0.91 Userland validation"
      (is (= "Invalid rss_0.91U feed, missing channel language"
             (message-of (assoc-in rss091 [:info :language] nil))))
      (is (= "Invalid rss_0.91U feed, channel descriptionshort of 1 length"
             (message-of (assoc-in rss091 [:info :description] ""))))
      (is (= "Invalid rss_0.91U feed, channel ratingshort of 20 length"
             (message-of (assoc-in rss091 [:info :rating] "short"))))
      (is (= "Invalid hour value 0, it must be between 1 and 24"
             (message-of (assoc-in rss091 [:info :skip-hours] [0]))))
      (is (= "Invalid hour value 25, it must be between 1 and 24"
             (message-of (assoc-in rss091 [:info :skip-hours] [25]))))
      (is (= "Invalid rss_0.91U feed, textInput nameexceeds 20 length"
             (message-of
              (assoc-in rss091 [:info :text-input]
                        {:title "S" :description "D" :name (apply str (repeat 21 "x"))
                         :link "SL"}))))
      (is (= "Invalid rss_0.91U feed, image widthexceeds 3 length"
             (message-of
              (assoc-in rss091 [:info :image]
                        {:title "Img" :url "U" :width 1000}))))
      (is (= "Invalid rss_0.91U feed, item titleexceeds 100 length"
             (message-of
              (assoc rss091 :entries
                     [{:title (apply str (repeat 101 "x")) :link "IL"}]))))
      (is (= "Invalid rss_0.91U feed, item descriptionexceeds 500 length"
             (message-of
              (assoc rss091 :entries
                     [{:title "I" :link "IL"
                       :description {:type "text/plain"
                                     :value (apply str (repeat 501 "x"))}}])))))
    (testing "RSS 0.91 Netscape hour validation"
      (let [rss091n {:info (assoc (:info rss091) :feed-type "rss_0.91N")
                     :entries (:entries rss091)}]
        (is (= "Invalid hour value 24, it must be between 0 and 23"
               (message-of
                (assoc-in rss091n [:info :skip-hours] [24]))))))))
