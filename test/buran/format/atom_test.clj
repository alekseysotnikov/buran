(ns buran.format.atom-test
  (:require [buran.format :as format]
            [buran.output :as output]
            [buran.xml :as xml]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer :all])
  (:import [java.io File]
           [java.util Locale TimeZone]
           [org.jdom2 Document]))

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

(defn- parse-xml [^String s]
  (format/parse (xml/parse s) (Locale/US)))

(defn- atom03
  ([inner] (atom03 inner ""))
  ([inner ns-decls]
   (str "<feed xmlns=\"http://purl.org/atom/ns#\"" ns-decls ">"
        inner "</feed>")))

(defn- golden-files []
  (->> (.listFiles (io/file "test/buran/golden"))
       (filter #(and (.isFile ^File %)
                     (.endsWith (.getName ^File %) ".edn")
                     (not= "edge-cases.edn" (.getName ^File %))))
       (sort-by #(.getName ^File %))))

(defn- goldens []
  (map (fn [^File f] [(.getName f) (edn/read-string (slurp f))])
       (golden-files)))

(defn- atom-goldens []
  (filter (fn [[_ g]] (= "atom_0.3" (get-in g [:parsed :info :feed-type])))
          (goldens)))

(defn- generated-xml [feed pretty?]
  (let [document (format/generate feed)
        encoding (get-in feed [:info :encoding])]
    (output/output document {:pretty-print pretty?
                             :encoding     encoding})))

(defn- generation-error [feed]
  (try
    (format/generate feed)
    nil
    (catch Throwable t t)))

(defn- generation-error-message [feed]
  (some-> (generation-error feed) .getMessage))

(deftest atom03-detection-and-fixtures
  (is (= "atom_0.3"
         (format/detect-feed-type
          (xml/parse (atom03 "<title>T</title>")))))
  (is (= "atom_0.3"
         (get-in (parse-xml (atom03 "<title>T</title>"))
                 [:info :feed-type])))
  (doseq [[file-name golden] (atom-goldens)]
    (testing file-name
      (let [fixture (io/file "test/buran/fixtures" (:fixture golden))
            actual  (parse-xml (slurp fixture))]
        (is (= (:parsed golden) actual)))))
  (doseq [[file-name golden] (goldens)
          pretty? [false true]]
    (let [feed     (assoc-in (:parsed golden) [:info :feed-type] "atom_0.3")
          expected (get (:outputs golden) ["atom_0.3" pretty?])
          actual   (try
                     (generated-xml feed pretty?)
                     (catch Throwable t
                       {:error-message (.getMessage t)}))]
      (testing (str file-name " pretty=" pretty?)
        (is (= expected actual))))))

(deftest atom03-parse-feed-fields
  (let [parsed (parse-xml
                (atom03
                 (str "<title type=\"text/html\" mode=\"escaped\">&lt;b&gt;T&lt;/b&gt;</title>"
                      "<tagline>Tag</tagline>"
                      "<id>urn:f</id>"
                      "<generator url=\"u\" version=\"v\">G</generator>"
                      "<copyright>C</copyright>"
                      "<info>Info</info>"
                      "<modified>2020-01-02T03:04:05Z</modified>"
                      "<contributor><name>C1</name><url>u1</url><email>c1@x</email></contributor>"
                      "<contributor><name>C2</name></contributor>"
                      "<author><name>A</name><url>u</url><email>a@x</email></author>"
                      "<author><name>B</name></author>")))]
    (is (= "<b>T</b>" (get-in parsed [:info :title])))
    (is (= "Tag" (get-in parsed [:info :description])))
    (is (= "urn:f" (get-in parsed [:info :uri])))
    (is (nil? (get-in parsed [:info :generator])))
    (is (= "C" (get-in parsed [:info :copyright])))
    (is (nil? (get-in parsed [:info :docs])))
    (is (= #inst "2020-01-02T03:04:05.000-00:00"
           (get-in parsed [:info :published-date])))
    (is (= [] (get-in parsed [:info :contributors])))
    (is (= [{:name "A" :email "a@x" :uri "u"}]
           (get-in parsed [:info :authors])))
    (is (= [] (get-in parsed [:info :links])))))

(deftest atom03-parse-links-and-legacy-link
  (let [parsed (parse-xml
                (atom03
                 (str "<link href=\"http://a\"/>"
                      "<link rel=\"alternate\" href=\"http://b\"/>"
                      "<link rel=\"self\" type=\"t\" href=\"http://c\"/>")))]
    (is (= "http://b" (get-in parsed [:info :link])))
    (is (= [{:hreflang nil :title nil :href "http://b" :type nil
             :rel "alternate" :length 0}
            {:hreflang nil :title nil :href "http://a" :type nil
             :rel "alternate" :length 0}
            {:hreflang nil :title nil :href "http://c" :type "t"
             :rel "self" :length 0}]
           (get-in parsed [:info :links]))))
  (let [entry (-> (parse-xml
                   (atom03
                    (str "<entry>"
                         "<link href=\"http://omit\" type=\"x\"/>"
                         "<link rel=\"alternate\" href=\"http://alt1\"/>"
                         "<link rel=\"alternate\" href=\"http://alt2\"/>"
                         "<link rel=\"enclosure\" type=\"audio/mpeg\" href=\"http://enc\"/>"
                         "</entry>")))
                  :entries first)]
    (is (nil? (:link entry)))
    (is (nil? (:uri entry)))
    (is (= [{:url "http://enc" :type "audio/mpeg" :length 0}]
           (:enclosures entry)))
    (is (= [{:hreflang nil :title nil :href "http://alt1" :type nil
             :rel "alternate" :length 0}
            {:hreflang nil :title nil :href "http://alt2" :type nil
             :rel "alternate" :length 0}
            {:hreflang nil :title nil :href "http://omit" :type "x"
             :rel "alternate" :length 0}]
           (:links entry))))
  (let [entry (-> (parse-xml
                   (atom03
                    (str "<entry>"
                         "<link rel=\"alternate\" type=\"text/html\" href=\"http://alt\"/>"
                         "<link rel=\"enclosure\" type=\"audio/mpeg\" href=\"http://enc\"/>"
                         "</entry>")))
                  :entries first)]
    (is (= "http://alt" (:link entry)))
    (is (= "http://alt" (:uri entry)))
    (is (= [{:hreflang nil :title nil :href "http://alt" :type "text/html"
             :rel "alternate" :length 0}]
           (:links entry)))
    (is (= [{:url "http://enc" :type "audio/mpeg" :length 0}]
           (:enclosures entry)))))

(deftest atom03-parse-authors-and-contributors
  (let [parsed (parse-xml
                (atom03
                 "<author><name>A</name><email>a@x</email><url>u</url></author>"
                 " xmlns:dc=\"http://purl.org/dc/elements/1.1/\""))
        parsed (parse-xml
                (str "<feed xmlns=\"http://purl.org/atom/ns#\" "
                     "xmlns:dc=\"http://purl.org/dc/elements/1.1/\">"
                     "<author><name>A</name><email>a@x</email><url>u</url></author>"
                     "<dc:creator>DC</dc:creator>"
                     "</feed>"))
        entry (-> (parse-xml
                   (atom03
                    (str "<entry>"
                         "<author><name>A</name><email>a@x</email></author>"
                         "<contributor><name>C</name></contributor>"
                         "<dc:creator xmlns:dc=\"http://purl.org/dc/elements/1.1/\">DCC</dc:creator>"
                         "</entry>")))
                  :entries first)]
    (is (= [{:name "A" :email "a@x" :uri "u"}]
           (get-in parsed [:info :authors])))
    (is (= "DC" (get-in parsed [:info :author])))
    (is (= "A" (:author entry)))
    (is (= [{:name "A" :email "a@x" :uri nil}] (:authors entry)))
    (is (= [] (:contributors entry)))))

(deftest atom03-parse-dc-sy-and-foreign-markup
  (let [dc-ns (str " xmlns:dc=\"http://purl.org/dc/elements/1.1/\"")
        sy-ns (str " xmlns:sy=\"http://purl.org/rss/1.0/modules/syndication/\"")
        parsed (parse-xml
                (str "<feed xmlns=\"http://purl.org/atom/ns#\""
                     " xmlns:dc=\"http://purl.org/dc/elements/1.1/\""
                     " xmlns:sy=\"http://purl.org/rss/1.0/modules/syndication/\">"
                     "<dc:creator>DC</dc:creator>"
                     "<dc:date>2020-01-01T00:00:00Z</dc:date>"
                     "<dc:rights>R</dc:rights>"
                     "<dc:language>en</dc:language>"
                     "<dc:subject>S</dc:subject>"
                     "<sy:updatePeriod>daily</sy:updatePeriod>"
                     "<sy:updateFrequency>2</sy:updateFrequency>"
                     "<sy:updateBase>2020-01-01T00:00:00Z</sy:updateBase>"
                     "<sy:bogus>x</sy:bogus>"
                     "</feed>"))]
    (is (= "DC" (get-in parsed [:info :author])))
    (is (= #inst "2020-01-01T00:00:00.000-00:00"
           (get-in parsed [:info :published-date])))
    (is (= "R" (get-in parsed [:info :copyright])))
    (is (= "en" (get-in parsed [:info :language])))
    (is (= [{:name "S" :taxonomy-uri nil}]
           (get-in parsed [:info :categories])))
    (is (nil? (:foreign-markup parsed))))
  (let [parsed (parse-xml
                (atom03
                 (str "<x:foo xmlns:x=\"urn:x\" a=\"1\">F</x:foo>"
                      "<dc:bogus xmlns:dc=\"http://purl.org/dc/elements/1.1/\">D</dc:bogus>"
                      "<entry><y:bar xmlns:y=\"urn:y\">B</y:bar></entry>")
                 (str " xmlns:dc=\"http://purl.org/dc/elements/1.1/\"")))]
    (is (= [[:x/foo {:a "1" :xmlns/x "urn:x"} "F"]
            [:dc/bogus {:xmlns/dc "http://purl.org/dc/elements/1.1/"} "D"]]
           (:foreign-markup parsed)))
    (is (= [[:y/bar {:xmlns/y "urn:y"} "B"]]
           (:foreign-markup (first (:entries parsed)))))
    (is (= [] (:contributors (first (:entries parsed))))))
  (let [parsed (parse-xml
                (atom03
                 (str "<dc:creator xmlns:dc=\"http://purl.org/dc/elements/1.1/\">C</dc:creator>"
                      "<dc:foo xmlns:dc=\"http://purl.org/dc/elements/1.1/\">X</dc:foo>")))]
    (is (= "C" (get-in parsed [:info :author])))
    (is (nil? (:foreign-markup parsed))))
  (let [parsed (parse-xml
                (atom03
                 "<dc:foo xmlns:dc=\"http://purl.org/dc/elements/1.1/\">X</dc:foo>"))]
    (is (= [[:dc/foo {:xmlns/dc "http://purl.org/dc/elements/1.1/"} "X"]]
           (:foreign-markup parsed)))))

(deftest atom03-parse-content-modes
  (let [parsed (parse-xml (atom03 "<title type=\"text/html\">a <b xmlns=\"http://purl.org/atom/ns#\">x</b> c</title>"))
        title  (get-in parsed [:info :title])]
    (is (= "a <b>x</b> c" title)))
  (let [parsed (parse-xml
                (atom03
                 (str "<title mode=\"xml\">"
                      "<a xmlns=\"http://purl.org/atom/ns#\">"
                      "<b xmlns=\"http://purl.org/atom/ns#\">x</b>tail"
                      "</a></title>")))]
    (is (= "<a><b xmlns=\"http://purl.org/atom/ns#\">x</b>tail</a>"
           (get-in parsed [:info :title]))))
  (let [parsed (parse-xml (atom03 "<title mode=\"base64\">  aMOpbGxv\nIOKYgw==  </title>"))]
    (is (= "héllo ☃" (get-in parsed [:info :title]))))
  (let [parsed (parse-xml (atom03 "<title mode=\"base64\">!!!</title>"))]
    (is (= "" (get-in parsed [:info :title]))))
  (let [entry (-> (parse-xml
                   (atom03
                    (str "<entry>"
                         "<title type=\"text/html\" mode=\"escaped\">&lt;b&gt;E&lt;/b&gt;</title>"
                         "<summary type=\"text/html\" mode=\"escaped\">&lt;p&gt;S&lt;/p&gt;</summary>"
                         "<content type=\"text/plain\" mode=\"base64\">aGVsbG8=</content>"
                         "</entry>")))
                  :entries first)]
    (is (= "<b>E</b>" (:title entry)))
    (is (= {:mode nil :type "text/html" :value "<p>S</p>"} (:description entry)))
    (is (= [{:mode "base64" :type "text/plain" :value "hello"}]
           (:contents entry)))))

(deftest atom03-parse-entry-fields-and-dates
  (let [entry (-> (parse-xml
                   (atom03
                    (str "<entry>"
                         "<id>urn:e</id>"
                         "<modified>2020-01-02T00:00:00Z</modified>"
                         "<issued>2020-01-03T00:00:00Z</issued>"
                         "<created>2020-01-04T00:00:00Z</created>"
                         "</entry>")))
                  :entries first)]
    (is (= "urn:e" (:uri entry)))
    (is (= #inst "2020-01-02T00:00:00.000-00:00" (:published-date entry)))
    (is (nil? (:updated-date entry))))
  (let [entry (-> (parse-xml
                   (atom03 "<entry><issued>2020-01-03T00:00:00Z</issued><created>2020-01-04T00:00:00Z</created></entry>"))
                  :entries first)]
    (is (= #inst "2020-01-03T00:00:00.000-00:00" (:published-date entry))))
  (let [entry (-> (parse-xml
                   (atom03 "<entry><created>2020-01-04T00:00:00Z</created></entry>"))
                  :entries first)]
    (is (= #inst "2020-01-04T00:00:00.000-00:00" (:published-date entry))))
  (let [entry (-> (parse-xml
                   (atom03
                    (str "<entry><title>E</title>"
                         "<dc:date xmlns:dc=\"http://purl.org/dc/elements/1.1/\">2020-01-01T00:00:00Z</dc:date>"
                         "</entry>")))
                  :entries first)]
    (is (= "E" (:title entry)))
    (is (= #inst "2020-01-01T00:00:00.000-00:00" (:published-date entry)))
    (is (= "" (:author entry))))
  (let [entry (-> (parse-xml
                   (atom03
                    (str "<entry>"
                         "<dc:date xmlns:dc=\"http://purl.org/dc/elements/1.1/\">2020-01-01T00:00:00Z</dc:date>"
                         "<modified>2020-01-02T00:00:00Z</modified>"
                         "</entry>")))
                  :entries first)]
    (is (= #inst "2020-01-02T00:00:00.000-00:00" (:published-date entry))))
  (let [parsed (parse-xml
                (atom03
                 (str "<dc:date xmlns:dc=\"http://purl.org/dc/elements/1.1/\">2020-01-01T00:00:00Z</dc:date>"
                      "<modified>2020-01-02T00:00:00Z</modified>")))]
    (is (= #inst "2020-01-02T00:00:00.000-00:00"
           (get-in parsed [:info :published-date])))))

(deftest atom03-parse-style-sheet
  (let [xml-str (str "<?xml version=\"1.0\"?>\n"
                     "<?xml-stylesheet type=\"text/xsl\" href=\"feed.xsl\"?>\n"
                     "<feed xmlns=\"http://purl.org/atom/ns#\"><title>T</title></feed>")
        parsed  (parse-xml xml-str)]
    (is (= "feed.xsl" (get-in parsed [:info :style-sheet])))
    (is (= "T" (get-in parsed [:info :title])))))

(deftest atom03-parse-errors
  (doseq [[mode message] [["XML" "Invalid mode [XML]"]
                          ["bad" "Invalid mode [bad]"]
                          ["ESCAPED" "Invalid mode [ESCAPED]"]]]
    (let [error (try
                  (parse-xml (atom03 (str "<title mode=\"" mode "\">x</title>")))
                  nil
                  (catch Throwable t t))]
      (testing mode
        (is (some? error))
        (is (= message (.getMessage error)))
        (is (= :buran/parse-error (:type (ex-data error))))))))

(def ^:private feed-base
  {:info {:feed-type "atom_0.3" :encoding "UTF-8" :title "T"}
   :entries []})

(def ^:private entry-base
  {:info {:feed-type "atom_0.3" :encoding "UTF-8" :title "F"}})

(deftest atom03-generate-feed-fields
  (is (instance? Document (format/generate feed-base)))
  (is (= (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\r\n"
              "<feed xmlns=\"http://purl.org/atom/ns#\" version=\"0.3\">"
              "<title>T</title></feed>\r\n")
         (generated-xml feed-base false)))
  (let [feed {:info {:feed-type "atom_0.3"
                     :encoding "UTF-8"
                     :title "T"
                     :link "https://scalar"
                     :links [{:rel nil :href "https://nil" :type "text/plain" :length 0}
                             {:rel "alternate" :href "https://alt" :type "text/html" :length 0}
                             {:rel "enclosure" :href "https://encl" :type "audio/mpeg" :length 5}
                             {:rel "  " :href "https://spaces" :length 0}]
                     :author "FeedAuthor"
                     :authors [{:name "A1" :email "a1@x" :uri "u1"}
                               {:name "A2"}]
                     :contributors [{:name "C1"}]
                     :description "Tag"
                     :uri "urn:feed"
                     :generator "Gen"
                     :copyright "Copy"
                     :published-date #inst "2020-01-02T03:04:05.000-00:00"
                     :language "en"
                     :style-sheet "style.xsl"
                     :categories [{:name "Cat" :taxonomy-uri nil}
                                  {:name "Tax" :taxonomy-uri "urn:tax"}]
                     :image {:title "Img" :url "https://img"}
                     :icon {:url "https://icon"}
                     :docs "docs"}
              :entries []
              :foreign-markup [[:x/f {:xmlns/x "urn:x"} "Foreign"]]}]
    (is (= (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\r\n"
                "<?xml-stylesheet type=\"text/xsl\" href=\"style.xsl\"?>"
                "<feed xmlns=\"http://purl.org/atom/ns#\""
                " xmlns:dc=\"http://purl.org/dc/elements/1.1/\""
                " xmlns:rdf=\"http://www.w3.org/1999/02/22-rdf-syntax-ns#\""
                " xmlns:taxo=\"http://purl.org/rss/1.0/modules/taxonomy/\""
                " version=\"0.3\">"
                "<title>T</title>"
                "<link type=\"text/plain\" href=\"https://nil\" />"
                "<link rel=\"alternate\" type=\"text/html\" href=\"https://alt\" />"
                "<link rel=\"  \" href=\"https://spaces\" />"
                "<link rel=\"enclosure\" type=\"audio/mpeg\" href=\"https://encl\" />"
                "<author><name>A1</name><url>u1</url><email>a1@x</email></author>"
                "<tagline>Tag</tagline>"
                "<id>urn:feed</id>"
                "<copyright>Copy</copyright>"
                "<modified>2020-01-02T03:04:05Z</modified>"
                "<dc:creator>FeedAuthor</dc:creator>"
                "<dc:subject>Cat</dc:subject>"
                "<dc:subject><rdf:Description><taxo:topic rdf:resource=\"urn:tax\" />"
                "<rdf:value>Tax</rdf:value></rdf:Description></dc:subject>"
                "<dc:date>2020-01-02T03:04:05Z</dc:date>"
                "<dc:language>en</dc:language>"
                "<dc:rights>Copy</dc:rights></feed>\r\n")
           (generated-xml feed false))))
  (let [feed (assoc feed-base
                    :info (assoc (:info feed-base) :title nil :description "")
                    :entries [])]
    (is (= (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\r\n"
                "<feed xmlns=\"http://purl.org/atom/ns#\" version=\"0.3\">"
                "<title /><tagline /></feed>\r\n")
           (generated-xml feed false))))
  (let [feed (assoc feed-base
                    :info (assoc (:info feed-base) :title nil :description nil))]
    (is (= (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\r\n"
                "<feed xmlns=\"http://purl.org/atom/ns#\" version=\"0.3\">"
                "<title /></feed>\r\n")
           (generated-xml feed false))))
  (testing "scalar feed link becomes alternate when no links exist"
    (let [feed (assoc-in feed-base [:info :link] "https://scalar")]
      (is (str/includes? (generated-xml feed false)
                         "<link rel=\"alternate\" href=\"https://scalar\" />")))))

(deftest atom03-generate-entry-fields
  (let [feed (assoc entry-base
                    :entries [{:title "E"
                               :link "https://scalar"
                               :uri "urn:e"
                               :links [{:rel nil :href "https://nil" :type "text/plain" :length 0}
                                       {:rel "alternate" :href "https://alt" :type "text/html" :length 0}
                                       {:rel "related" :href "https://rel" :type "text/plain" :length 0
                                        :title "LT" :hreflang "fr"}]
                               :enclosures [{:url "https://enc" :type "audio/mpeg" :length 12}]
                               :author "ScalarAuth"
                               :authors [{:name "A1" :email "a1@x" :uri "u1"}
                                         {:name "A2"}]
                               :contributors [{:name "C1"}]
                               :description {:type "text/html" :value "<p>D</p>" :mode "base64"}
                               :contents [{:type "text/plain" :value "hello" :mode "base64"}
                                          {:type "application/xml" :value "<a xmlns='urn:x'>v</a>" :mode "xml"}
                                          {:type "text/html" :value "<b>esc</b>" :mode "escaped"}]
                               :published-date #inst "2020-01-02T00:00:00.000-00:00"
                               :updated-date #inst "2020-03-04T00:00:00.000-00:00"
                               :comments "https://comments"
                               :categories [{:name "EC" :taxonomy-uri nil}]
                               :foreign-markup [[:x/item {:xmlns/x "urn:x"} "Foreign"]]}])]
    (is (= (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\r\n"
                "<feed xmlns=\"http://purl.org/atom/ns#\""
                " xmlns:dc=\"http://purl.org/dc/elements/1.1/\" version=\"0.3\">"
                "<title>F</title><entry>"
                "<title>E</title>"
                "<link type=\"text/plain\" href=\"https://nil\" />"
                "<link rel=\"alternate\" type=\"text/html\" href=\"https://alt\" />"
                "<link rel=\"related\" type=\"text/plain\" href=\"https://rel\" />"
                "<link rel=\"enclosure\" type=\"audio/mpeg\" href=\"https://enc\" />"
                "<author><name>A1</name><url>u1</url><email>a1@x</email></author>"
                "<id>urn:e</id>"
                "<modified>2020-01-02T00:00:00Z</modified>"
                "<issued>2020-01-02T00:00:00Z</issued>"
                "<summary type=\"text/html\" mode=\"escaped\">&lt;p&gt;D&lt;/p&gt;</summary>"
                "<content type=\"text/plain\" mode=\"base64\">aGVsbG8=</content>"
                "<content type=\"application/xml\" mode=\"xml\"><a xmlns=\"urn:x\">v</a></content>"
                "<content type=\"text/html\" mode=\"escaped\">&lt;b&gt;esc&lt;/b&gt;</content>"
                "<dc:creator>ScalarAuth</dc:creator>"
                "<dc:date>2020-01-02T00:00:00Z</dc:date>"
                "</entry></feed>\r\n")
           (generated-xml feed false))))
  (testing "missing author emits empty name; title/description nil"
    (let [feed (assoc entry-base :entries [{:title "E"}])]
      (is (= (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\r\n"
                  "<feed xmlns=\"http://purl.org/atom/ns#\" version=\"0.3\">"
                  "<title>F</title><entry><title>E</title>"
                  "<author><name /></author></entry></feed>\r\n")
             (generated-xml feed false))))
    (let [feed (assoc entry-base :entries [{}])]
      (is (= (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\r\n"
                  "<feed xmlns=\"http://purl.org/atom/ns#\" version=\"0.3\">"
                  "<title>F</title><entry><title />"
                  "<author><name /></author></entry></feed>\r\n")
             (generated-xml feed false)))))
  (testing "description with nil type and value still emits escaped summary"
    (let [feed (assoc entry-base
                      :entries [{:title "E"
                                 :description {:type nil :value nil}}])]
      (is (str/includes? (generated-xml feed false)
                         "<summary mode=\"escaped\" />"))))
  (testing "scalar entry link becomes alternate; authors win over scalar"
    (let [feed (assoc entry-base
                      :entries [{:title "E" :link "https://scalar" :author "Scalar"}])]
      (is (= (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\r\n"
                  "<feed xmlns=\"http://purl.org/atom/ns#\""
                  " xmlns:dc=\"http://purl.org/dc/elements/1.1/\" version=\"0.3\">"
                  "<title>F</title><entry><title>E</title>"
                  "<link rel=\"alternate\" href=\"https://scalar\" />"
                  "<author><name>Scalar</name></author>"
                  "<dc:creator>Scalar</dc:creator></entry></feed>\r\n")
             (generated-xml feed false))))
    (let [feed (assoc entry-base
                      :entries [{:title "E"
                                 :author "Scalar"
                                 :authors [{:name "A1" :email "a1@x" :uri "u1"}
                                           {:name "A2"}]}])]
      (is (= (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\r\n"
                  "<feed xmlns=\"http://purl.org/atom/ns#\""
                  " xmlns:dc=\"http://purl.org/dc/elements/1.1/\" version=\"0.3\">"
                  "<title>F</title><entry><title>E</title>"
                  "<author><name>A1</name><url>u1</url><email>a1@x</email></author>"
                  "<dc:creator>Scalar</dc:creator></entry></feed>\r\n")
             (generated-xml feed false))))))

(deftest atom03-generate-content-modes
  (let [with-content (fn [content]
                       (generated-xml
                        (assoc entry-base :entries [{:title "E" :contents [content]}])
                        false))]
    (is (= (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\r\n"
                "<feed xmlns=\"http://purl.org/atom/ns#\" version=\"0.3\">"
                "<title>F</title><entry><title>E</title><author><name /></author>"
                "<content type=\"text/plain\" mode=\"xml\">just text</content>"
                "</entry></feed>\r\n")
           (with-content {:type "text/plain" :value "just text" :mode "xml"})))
    (is (= (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\r\n"
                "<feed xmlns=\"http://purl.org/atom/ns#\" version=\"0.3\">"
                "<title>F</title><entry><title>E</title><author><name /></author>"
                "<content type=\"text/plain\" mode=\"xml\" />"
                "</entry></feed>\r\n")
           (with-content {:type "text/plain" :value "" :mode "xml"})))
    (is (= (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\r\n"
                "<feed xmlns=\"http://purl.org/atom/ns#\" version=\"0.3\">"
                "<title>F</title><entry><title>E</title><author><name /></author>"
                "<content type=\"application/xml\" mode=\"xml\">"
                "<a xmlns=\"\">1</a><b xmlns=\"\">2</b></content>"
                "</entry></feed>\r\n")
           (with-content {:type "application/xml" :value "<a>1</a><b>2</b>" :mode "xml"})))
    (is (= (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\r\n"
                "<feed xmlns=\"http://purl.org/atom/ns#\" version=\"0.3\">"
                "<title>F</title><entry><title>E</title><author><name /></author>"
                "<content type=\"application/xml\" mode=\"xml\">"
                "text <x:a xmlns:x=\"urn:x\">a</x:a> tail <b xmlns=\"\">B</b></content>"
                "</entry></feed>\r\n")
           (with-content {:type "application/xml"
                          :value "text <x:a xmlns:x='urn:x'>a</x:a> tail <b>B</b>"
                          :mode "xml"})))
    (is (= (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\r\n"
                "<feed xmlns=\"http://purl.org/atom/ns#\" version=\"0.3\">"
                "<title>F</title><entry><title>E</title><author><name /></author>"
                "<content type=\"application/xml\" mode=\"xml\">"
                "<!-- c --><?pi x?><a xmlns=\"\">t</a></content>"
                "</entry></feed>\r\n")
           (with-content {:type "application/xml"
                          :value "<!-- c --><?pi x?><a>t</a>"
                          :mode "xml"})))
    (is (= (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\r\n"
                "<feed xmlns=\"http://purl.org/atom/ns#\" version=\"0.3\">"
                "<title>F</title><entry><title>E</title><author><name /></author>"
                "<content type=\"application/xml\" mode=\"xml\">"
                "<a xmlns=\"urn:x\"><b>c</b></a></content>"
                "</entry></feed>\r\n")
           (with-content {:type "application/xml"
                          :value "<a xmlns='urn:x'><b>c</b></a>"
                          :mode "xml"})))
    (is (= (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\r\n"
                "<feed xmlns=\"http://purl.org/atom/ns#\" version=\"0.3\">"
                "<title>F</title><entry><title>E</title><author><name /></author>"
                "<content type=\"text/plain\" mode=\"escaped\">a &amp; &lt;b&gt; \"q\"</content>"
                "</entry></feed>\r\n")
           (with-content {:type "text/plain" :value "a & <b> \"q\"" :mode "escaped"})))
    (is (= (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\r\n"
                "<feed xmlns=\"http://purl.org/atom/ns#\" version=\"0.3\">"
                "<title>F</title><entry><title>E</title><author><name /></author>"
                "<content type=\"text/plain\" mode=\"base64\">aGVsbG8=</content>"
                "</entry></feed>\r\n")
           (with-content {:type "text/plain" :value "hello" :mode "base64"})))
    (is (= (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\r\n"
                "<feed xmlns=\"http://purl.org/atom/ns#\" version=\"0.3\">"
                "<title>F</title><entry><title>E</title><author><name /></author>"
                "<content type=\"text/plain\" mode=\"base64\">aMOpbGxvIOKYgw==</content>"
                "</entry></feed>\r\n")
           (with-content {:type "text/plain" :value "héllo ☃" :mode "base64"})))))

(deftest atom03-generate-errors
  (doseq [[content message] [[{:type "text/plain" :value "x"} "Invalid mode [null]"]
                             [{:type "text/plain" :value "x" :mode "XML"} "Invalid mode [XML]"]
                             [{:type "text/plain" :value "x" :mode "bad"} "Invalid mode [bad]"]]]
    (let [feed (assoc entry-base
                      :entries [{:title "E" :contents [content]}])
          error (generation-error feed)]
      (testing message
        (is (some? error))
        (is (= message (.getMessage error)))
        (is (= :buran/generate-error (:type (ex-data error)))))))
  (let [feed (assoc entry-base
                    :entries [{:title "E"
                               :contents [{:type "application/xml"
                                           :value "<x:a>"
                                           :mode "xml"}]}])
        error (generation-error feed)]
    (is (some? error))
    (is (= "Invalid XML" (.getMessage error)))
    (is (= :buran/generate-error (:type (ex-data error))))
    (is (some? (.getCause ^Throwable error)))))

;; ---------------------------------------------------------------------------
;; Atom 1.0

(defn- atom10
  ([inner] (atom10 inner ""))
  ([inner & ns-decls]
   (str "<feed xmlns=\"http://www.w3.org/2005/Atom\"" (apply str ns-decls) ">"
        inner "</feed>")))

(defn- atom10-goldens []
  (filter (fn [[_ g]] (= "atom_1.0" (get-in g [:parsed :info :feed-type])))
          (goldens)))

(deftest atom10-detection-and-fixtures
  (is (= "atom_1.0"
         (format/detect-feed-type
          (xml/parse (atom10 "<title>T</title>")))))
  (is (= "atom_1.0"
         (get-in (parse-xml (atom10 "<title>T</title>"))
                 [:info :feed-type])))
  (is (nil? (format/detect-feed-type
             (xml/parse "<feed xmlns=\"urn:other\"><title>T</title></feed>"))))
  (doseq [[file-name golden] (atom10-goldens)]
    (testing file-name
      (let [fixture (io/file "test/buran/fixtures" (:fixture golden))
            actual  (parse-xml (slurp fixture))]
        (is (= (:parsed golden) actual)))))
  (doseq [[file-name golden] (goldens)
          pretty? [false true]]
    (let [feed     (assoc-in (:parsed golden) [:info :feed-type] "atom_1.0")
          expected (get (:outputs golden) ["atom_1.0" pretty?])
          actual   (try
                     (generated-xml feed pretty?)
                     (catch Throwable t
                       {:error-message (.getMessage t)}))]
      (testing (str file-name " pretty=" pretty?)
        (is (= expected actual))))))

(deftest atom10-parse-feed-fields
  (let [parsed (parse-xml
                (atom10
                 (str "<title type=\"text/html\">&lt;b&gt;T&lt;/b&gt;</title>"
                      "<subtitle>Sub</subtitle>"
                      "<id>urn:f</id>"
                      "<generator uri=\"u\" version=\"v\">G</generator>"
                      "<rights>R</rights>"
                      "<icon>ic</icon>"
                      "<logo>lg</logo>"
                      "<updated>2020-01-02T03:04:05Z</updated>"
                      "<category term=\"C1\" scheme=\"S1\" label=\"L1\"/>"
                      "<author><name>A1</name><uri>u1</uri><email>a1@x</email></author>"
                      "<author><name>A2</name></author>"
                      "<contributor><name>C1</name><uri>cu1</uri><email>c1@x</email></contributor>"
                      "<link href=\"http://nil\"/>"
                      "<link rel=\"alternate\" href=\"http://altern\" type=\"text/html\""
                      " title=\"LT\" hreflang=\"fr\" length=\" 42\"/>"
                      "<link rel=\"self\" href=\"http://self\" length=\"bad\"/>")))]
    (is (= "<b>T</b>" (get-in parsed [:info :title])))
    (is (= "Sub" (get-in parsed [:info :description])))
    (is (= "urn:f" (get-in parsed [:info :uri])))
    (is (nil? (get-in parsed [:info :generator])))
    (is (= "R" (get-in parsed [:info :copyright])))
    (is (= {:title nil :url "ic" :width nil :description nil :height nil :link nil}
           (get-in parsed [:info :icon])))
    (is (= {:title nil :url "lg" :width nil :description nil :height nil :link nil}
           (get-in parsed [:info :image])))
    (is (= #inst "2020-01-02T03:04:05.000-00:00"
           (get-in parsed [:info :published-date])))
    (is (= [] (get-in parsed [:info :categories])))
    (is (= [{:name "A1" :email "a1@x" :uri "u1"}
            {:name "A2" :email nil :uri nil}]
           (get-in parsed [:info :authors])))
    (is (= [{:name "C1" :email "c1@x" :uri "cu1"}]
           (get-in parsed [:info :contributors])))
    (is (= "http://nil" (get-in parsed [:info :link])))
    (is (= [{:hreflang nil :title nil :href "http://nil" :type nil
             :rel "alternate" :length 0}
            {:hreflang "fr" :title "LT" :href "http://altern" :type "text/html"
             :rel "alternate" :length 42}
            {:hreflang nil :title nil :href "http://self" :type nil
             :rel "self" :length 0}]
           (get-in parsed [:info :links]))))
  (let [parsed (parse-xml
                (str "<?xml version=\"1.0\"?>"
                     "<?xml-stylesheet type=\"text/xsl\" href=\"feed.xsl\"?>"
                     "<feed xmlns=\"http://www.w3.org/2005/Atom\">"
                     "<title>T</title><link rel=\"  \" href=\"http://blank\"/>"
                     "</feed>"))]
    (is (= "feed.xsl" (get-in parsed [:info :style-sheet])))
    (is (= [{:hreflang nil :title nil :href "http://blank" :type nil
             :rel "  " :length 0}
            {:hreflang nil :title nil :href "http://blank" :type nil
             :rel "  " :length 0}]
           (get-in parsed [:info :links])))))

(deftest atom10-parse-entry-fields
  (let [parsed (parse-xml
                (atom10
                 (str "<entry>"
                      "<title type=\"html\">&lt;i&gt;E&lt;/i&gt;</title>"
                      "<id>urn:e</id>"
                      "<updated>2020-01-02T00:00:00Z</updated>"
                      "<published>2020-01-03T00:00:00Z</published>"
                      "<summary type=\"html\">&lt;p&gt;S&lt;/p&gt;</summary>"
                      "<content type=\"html\">&lt;b&gt;C&lt;/b&gt;</content>"
                      "<content type=\"text\">second</content>"
                      "<rights>ER</rights>"
                      "<category term=\"EC\" scheme=\"ES\" label=\"EL\"/>"
                      "<link rel=\"alternate\" href=\"http://alt\" type=\"text/html\""
                      " title=\"T\" hreflang=\"de\" length=\"7\"/>"
                      "<link rel=\"enclosure\" href=\"http://enc\" type=\"audio/mpeg\""
                      " length=\"9\"/>"
                      "<link rel=\"related\" href=\"http://rel\"/>"
                      "<author><name>EA</name><uri>eu</uri><email>ee</email></author>"
                      "<contributor><name>ECON</name></contributor>"
                      "<source><id>urn:src</id><title>ST</title>"
                      "<updated>2018-01-01T00:00:00Z</updated></source>"
                      "<dc:creator>EDC</dc:creator>"
                      "<dc:date>2017-01-01T00:00:00Z</dc:date>"
                      "<re:rank>2</re:rank>"
                      "</entry>"
                      "<entry><title>E2</title><dc:creator>EDC2</dc:creator>"
                      "<dc:date>2016-01-01T00:00:00Z</dc:date></entry>"
                      "<entry><title>E3</title>"
                      "<link rel=\"alternate\" href=\"http://alt3\"/>"
                      "<link rel=\"alternate\" href=\"http://alt3b\"/></entry>")
                 " xmlns:dc=\"http://purl.org/dc/elements/1.1/\""
                 " xmlns:re=\"http://purl.org/atompub/rank/1.0\""))]
    (let [[e1 e2 e3] (:entries parsed)]
      (is (= "<i>E</i>" (:title e1)))
      (is (= "urn:e" (:uri e1)))
      (is (= #inst "2020-01-02T00:00:00.000-00:00" (:updated-date e1)))
      (is (= #inst "2020-01-03T00:00:00.000-00:00" (:published-date e1)))
      (is (= {:mode nil :type "html" :value "<p>S</p>"} (:description e1)))
      (is (= [{:mode nil :type "html" :value "<b>C</b>"}] (:contents e1)))
      (is (= "EA" (:author e1)))
      (is (= [{:name "EA" :email "ee" :uri "eu"}] (:authors e1)))
      (is (= [{:name "ECON" :email nil :uri nil}] (:contributors e1)))
      (is (= [{:name "EC" :taxonomy-uri "ES"}] (:categories e1)))
      (is (= "http://alt" (:link e1)))
      (is (= [{:hreflang "de" :title "T" :href "http://alt" :type "text/html"
               :rel "alternate" :length 7}
              {:hreflang nil :title nil :href "http://enc" :type "audio/mpeg"
               :rel "enclosure" :length 9}
              {:hreflang nil :title nil :href "http://rel" :type nil
               :rel "related" :length 0}]
             (:links e1)))
      (is (= [{:url "http://enc" :type "audio/mpeg" :length 9}]
             (:enclosures e1)))
      (is (= [[:re/rank {:xmlns/re "http://purl.org/atompub/rank/1.0"} "2"]]
             (:foreign-markup e1)))
      (is (= "E2" (:title e2)))
      (is (= "EDC2" (:author e2)))
      (is (= #inst "2016-01-01T00:00:00.000-00:00" (:published-date e2)))
      (is (nil? (:updated-date e2)))
      (is (nil? (:uri e2)))
      (is (nil? (:link e2)))
      (is (= [] (:links e2)))
      (is (= [] (:contents e2)))
      (is (nil? (:description e2)))
      (is (nil? (:foreign-markup e2)))
      (is (= "http://alt3" (:link e3)))
      (is (= "http://alt3" (:uri e3)))
      (is (= ["http://alt3" "http://alt3b"]
             (mapv :href (:links e3))))
      (is (= "http://alt3b" (:href (second (:links e3))))))))

(deftest atom10-parse-content-types
  (let [parsed (parse-xml
                (atom10
                 (str "<title type=\"xhtml\">"
                      "<div xmlns=\"http://www.w3.org/2005/Atom\">Hi <b>bold</b></div>"
                      "</title>"
                      "<entry>"
                      "<content type=\"xhtml\">"
                      "<div xmlns=\"http://www.w3.org/2005/Atom\"><p>P</p>"
                      "<x:y xmlns:x=\"urn:x\">Y</x:y></div></content>"
                      "</entry>"
                      "<entry><summary type=\"application/xml\">"
                      "<a xmlns=\"http://www.w3.org/2005/Atom\">1</a>"
                      "<b xmlns=\"urn:b\">2</b>"
                      "</summary></entry>"
                      "<entry><content type=\"text\">plain "
                      "<b xmlns=\"http://www.w3.org/2005/Atom\">ignored</b> tail"
                      "</content></entry>"
                      "<entry><summary>plain</summary><content>body</content></entry>")))]
    (is (= "<div>Hi <b xmlns=\"http://www.w3.org/2005/Atom\">bold</b></div>"
           (get-in parsed [:info :title])))
    (let [[e1 e2 e3 e4] (:entries parsed)]
      (is (= [{:mode nil :type "xhtml"
               :value "<div><p xmlns=\"http://www.w3.org/2005/Atom\">P</p><x:y xmlns:x=\"urn:x\">Y</x:y></div>"}]
             (:contents e1)))
      (is (= {:mode nil :type "application/xml"
              :value "<a>1</a><b xmlns=\"urn:b\">2</b>"}
             (:description e2)))
      (is (= [{:mode nil :type "text" :value "plain  tail"}]
             (:contents e3)))
      (is (= {:mode nil :type nil :value "plain"} (:description e4)))
      (is (= [{:mode nil :type nil :value "body"}] (:contents e4))))))

(deftest atom10-parse-modules-and-foreign-markup
  (let [parsed (parse-xml
                (atom10
                 (str "<title>T</title>"
                      "<updated>2020-01-02T03:04:05Z</updated>"
                      "<rights>R</rights>"
                      "<dc:creator>DC</dc:creator>"
                      "<dc:date>2019-01-01T00:00:00Z</dc:date>"
                      "<dc:rights>DCR</dc:rights>"
                      "<dc:language>en</dc:language>"
                      "<dc:subject>DS</dc:subject>"
                      "<sy:updatePeriod>hourly</sy:updatePeriod>"
                      "<sy:updateFrequency>2</sy:updateFrequency>"
                      "<x:foo xmlns:x=\"urn:x\" a=\"1\">F</x:foo>"
                      "<entry><y:bar xmlns:y=\"urn:y\">B</y:bar></entry>")
                 (str " xmlns:dc=\"http://purl.org/dc/elements/1.1/\""
                      " xmlns:sy=\"http://purl.org/rss/1.0/modules/syndication/\"")))]
    (is (= "DC" (get-in parsed [:info :author])))
    (is (= #inst "2020-01-02T03:04:05.000-00:00"
           (get-in parsed [:info :published-date])))
    (is (= "R" (get-in parsed [:info :copyright])))
    (is (= "en" (get-in parsed [:info :language])))
    (is (= [{:name "DS" :taxonomy-uri nil}]
           (get-in parsed [:info :categories])))
    (is (= [[:x/foo {:a "1" :xmlns/x "urn:x"} "F"]]
           (:foreign-markup parsed)))
    (is (= [[:y/bar {:xmlns/y "urn:y"} "B"]]
           (:foreign-markup (first (:entries parsed))))))
  (let [parsed (parse-xml
                (atom10
                 (str "<dc:creator xmlns:dc=\"http://purl.org/dc/elements/1.1/\">C</dc:creator>"
                      "<dc:foo xmlns:dc=\"http://purl.org/dc/elements/1.1/\">X</dc:foo>")))]
    (is (= "C" (get-in parsed [:info :author])))
    (is (nil? (:foreign-markup parsed)))))

(deftest atom10-parse-duplicate-and-ordered-children
  (let [parsed (parse-xml
                (atom10
                 (str "<title>First</title><title>Second</title>"
                      "<subtitle>Sub1</subtitle><subtitle>Sub2</subtitle>"
                      "<id>urn:first</id><id>urn:second</id>"
                      "<rights>R1</rights><rights>R2</rights>"
                      "<icon>i1</icon><icon>i2</icon>"
                      "<logo>l1</logo><logo>l2</logo>"
                      "<updated>2020-01-01T00:00:00Z</updated>"
                      "<updated>2021-01-01T00:00:00Z</updated>"
                      "<link href=\"http://a\"/>"
                      "<link rel=\"self\" href=\"http://self\"/>"
                      "<link rel=\"alternate\" href=\"http://b\"/>"
                      "<category term=\"c1\"/><category term=\"c2\"/>"
                      "<author><name>A1</name></author>"
                      "<author><name>A2</name></author>"
                      "<contributor><name>C1</name></contributor>"
                      "<contributor><name>C2</name></contributor>"
                      "<entry><title>E1</title></entry>"
                      "<entry><title>E2</title></entry>")
                 " xmlns:a=\"http://www.w3.org/2005/Atom\""))]
    (is (= "First" (get-in parsed [:info :title])))
    (is (= "Sub1" (get-in parsed [:info :description])))
    (is (= "urn:first" (get-in parsed [:info :uri])))
    (is (= "R1" (get-in parsed [:info :copyright])))
    (is (= "i1" (get-in parsed [:info :icon :url])))
    (is (= "l1" (get-in parsed [:info :image :url])))
    (is (= #inst "2020-01-01T00:00:00.000Z"
           (get-in parsed [:info :published-date])))
    (is (= [{:name "A1" :email nil :uri nil}
            {:name "A2" :email nil :uri nil}]
           (get-in parsed [:info :authors])))
    (is (= [{:name "C1" :email nil :uri nil}
            {:name "C2" :email nil :uri nil}]
           (get-in parsed [:info :contributors])))
    (is (= ["http://a" "http://b" "http://self"]
           (mapv :href (get-in parsed [:info :links]))))
    (is (= ["E1" "E2"] (mapv :title (:entries parsed)))))
  (let [parsed (parse-xml
                (atom10
                 (str "<entry>"
                      "<title>First</title><title>Second</title>"
                      "<id>urn:e1</id><id>urn:e1b</id>"
                      "<updated>2020-01-01T00:00:00Z</updated>"
                      "<updated>2021-01-01T00:00:00Z</updated>"
                      "<published>2020-01-02T00:00:00Z</published>"
                      "<published>2021-01-02T00:00:00Z</published>"
                      "<summary>Sum1</summary><summary>Sum2</summary>"
                      "<content>Body1</content><content>Body2</content>"
                      "<rights>ER1</rights><rights>ER2</rights>"
                      "<category term=\"t1\" scheme=\"s1\" label=\"l1\"/>"
                      "<category term=\"t2\"/>"
                      "<link href=\"http://a\"/>"
                      "<link rel=\"  \" href=\"http://blank\"/>"
                      "<link rel=\"self\" href=\"http://self\"/>"
                      "<link rel=\"alternate\" href=\"http://b\"/>"
                      "<link rel=\"enclosure\" href=\"http://enc\""
                      " type=\"audio/mpeg\" length=\" 12 \"/>"
                      "<author><name>N1</name><name>N2</name>"
                      "<uri>u1</uri><uri>u2</uri>"
                      "<email>e1@x</email><email>e2@x</email></author>"
                      "<author><name>N3</name></author>"
                      "<contributor><name>C1</name></contributor>"
                      "<contributor><name>C2</name></contributor>"
                      "<x:one xmlns:x=\"urn:x\">1</x:one>"
                      "<x:two xmlns:x=\"urn:x\">2</x:two>"
                      "</entry>")))]
    (let [entry (first (:entries parsed))]
      (is (= "First" (:title entry)))
      (is (= "urn:e1" (:uri entry)))
      (is (= #inst "2020-01-01T00:00:00.000Z" (:updated-date entry)))
      (is (= #inst "2020-01-02T00:00:00.000Z" (:published-date entry)))
      (is (= {:mode nil :type nil :value "Sum1"} (:description entry)))
      (is (= [{:mode nil :type nil :value "Body1"}] (:contents entry)))
      (is (= [{:name "t1" :taxonomy-uri "s1"}
              {:name "t2" :taxonomy-uri nil}]
             (:categories entry)))
      (is (= ["http://a" "http://blank" "http://b"
              "http://blank" "http://self" "http://enc"]
             (mapv :href (:links entry))))
      (is (= "http://a" (:link entry)))
      (is (= [{:url "http://enc" :type "audio/mpeg" :length 12}]
             (:enclosures entry)))
      (is (= [{:name "N1" :email "e1@x" :uri "u1"}
              {:name "N3" :email nil :uri nil}]
             (:authors entry)))
      (is (= "N1" (:author entry)))
      (is (= [{:name "C1" :email nil :uri nil}
              {:name "C2" :email nil :uri nil}]
             (:contributors entry)))
      (is (= [[:x/one {:xmlns/x "urn:x"} "1"]
              [:x/two {:xmlns/x "urn:x"} "2"]]
             (:foreign-markup entry))))
    (let [parsed (parse-xml
                  (atom10
                   (str "<entry>"
                        "<link rel=\"alternate\" a:rel=\"self\""
                        " a:href=\"http://ns\" href=\"http://plain\""
                        " a:type=\"text/html\" title=\"T\""
                        " a:title=\"Ignored\"/>"
                        "<link a:rel=\"related\" a:href=\"http://related\"/>"
                        "</entry>")
                   " xmlns:a=\"http://www.w3.org/2005/Atom\""))
          entry (first (:entries parsed))]
      (is (= [{:hreflang nil :title "T" :href "http://plain"
               :type "text/html" :rel "alternate" :length 0}
              {:hreflang nil :title nil :href "http://related"
               :type nil :rel "related" :length 0}]
             (:links entry))))))

(deftest atom10-parse-errors
  (doseq [[label xml message]
          [["invalid sy period"
            (atom10 "<sy:updatePeriod>nope</sy:updatePeriod>"
                    " xmlns:sy=\"http://purl.org/rss/1.0/modules/syndication/\"")
            "Invalid period [nope]"]
           ["invalid sy frequency"
            (atom10 "<sy:updateFrequency>x</sy:updateFrequency>"
                    " xmlns:sy=\"http://purl.org/rss/1.0/modules/syndication/\"")
            "For input string: \"x\""]]]
    (testing label
      (let [error (try (parse-xml xml) nil (catch Throwable t t))]
        (is (some? error))
        (is (= message (.getMessage error)))
        (is (= :buran/parse-error (:type (ex-data error))))))))

(def ^:private atom10-feed-base
  {:info {:feed-type "atom_1.0" :encoding "UTF-8" :title "T"}
   :entries []})

(deftest atom10-generate-feed-fields
  (is (instance? Document (format/generate atom10-feed-base)))
  (is (= (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\r\n"
              "<feed xmlns=\"http://www.w3.org/2005/Atom\">"
              "<title>T</title><subtitle /></feed>\r\n")
         (generated-xml atom10-feed-base false)))
  (let [feed (assoc-in atom10-feed-base [:info :title] nil)]
    (is (= (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\r\n"
                "<feed xmlns=\"http://www.w3.org/2005/Atom\">"
                "<title /><subtitle /></feed>\r\n")
           (generated-xml feed false))))
  (let [feed
        {:info {:feed-type "atom_1.0"
                :encoding "UTF-8"
                :title "T"
                :description "Sub"
                :link "https://scalar"
                :links [{:rel nil :href "https://nil" :type "text/plain" :length 0}
                        {:rel "alternate" :href "https://alt" :type "text/html"
                         :length 3 :title "LT" :hreflang "fr"}
                        {:rel "self" :href "https://self" :length 0}]
                :author "FeedAuthor"
                :authors [{:name "A1" :email "a1@x" :uri "u1"}
                          {:name "A2"}]
                :contributors [{:name "C1" :uri "cu1" :email "c1@x"}]
                :categories [{:name "Cat" :taxonomy-uri nil}
                             {:name "Tax" :taxonomy-uri "urn:tax"}]
                :uri "urn:feed"
                :generator "Gen"
                :copyright "Copy"
                :published-date #inst "2020-01-02T03:04:05.000-00:00"
                :language "en"
                :image {:url "https://logo"}
                :icon {:url "https://icon"}}
         :entries [{:title "E"
                    :link "https://entry-scalar"
                    :uri "urn:e"
                    :links [{:rel nil :href "https://nil" :type "text/plain" :length 0}
                            {:rel "alternate" :href "https://alt" :type "text/html"
                             :length 0}
                            {:rel "related" :href "https://rel" :type "text/plain"
                             :length 0 :title "LT" :hreflang "fr"}
                            {:rel "enclosure" :href "https://existing-enc"
                             :type "audio/ogg" :length 4}]
                    :enclosures [{:url "https://enc" :type "audio/mpeg" :length 12}]
                    :author "ScalarAuth"
                    :authors [{:name "A1" :email "a1@x" :uri "u1"}
                              {:name "A2"}]
                    :contributors [{:name "C1"}]
                    :description {:type "text/html" :value "<p>D</p>"}
                    :contents [{:type "text/html" :value "<b>C</b>" :mode "escaped"}
                               {:type "text/plain" :value "ignored" :mode "xml"}]
                    :published-date #inst "2020-01-02T00:00:00.000-00:00"
                    :updated-date #inst "2020-03-04T00:00:00.000-00:00"
                    :categories [{:name "EC" :taxonomy-uri "urn:ec"}]
                    :foreign-markup [[:x/item {:xmlns/x "urn:x"} "Foreign"]]}
                   {:title "E2" :link "https://e2-link"}]
         :foreign-markup [[:x/f {:xmlns/x "urn:x"} "FeedForeign"]]}]
    (is (= (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\r\n"
                "<feed xmlns=\"http://www.w3.org/2005/Atom\""
                " xmlns:dc=\"http://purl.org/dc/elements/1.1/\""
                " xmlns:rdf=\"http://www.w3.org/1999/02/22-rdf-syntax-ns#\""
                " xmlns:taxo=\"http://purl.org/rss/1.0/modules/taxonomy/\">"
                "<title>T</title>"
                "<link type=\"text/plain\" href=\"https://nil\" />"
                "<link rel=\"alternate\" type=\"text/html\" href=\"https://alt\""
                " hreflang=\"fr\" title=\"LT\" length=\"3\" />"
                "<link rel=\"self\" href=\"https://self\" />"
                "<category term=\"Cat\" />"
                "<category term=\"Tax\" scheme=\"urn:tax\" />"
                "<author><name>A1</name><uri>u1</uri><email>a1@x</email></author>"
                "<author><name>A2</name></author>"
                "<contributor><name>C1</name><uri>cu1</uri><email>c1@x</email></contributor>"
                "<subtitle>Sub</subtitle>"
                "<id>urn:feed</id>"
                "<rights>Copy</rights>"
                "<icon>https://icon</icon>"
                "<logo>https://logo</logo>"
                "<updated>2020-01-02T03:04:05Z</updated>"
                "<x:f xmlns:x=\"urn:x\">FeedForeign</x:f>"
                "<dc:creator>FeedAuthor</dc:creator>"
                "<dc:subject>Cat</dc:subject>"
                "<dc:subject><rdf:Description>"
                "<taxo:topic rdf:resource=\"urn:tax\" />"
                "<rdf:value>Tax</rdf:value></rdf:Description></dc:subject>"
                "<dc:date>2020-01-02T03:04:05Z</dc:date>"
                "<dc:language>en</dc:language>"
                "<dc:rights>Copy</dc:rights>"
                "<entry>"
                "<title>E</title>"
                "<link type=\"text/plain\" href=\"https://nil\" />"
                "<link rel=\"alternate\" type=\"text/html\" href=\"https://alt\" />"
                "<link rel=\"related\" type=\"text/plain\" href=\"https://rel\""
                " hreflang=\"fr\" title=\"LT\" />"
                "<link rel=\"enclosure\" type=\"audio/ogg\""
                " href=\"https://existing-enc\" length=\"4\" />"
                "<category term=\"EC\" scheme=\"urn:ec\" />"
                "<author><name>A1</name><uri>u1</uri><email>a1@x</email></author>"
                "<author><name>A2</name></author>"
                "<contributor><name>C1</name></contributor>"
                "<id>urn:e</id>"
                "<updated>2020-03-04T00:00:00Z</updated>"
                "<published>2020-01-02T00:00:00Z</published>"
                "<content type=\"html\">&lt;b&gt;C&lt;/b&gt;</content>"
                "<summary type=\"html\">&lt;p&gt;D&lt;/p&gt;</summary>"
                "<x:item xmlns:x=\"urn:x\">Foreign</x:item>"
                "<dc:creator>ScalarAuth</dc:creator>"
                "<dc:date>2020-01-02T00:00:00Z</dc:date>"
                "</entry>"
                "<entry>"
                "<title>E2</title>"
                "<link rel=\"alternate\" href=\"https://e2-link\" />"
                "<author><name /></author>"
                "</entry>"
                "</feed>\r\n")
           (generated-xml feed false)))))

(deftest atom10-generate-content-types
  (let [with-content
        (fn [content]
          (generated-xml
           (assoc atom10-feed-base
                  :entries [{:title "E" :contents [content]}])
           false))
        prefix (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\r\n"
                    "<feed xmlns=\"http://www.w3.org/2005/Atom\">"
                    "<title>T</title><subtitle />"
                    "<entry><title>E</title><author><name /></author>")
        suffix "</entry></feed>\r\n"]
    (is (= (str prefix "<content type=\"text\">just text</content>" suffix)
           (with-content {:type "text/plain" :value "just text"})))
    (is (= (str prefix "<content type=\"html\">&lt;b&gt;B&lt;/b&gt;</content>" suffix)
           (with-content {:type "text/html" :value "<b>B</b>"})))
    (is (= (str prefix "<content type=\"xhtml\"><div><p>P</p></div></content>" suffix)
           (with-content {:type "application/xhtml+xml"
                          :value "<div xmlns='http://www.w3.org/2005/Atom'><p>P</p></div>"})))
    (is (= (str prefix "<content type=\"xhtml\"><div>X</div></content>" suffix)
           (with-content {:type "xhtml"
                          :value "<div xmlns='http://www.w3.org/2005/Atom'>X</div>"})))
    (is (= (str prefix "<content type=\"application/xml\">"
                "<a xmlns=\"\">1</a><b xmlns=\"urn:b\">2</b></content>"
                suffix)
           (with-content {:type "application/xml"
                          :value "<a>1</a><b xmlns='urn:b'>2</b>"})))
    (is (= (str prefix "<content>a &amp; &lt;b&gt;</content>" suffix)
           (with-content {:type nil :value "a & <b>"})))
    (is (= (str prefix "<content type=\"html\">a &amp; &lt;b&gt;</content>" suffix)
           (with-content {:type "html" :value "a & <b>"})))))

(deftest atom10-generate-entry-dates-links-and-enclosures
  (let [feed {:info {:feed-type "atom_1.0" :encoding "UTF-8" :title "F"}
              :entries [{:title "E"
                         :link "http://l"
                         :enclosures [{:url "http://enc" :type "audio/mpeg" :length 12}]}
                        {:title "E2"
                         :published-date #inst "2020-01-02T00:00:00.000-00:00"}
                        {:title "E3"
                         :updated-date #inst "2020-03-04T00:00:00.000-00:00"}]}
        xml (generated-xml feed false)]
    (is (= (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\r\n"
                "<feed xmlns=\"http://www.w3.org/2005/Atom\">"
                "<title>F</title><subtitle />"
                "<entry><title>E</title>"
                "<link rel=\"alternate\" href=\"http://l\" />"
                "<link rel=\"enclosure\" type=\"audio/mpeg\" href=\"http://enc\""
                " length=\"12\" />"
                "<author><name /></author></entry>"
                "<entry><title>E2</title>"
                "<author><name /></author>"
                "<updated>2020-01-02T00:00:00Z</updated>"
                "<published>2020-01-02T00:00:00Z</published>"
                "<dc:date>2020-01-02T00:00:00Z</dc:date>"
                "</entry>"
                "<entry><title>E3</title>"
                "<author><name /></author>"
                "<updated>2020-03-04T00:00:00Z</updated>"
                "</entry>"
                "</feed>\r\n")
           (str/replace xml
                        " xmlns:dc=\"http://purl.org/dc/elements/1.1/\""
                        "")))
    (is (str/includes? xml
                       "<feed xmlns=\"http://www.w3.org/2005/Atom\" xmlns:dc=\"http://purl.org/dc/elements/1.1/\">"))
    (is (str/includes? xml
                       "<entry><title>E3</title><author><name /></author>"))
    (is (str/includes? xml
                       "<updated>2020-03-04T00:00:00Z</updated></entry>"))))

(deftest atom10-generate-errors
  (let [feed (assoc atom10-feed-base
                    :entries [{:title "E"
                               :contents [{:type "application/xml"
                                           :value "<x:a>"}]}])
        error (generation-error feed)]
    (is (some? error))
    (is (= "Invalid XML" (.getMessage error)))
    (is (= :buran/generate-error (:type (ex-data error))))
    (is (some? (.getCause ^Throwable error)))))
