(ns buran.output-test
  (:require [buran.output :as output]
            [clojure.test :refer :all])
  (:import [java.io File StringWriter]
           [java.util LinkedHashMap]
           [org.jdom2 Document Element Namespace ProcessingInstruction Text]
           [org.jdom2 Comment]
           [org.jdom2.output Format]))

(def ^:private atom-ns (Namespace/getNamespace "http://www.w3.org/2005/Atom"))

(defn- sample-document []
  (let [doc   (Document.)
        feed  (Element. "feed" atom-ns)
        title (Element. "title" atom-ns)]
    (.addContent title "Feed title")
    (.addContent feed title)
    (.addContent doc feed)
    doc))

(def ^:private compact-xml
  "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\r\n<feed xmlns=\"http://www.w3.org/2005/Atom\"><title>Feed title</title></feed>\r\n")

(def ^:private pretty-xml
  "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\r\n<feed xmlns=\"http://www.w3.org/2005/Atom\">\r\n  <title>Feed title</title>\r\n</feed>\r\n")

(deftest serialize-document
  (let [doc (sample-document)]
    (testing "compact and pretty output match ROME/JDOM2 formatting"
      (is (= compact-xml (output/output doc {:pretty-print false})))
      (is (= pretty-xml (output/output doc))))
    (testing "formatting does not mutate or consume the document"
      (is (= compact-xml (output/output doc {:pretty-print false})))
      (is (= pretty-xml (output/output doc {:pretty-print true}))))
    (testing "encoding is written into the declaration"
      (is (= "<?xml version=\"1.0\" encoding=\"ISO-8859-1\"?>\r\n<feed xmlns=\"http://www.w3.org/2005/Atom\"><title>Feed title</title></feed>\r\n"
             (output/output doc {:pretty-print false
                                 :encoding     "ISO-8859-1"}))))))

(deftest preserve-mixed-content-whitespace
  (let [w     (Namespace/getNamespace "w" "urn:w")
        doc   (Document.)
        feed  (Element. "feed" atom-ns)
        title (Element. "title" atom-ns)
        block (Element. "block" w)
        child (Element. "child" w)]
    (.addContent title "T")
    (.addContent block (Text. "\n  "))
    (.addContent block child)
    (.addContent block (Text. "\n"))
    (.addContent feed title)
    (.addContent feed block)
    (.addContent doc feed)
    (doseq [pretty? [false true]]
      (let [xml (output/output doc {:pretty-print pretty?})]
        (is (.contains ^String xml
                       "<w:block xmlns:w=\"urn:w\">\n  <w:child />\n</w:block>")
            (str "pretty=" pretty?))))))

(deftest escape-special-characters
  (let [doc   (Document.)
        feed  (Element. "feed" atom-ns)
        title (Element. "title" atom-ns)]
    (.addContent title "A & B < C > D \" E")
    (.addContent feed title)
    (.addContent doc feed)
    (is (= "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\r\n<feed xmlns=\"http://www.w3.org/2005/Atom\"><title>A &amp; B &lt; C &gt; D \" E</title></feed>\r\n"
           (output/output doc {:pretty-print false})))))

(deftest output-routing
  (let [doc (sample-document)]
    (testing ":string default and explicit"
      (is (= compact-xml (output/output doc {:to :string :pretty-print false})))
      (is (= compact-xml (output/output doc {:to :string :pretty-print false :encoding "UTF-8"}))))
    (testing "file path String"
      (let [file (File/createTempFile "buran-output-path" ".xml")]
        (.deleteOnExit file)
        (is (nil? (output/output doc {:to (.getPath file) :pretty-print false})))
        (is (= compact-xml (slurp file)))))
    (testing "File"
      (let [file (File/createTempFile "buran-output-file" ".xml")]
        (.deleteOnExit file)
        (is (nil? (output/output doc {:to file :pretty-print true})))
        (is (= pretty-xml (slurp file)))))
    (testing "Writer"
      (let [writer (StringWriter.)]
        (is (nil? (output/output doc {:to writer :pretty-print false})))
        (is (= compact-xml (str writer)))))
    (testing ":jdom returns the document"
      (is (identical? doc (output/output doc {:to :jdom}))))
    (testing ":w3cdom returns a W3C DOM document"
      (let [^org.w3c.dom.Document dom (output/output doc {:to :w3cdom})]
        (is (instance? org.w3c.dom.Document dom))
        (is (= "feed" (.getTagName (.getDocumentElement dom))))))))

(deftest serialize-mixed-content-and-empty-text
  (let [doc   (Document.)
        feed  (Element. "feed" atom-ns)
        title (Element. "title" atom-ns)
        block (Element. "block" atom-ns)
        child (Element. "child" atom-ns)
        empty (Element. "empty" atom-ns)
        blank (Element. "blank" atom-ns)
        spaces (Element. "spaces" atom-ns)]
    (.addContent title "Title & <x>")
    (.addContent block (Text. "lead "))
    (.addContent block child)
    (.addContent block (Text. " tail"))
    (.addContent child "x")
    (.addContent blank (Text. ""))
    (.addContent spaces (Text. "   "))
    (doseq [element [title block empty blank spaces]]
      (.addContent feed element))
    (.addContent doc feed)
    (is (= "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\r\n<feed xmlns=\"http://www.w3.org/2005/Atom\"><title>Title &amp; &lt;x&gt;</title><block>lead <child>x</child> tail</block><empty /><blank /><spaces>   </spaces></feed>\r\n"
           (output/output doc {:pretty-print false})))
    (is (= "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\r\n<feed xmlns=\"http://www.w3.org/2005/Atom\">\r\n  <title>Title &amp; &lt;x&gt;</title>\r\n  <block>lead <child>x</child> tail</block>\r\n  <empty />\r\n  <blank />\r\n  <spaces>   </spaces>\r\n</feed>\r\n"
           (output/output doc {:pretty-print true})))))

(deftest serialize-comments-namespaces-and-attributes
  (let [doc      (Document.)
        feed     (Element. "feed" atom-ns)
        media-ns (Namespace/getNamespace "media" "urn:media")
        entry    (Element. "entry" atom-ns)
        media    (Element. "content" media-ns)
        nested   (Element. "nested" atom-ns)
        group    (Element. "group" atom-ns)
        a        (Element. "a" atom-ns)
        b        (Element. "b" atom-ns)
        data     (LinkedHashMap.)]
    (.setAttribute feed "version" "2.0")
    (.setAttribute media "type" "video" media-ns)
    (.setAttribute media "url" "http://example.com/?a=1&b=2")
    (.addContent media (Comment. " media comment "))
    (.addContent nested (Text. "nested text"))
    (.addContent entry media)
    (.addContent entry nested)
    (.addContent group a)
    (.addContent group b)
    (.addContent a (Text. "A"))
    (.addContent b (Text. "B"))
    (.addContent nested group)
    (.addContent feed (Comment. " top "))
    (.addContent feed entry)
    (.addContent doc (Comment. "before root"))
    (.addContent doc feed)
    (.put data "type" "text/xsl")
    (.put data "href" "feed.xsl")
    (.addContent doc 0 (ProcessingInstruction. "xml-stylesheet" data))
    (is (= "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\r\n<?xml-stylesheet type=\"text/xsl\" href=\"feed.xsl\"?><!--before root--><feed xmlns=\"http://www.w3.org/2005/Atom\" version=\"2.0\"><!-- top --><entry><media:content xmlns:media=\"urn:media\" media:type=\"video\" url=\"http://example.com/?a=1&amp;b=2\"><!-- media comment --></media:content><nested>nested text<group><a>A</a><b>B</b></group></nested></entry></feed>\r\n"
           (output/output doc {:pretty-print false})))
    (is (= "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\r\n<?xml-stylesheet type=\"text/xsl\" href=\"feed.xsl\"?><!--before root--><feed xmlns=\"http://www.w3.org/2005/Atom\" version=\"2.0\"><!-- top --><entry>\r\n    <media:content xmlns:media=\"urn:media\" media:type=\"video\" url=\"http://example.com/?a=1&amp;b=2\"><!-- media comment --></media:content>\r\n    <nested>nested text<group>\r\n        <a>A</a>\r\n        <b>B</b>\r\n      </group></nested>\r\n  </entry></feed>\r\n"
           (output/output doc {:pretty-print true})))))

(deftest style-sheet-processing-instruction-pretty
  (let [doc (sample-document)]
    (output/prepend-style-sheet doc "feed.xsl")
    (is (= "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\r\n<?xml-stylesheet type=\"text/xsl\" href=\"feed.xsl\"?><feed xmlns=\"http://www.w3.org/2005/Atom\">\r\n  <title>Feed title</title>\r\n</feed>\r\n"
           (output/output doc {:pretty-print true})))))

(deftest style-sheet-processing-instruction
  (let [doc (sample-document)]
    (output/prepend-style-sheet doc "feed.xsl")
    (is (= "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\r\n<?xml-stylesheet type=\"text/xsl\" href=\"feed.xsl\"?><feed xmlns=\"http://www.w3.org/2005/Atom\"><title>Feed title</title></feed>\r\n"
           (output/output doc {:pretty-print false})))))
