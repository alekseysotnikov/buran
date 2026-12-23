(ns buran.output
  "Internal JDOM2 XML serialization and output routing seam."
  (:import [java.io File FileWriter Writer]
           [java.util LinkedHashMap List Map]
           [org.jdom2 Content Document Element ProcessingInstruction Text]
           [org.jdom2.output DOMOutputter Format Format$TextMode XMLOutputter]
           [org.jdom2.output.support AbstractXMLOutputProcessor FormatStack Walker]))

(defn- simple-walker [items all-text?]
  (let [index     (atom -1)
        last-text (atom nil)]
    (reify Walker
      (isAllText [_] all-text?)
      (isAllWhitespace [_] false)
      (hasNext [_] (< (inc @index) (count items)))
      (next [_]
        (let [item (nth items (swap! index inc))]
          (if (string? item)
            (do (reset! last-text item) nil)
            (do (reset! last-text nil) item))))
      (text [_] @last-text)
      (isCDATA [_] false))))

(defn- escape-text [^FormatStack fstack escape? ^String text]
  (if (and escape? (.getEscapeOutput fstack))
    (Format/escapeText (.getEscapeStrategy fstack) nil text)
    text))

(defn- content-walker [^FormatStack fstack ^List content escape?]
  (let [items     (vec content)
        elements? (every? #(instance? Element %) items)
        padding   (when (.getIndent fstack)
                    (.getPadBetween fstack))]
    (if elements?
      (let [expanded (vec (mapcat
                           (fn [i item]
                             (if (and padding (pos? i))
                               [padding item]
                               [item]))
                           (range (count items))
                           items))]
        (simple-walker expanded false))
      (let [expanded (into []
                           (keep
                            (fn [^Content item]
                              (if (instance? Text item)
                                (let [text (escape-text
                                            fstack escape?
                                            (.getText ^Text item))]
                                  (when (seq text) text))
                                item)))
                           items)]
        (simple-walker expanded true)))))

(def ^:private xml-output-processor
  (proxy [AbstractXMLOutputProcessor] []
    (buildWalker [fstack content escape]
      (content-walker fstack content escape))))

(defn- output-format [encoding pretty-print]
  (let [format (if pretty-print
                 (Format/getPrettyFormat)
                 (Format/getCompactFormat))]
    (.setTextMode format Format$TextMode/TRIM_FULL_WHITE)
    (when encoding
      (.setEncoding format ^String encoding))
    format))

(defn- xml-outputter [encoding pretty-print]
  (XMLOutputter. (output-format encoding pretty-print)
                 xml-output-processor))

(defn prepend-style-sheet
  "Insert ROME's xml-stylesheet processing instruction at the start of document."
  [^Document document ^String style-sheet]
  (let [^Map data (doto (LinkedHashMap.)
                    (.put "type" "text/xsl")
                    (.put "href" style-sheet))]
    (.addContent document 0 (ProcessingInstruction. "xml-stylesheet" data)))
  document)

(defn output
  "Output a JDOM2 Document to a target.

  Options:
    :to           - :string (default), file path String, File, Writer,
                    :jdom, or :w3cdom
    :encoding     - XML encoding used in the declaration
    :pretty-print - pretty-print XML (default true)"
  ([document]
   (output document {}))
  ([^Document document {:keys [to encoding pretty-print]
                        :or   {to :string pretty-print true}}]
   (cond
     (= :w3cdom to)
     (.output (DOMOutputter.) document)

     (= :jdom to)
     document

     (or (= :string to)
         (string? to)
         (instance? File to)
         (instance? Writer to))
     (let [outputter (xml-outputter encoding pretty-print)]
       (cond
         (= :string to)
         (.outputString ^XMLOutputter outputter document)

         (string? to)
         (with-open [writer (FileWriter. (File. ^String to))]
           (.output ^XMLOutputter outputter document writer))

         (instance? File to)
         (with-open [writer (FileWriter. ^File to)]
           (.output ^XMLOutputter outputter document writer))

         (instance? Writer to)
         (.output ^XMLOutputter outputter document ^Writer to))))))
