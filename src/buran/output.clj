(ns buran.output
  "Internal JDOM2 XML serialization and output routing seam."
  (:import [java.io File FileWriter Writer]
           [java.util LinkedHashMap List Map]
           [org.jdom2 Content Document Element ProcessingInstruction Text]
           [org.jdom2.output DOMOutputter Format Format$TextMode XMLOutputter]
           [org.jdom2.output.support AbstractXMLOutputProcessor FormatStack Walker]))

(defn- escape-text [^FormatStack fstack escape? ^String text]
  (if (and escape? (.getEscapeOutput fstack))
    (Format/escapeText (.getEscapeStrategy fstack) nil text)
    text))

(defn- all-elements? [^List content ^long n]
  (loop [i (long 0)]
    (if (< i n)
      (if (instance? Element (.get content (int i)))
        (recur (long (inc i)))
        false)
      true)))

(deftype ^:private element-walker
         [^List content ^String padding ^long total
          ^:unsynchronized-mutable ^long idx
          ^:unsynchronized-mutable ^String last-text]
  Walker
  (isAllText [_] false)
  (isAllWhitespace [_] false)
  (hasNext [_] (< idx total))
  (next [_]
    (if (< idx total)
      (let [k idx]
        (set! idx (inc k))
        (if (and padding (== 1 (bit-and k 1)))
          (do (set! last-text padding)
              nil)
          (let [item (.get content (int (if padding (quot k 2) k)))]
            (set! last-text nil)
            item)))
      (throw (java.util.NoSuchElementException.))))
  (text [_] last-text)
  (isCDATA [_] false))

(deftype ^:private text-walker
         [^List content ^FormatStack fstack ^boolean escape? ^long n
          ^:unsynchronized-mutable ^long pos
          ^:unsynchronized-mutable ^long state
          ^:unsynchronized-mutable ^String ready-text
          ^:unsynchronized-mutable ^Content ready-content
          ^:unsynchronized-mutable ^String last-text]
  Walker
  (isAllText [_] true)
  (isAllWhitespace [_] false)
  (hasNext [_]
    (if (zero? state)
      (loop [i pos]
        (if (< i n)
          (let [^Content item (.get content (int i))]
            (if (instance? Text item)
              (let [^String t (escape-text fstack escape? (.getText ^Text item))]
                (if (and t (not (.isEmpty t)))
                  (do (set! pos (inc i))
                      (set! ready-text t)
                      (set! ready-content nil)
                      (set! state (long 1))
                      true)
                  (recur (long (inc i)))))
              (do (set! pos (inc i))
                  (set! ready-text nil)
                  (set! ready-content item)
                  (set! state (long 2))
                  true)))
          (do (set! pos i)
              (set! state (long 3))
              false)))
      (< state (long 3))))
  (next [_]
    (cond
      (== state (long 1))
      (let [t ready-text]
        (set! ready-text nil)
        (set! state (long 0))
        (set! last-text t)
        nil)

      (== state (long 2))
      (let [item ready-content]
        (set! ready-content nil)
        (set! state (long 0))
        (set! last-text nil)
        item)

      :else
      (throw (java.util.NoSuchElementException.))))
  (text [_] last-text)
  (isCDATA [_] false))

(defn- content-walker [^FormatStack fstack ^List content escape?]
  (let [n       (long (.size content))
        padding (when (.getIndent fstack)
                  (.getPadBetween fstack))]
    (if (all-elements? content n)
      (element-walker.
       content padding
       (if (and padding (pos? n))
         (dec (* 2 n))
         n)
       (long 0) nil)
      (text-walker.
       content fstack (boolean escape?) n
       (long 0) (long 0) nil nil nil))))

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
