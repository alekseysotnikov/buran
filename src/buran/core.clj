(ns buran.core
  (:require [buran.data :refer [feed->clj clj->feed]])
  (:import [com.rometools.rome.io SyndFeedInput WireFeedOutput XmlReader]
           [java.io File FileInputStream FileWriter InputStream StringReader Writer]
           [java.net HttpURLConnection URL URLConnection]
           [java.util List Locale]
           [org.jdom2 Content Element Text]
           [org.jdom2.output Format Format$TextMode XMLOutputter]
           [org.jdom2.output.support AbstractXMLOutputProcessor FormatStack Walker]))


;; App API


(defmacro with-exception [throw? & body]
  (list 'if throw?
        `(do ~@body)
        `(try
           ~@body
           (catch Exception e#
             {:message (.getMessage e#)
              :error   e#}))))


(defn consume
  "
  source - either a map with options or a feed as String
  from  - String (raw XML), File, Reader, InputStream, W3C DOM document,
          JDOM document, W3C SAX InputSource, or a zero-arg function returning one
  validate - indicates if the input should be validated
  locale - java.util.Locale
  xml-healer-on - Healing trims leading chars from the stream (empty spaces and comments) until the XML prolog.
                  Healing resolves HTML entities (from literal to code number) in the reader.
                  The healing is done only with the File and Reader.
  allow-doctypes - you should only activate it when the feeds that you process are absolutely trustful
  throw-exception - if false (default), return {:message string :error Throwable} on error
  "
  [{:keys [from validate locale xml-healer-on allow-doctypes throw-exception]
    :as   source
    :or   {validate        false
           locale          (Locale/US)
           xml-healer-on   true
           allow-doctypes  false
           throw-exception false}}]
  (with-exception throw-exception
    (let [from     (cond
                     (string? source) source
                     (fn? from)       (from)
                     :else            from)
          from     (cond
                     (string? from)               (StringReader. from)
                     (instance? InputStream from) (XmlReader. ^InputStream from)
                     :else                        from)
          consumer (doto
                     (SyndFeedInput. validate locale)
                     (.setAllowDoctypes allow-doctypes)
                     (.setXmlHealerOn xml-healer-on))]
      (feed->clj (.build consumer from)))))


(defn- content-type-header
  [headers]
  (some (fn [[k v]]
          (when (and (or (keyword? k) (string? k))
                     (.equalsIgnoreCase ^String (name k) "content-type"))
            v))
        headers))


(defn- set-request-headers!
  [^URLConnection conn headers]
  (let [^Package pkg (.getPackage XmlReader)
        title   (when pkg (.getImplementationTitle pkg))
        version (when pkg (.getImplementationVersion pkg))]
    (.setRequestProperty conn "User-Agent"
                         (if (and title version)
                           (str title "/" version)
                           "ROME")))
  (doseq [[k v] headers]
    (.setRequestProperty conn ^String k ^String v)))


(defn- url-reader
  [^URLConnection conn headers lenient default-encoding]
  (when (instance? HttpURLConnection conn)
    (set-request-headers! conn headers))
  (let [content-type (.getContentType conn)
        stream       (.getInputStream conn)]
    (if (or (instance? HttpURLConnection conn) content-type)
      (XmlReader. ^InputStream stream ^String content-type (boolean lenient) ^String default-encoding)
      (XmlReader. ^InputStream stream (boolean lenient) ^String default-encoding))))


(defn- http-reader
  "
  from - <http url string>, URL, File, InputStream
  headers - request's HTTP headers map
  lenient - indicates if the charset encoding detection should be relaxed
  default-encoding - UTF-8, UTF-16, UTF-16BE, UTF-16LE, CP1047, US-ASCII
  content-type - optional Content-Type override for InputStream sources
  "
  [{:keys [from headers lenient default-encoding content-type]
    :or   {default-encoding "US-ASCII"
           lenient          true}}]
  (condp instance? from
    String      (url-reader (.openConnection (URL. from)) headers lenient default-encoding)
    URL         (url-reader (.openConnection ^URL from) headers lenient default-encoding)
    File        (XmlReader. ^InputStream (FileInputStream. ^File from) (boolean lenient) ^String default-encoding)
    InputStream (XmlReader. ^InputStream from
                            ^String (or content-type (content-type-header headers))
                            (boolean lenient)
                            ^String default-encoding)))


(defn consume-http [request]
  (let [request (if (string? request)
                  {:from request}
                  request)
        request (assoc request :from #(http-reader request))]
    (consume request)))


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
      (.setEncoding format encoding))
    format))


(defn- xml-outputter [encoding pretty-print]
  (XMLOutputter. (output-format encoding pretty-print)
                 xml-output-processor))


(defn produce
  "
  feed-as-arg - either a map with options or a feed to generate
  feed - a feed to generate
  to - <file path string>, :string, :w3cdom, :jdom, File, Writer
  pretty-print - pretty-print XML output
  "
  [{:keys [feed to pretty-print throw-exception]
    :as   feed-as-arg
    :or   {to              :string
           pretty-print    true
           throw-exception false}}]
  (with-exception throw-exception
    (let [feed      (if (nil? feed) feed-as-arg feed)
          feed      (clj->feed feed)
          wire-feed (.createWireFeed feed)
          producer  (WireFeedOutput.)]
      (cond
        (= :w3cdom to) (.outputW3CDom producer wire-feed)
        (= :jdom to) (.outputJDom producer wire-feed)
        (or (= :string to)
            (string? to)
            (instance? File to)
            (instance? Writer to))
        (let [document  (.outputJDom producer wire-feed)
              outputter (xml-outputter (.getEncoding wire-feed)
                                       pretty-print)]
          (cond
            (= :string to) (.outputString outputter document)
            (string? to)
            (with-open [writer (FileWriter. (File. ^String to))]
              (.output outputter document writer))
            (instance? File to)
            (with-open [writer (FileWriter. ^File to)]
              (.output outputter document writer))
            (instance? Writer to)
            (.output outputter document ^Writer to)))))))


;; Utilities


(defn combine-feeds
  "Combine entries of feeds, put into the first one feed and return it"
  [feed & feeds]
  (let [entries (mapcat :entries (cons feed feeds))]
    (assoc feed :entries (lazy-seq entries))))


(defn sort-entries-by
  ([keyfn feed]
   (sort-entries-by keyfn compare feed))
  ([keyfn comp feed]
   (update-in feed [:entries] #(sort-by keyfn comp %))))


(defn filter-entries [pred feed]
  (update-in feed [:entries] #(filter pred %)))


(defn shrink
  "Removes from `x` any nil, empty string, or empty collection values"
  [x]
  (cond
    (map? x) (not-empty
               (reduce-kv
                 (fn [s k v]
                   (let [v' (shrink v)]
                     (if (some? v')
                       (assoc s k v')
                       s)))
                 (empty x)
                 x))

    (string? x) (not-empty x)

    (or (sequential? x) (set? x)) (not-empty (into (empty x) (keep shrink x)))

    :else x))
