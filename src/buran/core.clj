(ns buran.core
  (:require [buran.format :as format]
            [buran.output :as output]
            [buran.xml :as xml])
  (:import [java.io File FileInputStream InputStream Writer]
           [java.net HttpURLConnection URL URLConnection]
           [java.util Locale]))

;; App API

(defmacro with-exception [throw? & body]
  (list 'if throw?
        `(do ~@body)
        `(try
           ~@body
           (catch Exception e#
             {:message (.getMessage e#)
              :error   e#}))))

(defn- lazy-coll [xs]
  (map identity xs))

(defn- legacy-entry-shape [entry]
  (-> entry
      (update :categories lazy-coll)
      (update :contributors lazy-coll)
      (update :contents lazy-coll)
      (update :links lazy-coll)
      (update :authors lazy-coll)
      (update :enclosures lazy-coll)))

(defn- legacy-feed-shape [feed]
  (-> feed
      (update :info
              (fn [info]
                (-> info
                    (update :categories lazy-coll)
                    (update :contributors lazy-coll)
                    (update :links lazy-coll)
                    (update :authors lazy-coll))))
      (update :entries (fn [entries]
                         (map legacy-entry-shape entries)))))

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
    (let [source   (cond
                     (string? source) source
                     (fn? from)       (from)
                     :else            from)
          document (xml/parse source {:validate       validate
                                      :xml-healer-on  xml-healer-on
                                      :allow-doctypes allow-doctypes})]
      (legacy-feed-shape (format/parse document (or locale Locale/US))))))

(defn- content-type-header
  [headers]
  (some (fn [[k v]]
          (when (and (or (keyword? k) (string? k))
                     (.equalsIgnoreCase ^String (name k) "content-type"))
            v))
        headers))

(defn- set-request-headers!
  [^URLConnection conn headers]
  (.setRequestProperty conn "User-Agent" "buran")
  (doseq [[k v] headers]
    (.setRequestProperty conn ^String k ^String v)))

(defn- url-reader
  [^URLConnection conn headers lenient default-encoding]
  (when (instance? HttpURLConnection conn)
    (set-request-headers! conn headers))
  (let [content-type (.getContentType conn)
        ^InputStream stream (.getInputStream conn)]
    (if (or (instance? HttpURLConnection conn) content-type)
      (xml/http-stream-reader stream ^String content-type (boolean lenient) ^String default-encoding)
      (xml/input-stream-reader stream (boolean lenient) ^String default-encoding))))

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
    String      (url-reader (.openConnection (URL. ^String from)) headers lenient default-encoding)
    URL         (url-reader (.openConnection ^URL from) headers lenient default-encoding)
    File        (xml/input-stream-reader (FileInputStream. ^File from) (boolean lenient) ^String default-encoding)
    InputStream (xml/http-stream-reader ^InputStream from
                                        ^String (or content-type (content-type-header headers))
                                        (boolean lenient)
                                        ^String default-encoding)))

(defn consume-http
  "Consume a feed over HTTP(S). The default User-Agent is `buran`; entries in
  `:headers` are applied afterward, so a custom User-Agent or other header
  overrides the defaults."
  [request]
  (let [request (if (string? request)
                  {:from request}
                  request)
        request (assoc request :from #(http-reader request))]
    (consume request)))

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
    (let [feed     (if (nil? feed) feed-as-arg feed)
          document (format/generate feed)
          encoding (get-in feed [:info :encoding])]
      (cond
        (= :w3cdom to) (output/output document {:to :w3cdom})
        (= :jdom to) (output/output document {:to :jdom})
        (or (= :string to)
            (string? to)
            (instance? File to)
            (instance? Writer to))
        (output/output document {:to           to
                                 :encoding     encoding
                                 :pretty-print pretty-print})))))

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

(declare shrink)

(defn- shrink-map!
  [s k v]
  (let [v' (shrink v)]
    (if (some? v')
      (assoc! s k v')
      s)))

(defn- shrink-map
  [s k v]
  (let [v' (shrink v)]
    (if (some? v')
      (assoc s k v')
      s)))

(defn- shrink-conj!
  [s v]
  (let [v' (shrink v)]
    (if (some? v')
      (conj! s v')
      s)))

(defn- shrink-conj
  [s v]
  (let [v' (shrink v)]
    (if (some? v')
      (conj s v')
      s)))

(defn shrink
  "Removes from `x` any nil, empty string, or empty collection values"
  [x]
  (cond
    (map? x)
    (let [base   (empty x)
          shrunk (cond
                   (instance? clojure.lang.PersistentArrayMap base)
                   (reduce-kv shrink-map base x)

                   (instance? clojure.lang.IEditableCollection base)
                   (let [result (persistent! (reduce-kv shrink-map! (transient base) x))]
                     (if-let [m (meta base)]
                       (with-meta result m)
                       result))

                   :else
                   (reduce-kv shrink-map base x))]
      (if (zero? (count shrunk)) nil shrunk))

    (string? x) (if (.isEmpty ^String x) nil x)

    (or (sequential? x) (set? x))
    (let [base   (empty x)
          shrunk (if (instance? clojure.lang.IEditableCollection base)
                   (let [result (persistent! (reduce shrink-conj! (transient base) x))]
                     (if-let [m (meta base)]
                       (with-meta result m)
                       result))
                   (reduce shrink-conj base x))]
      (if (zero? (count shrunk)) nil shrunk))

    :else x))
