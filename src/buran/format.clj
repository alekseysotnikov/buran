;; Portions of this namespace are ported from ROME 2.2.0
;; (https://github.com/rometools/rome), licensed under the Apache License, Version 2.0.
;; See THIRD_PARTY_NOTICES.md for the notice and license text.
(ns buran.format
  "Native feed format dispatch and shared parse/generate error contract."
  (:require [buran.data :as data]
            [buran.output :as output]
            [clojure.string :as str])
  (:import [java.util Locale]
           [org.jdom2 Attribute DocType Document Element Namespace]))

;; During native-image build, preload format implementations so the native
;; runtime never has to load or compile namespaces dynamically.
(when (= "buildtime" (System/getProperty "org.graalvm.nativeimage.imagecode"))
  (require 'buran.format.atom 'buran.format.common 'buran.format.rss))

(def ^:private rdf-uri "http://www.w3.org/1999/02/22-rdf-syntax-ns#")
(def ^:private rss09-uri "http://my.netscape.com/rdf/simple/0.9/")
(def ^:private rss10-uri "http://purl.org/rss/1.0/")
(def ^:private rss20-backend-uri "http://backend.userland.com/rss2")
(def ^:private atom10-uri "http://www.w3.org/2005/Atom")
(def ^:private atom03-uri "http://purl.org/atom/ns#")

(def ^:private rdf-ns (Namespace/getNamespace rdf-uri))
(def ^:private rss09-ns (Namespace/getNamespace rss09-uri))
(def ^:private rss10-ns (Namespace/getNamespace rss10-uri))
(def ^:private rss20-backend-ns (Namespace/getNamespace rss20-backend-uri))
(def ^:private atom10-ns (Namespace/getNamespace atom10-uri))
(def ^:private atom03-ns (Namespace/getNamespace atom03-uri))

(def ^:private rss091-netscape-public-id
  "-//Netscape Communications//DTD RSS 0.91//EN")
(def ^:private rss091-netscape-system-id
  "http://my.netscape.com/publish/formats/rss-0.91.dtd")

;; ---------------------------------------------------------------------------
;; Static ordered document-type detection

(defn- rss09-document?
  [^Document document]
  (let [root         (.getRootElement document)
        default-ns   (.getNamespace root)
        additional   (.getAdditionalNamespaces root)]
    (and (= rdf-ns default-ns)
         (some #(= rss09-ns %) additional))))

(defn- rss091n-document?
  [^Document document]
  (let [root      (.getRootElement document)
        version   (.getAttribute root "version")
        doc-type  (.getDocType document)]
    (and (= "rss" (.getName root))
         version
         (= "0.91" (.getValue version))
         (instance? DocType doc-type)
         (= "rss" (.getElementName ^DocType doc-type))
         (= rss091-netscape-public-id (.getPublicID ^DocType doc-type))
         (= rss091-netscape-system-id (.getSystemID ^DocType doc-type)))))

(defn- rss-version-document?
  [^Document document version]
  (let [root    (.getRootElement document)
        attr    (.getAttribute root "version")]
    (and (= "rss" (.getName root))
         attr
         (= version (.getValue attr)))))

(defn- rss091u-document?
  [document]
  (rss-version-document? document "0.91"))

(defn- rss092-document?
  [document]
  (rss-version-document? document "0.92"))

(defn- rss093-document?
  [document]
  (rss-version-document? document "0.93"))

(defn- rss094-document?
  [document]
  (rss-version-document? document "0.94"))

(defn- rss10-document?
  [^Document document]
  (let [root        (.getRootElement document)
        default-ns  (.getNamespace root)]
    (and (= rdf-ns default-ns)
         (.getChild root "channel" rss10-ns))))

(defn- rss20-document?
  [^Document document]
  (let [root    (.getRootElement document)
        attr    (.getAttribute root "version")]
    (and (= "rss" (.getName root))
         (or (nil? attr)
             (.startsWith (.trim (.getValue attr)) "2.0")))))

(defn- rss20-with-ns-document?
  [^Document document]
  (let [root       (.getRootElement document)
        default-ns (.getNamespace root)]
    (and (= rss20-backend-ns default-ns)
         (rss20-document? document))))

(defn- atom10-document?
  [^Document document]
  (let [root       (.getRootElement document)
        default-ns (.getNamespace root)]
    (= atom10-ns default-ns)))

(defn- atom03-document?
  [^Document document]
  (let [root       (.getRootElement document)
        default-ns (.getNamespace root)]
    (= atom03-ns default-ns)))

;; Each entry is [parser-id feed-type detector]. Order mirrors ROME 2.2.0's
;; WireFeedParser.classes plugin order; rss_2.0wNS is a phantom parser that
;; produces rss_2.0, so the public detected feed type remains rss_2.0.
(def feed-type-detectors
  [[:rss090     "rss_0.9"   rss09-document?]
   [:rss091n    "rss_0.91N" rss091n-document?]
   [:rss091u    "rss_0.91U" rss091u-document?]
   [:rss092     "rss_0.92"  rss092-document?]
   [:rss093     "rss_0.93"  rss093-document?]
   [:rss094     "rss_0.94"  rss094-document?]
   [:rss10      "rss_1.0"   rss10-document?]
   [:rss20-wns  "rss_2.0"   rss20-with-ns-document?]
   [:rss20      "rss_2.0"   rss20-document?]
   [:atom10     "atom_1.0"  atom10-document?]
   [:atom03     "atom_0.3"  atom03-document?]])

(defn- matching-detector
  [^Document document]
  (when (instance? Document document)
    (some (fn [[parser-id feed-type detect?]]
            (when (detect? document)
              [parser-id feed-type]))
          feed-type-detectors)))

(defn detect-feed-type
  "Return the Buran feed-type string for a JDOM2 document, or nil when unknown."
  [^Document document]
  (second (matching-detector document)))

;; ---------------------------------------------------------------------------
;; Parser and generator dispatch

(defn- unimplemented-parser
  [parser-id]
  (fn [_document _locale]
    (throw (UnsupportedOperationException.
            (str "Parser not implemented for " (name parser-id))))))

;; Format implementations are loaded on first parse/generate so startup and
;; feed-type detection do not eagerly load RSS/Atom/common classes.
(defn- resolve-format-fn
  [ns-sym var-sym]
  (delay
    (when-not (find-ns ns-sym)
      (require ns-sym))
    (let [v (ns-resolve ns-sym var-sym)]
      (when-not v
        (throw (IllegalStateException.
                (str "Unable to resolve " ns-sym "/" var-sym))))
      @v)))

(defn- lazy-parser
  [ns-sym var-sym]
  (let [parser (resolve-format-fn ns-sym var-sym)]
    (fn [document locale]
      (@parser document locale))))

(defn- lazy-generator
  [ns-sym var-sym]
  (let [generator (resolve-format-fn ns-sym var-sym)]
    (fn [feed]
      (@generator feed))))

;; Parser functions take the parsed JDOM2 Document and Locale and return a
;; Buran feed map. RSS tasks and Atom tasks replace these explicit entries.
(def ^:private parser-dispatch
  {:rss090    (lazy-parser 'buran.format.rss 'parse-rss090)
   :rss091n   (lazy-parser 'buran.format.rss 'parse-rss091n)
   :rss091u   (lazy-parser 'buran.format.rss 'parse-rss091u)
   :rss092    (lazy-parser 'buran.format.rss 'parse-rss092)
   :rss093    (lazy-parser 'buran.format.rss 'parse-rss093)
   :rss094    (lazy-parser 'buran.format.rss 'parse-rss094)
   :rss10     (lazy-parser 'buran.format.rss 'parse-rss10)
   :rss20-wns (lazy-parser 'buran.format.rss 'parse-rss20-wns)
   :rss20     (lazy-parser 'buran.format.rss 'parse-rss20)
   :atom10    (lazy-parser 'buran.format.atom 'parse-atom10)
   :atom03    (lazy-parser 'buran.format.atom 'parse-atom03)})

(defn- placeholder-rss-generator
  [feed-type]
  (fn [feed]
    ;; Keep the native Buran->wire conversion in the error path until the RSS
    ;; generator task replaces this placeholder.
    ((lazy-generator 'buran.format.common 'buran->wire) feed)
    (throw (UnsupportedOperationException.
            (str "Generator not implemented for " feed-type)))))

(defn- placeholder-atom-generator
  [feed-type]
  (fn [feed]
    ;; Atom placeholders remain isolated here until buran-wh5.7.
    ((lazy-generator 'buran.format.common 'buran->synd) feed)
    (throw (UnsupportedOperationException.
            (str "Generator not implemented for " feed-type)))))

;; Explicit feed-type -> generator map for all ten ROME feed types. Each
;; generator takes a Buran feed map and returns a JDOM2 Document.
(def feed-type-generators
  {"rss_0.9"   (lazy-generator 'buran.format.rss 'generate-rss090)
   "rss_0.91N" (lazy-generator 'buran.format.rss 'generate-rss091n)
   "rss_0.91U" (lazy-generator 'buran.format.rss 'generate-rss091u)
   "rss_0.92"  (lazy-generator 'buran.format.rss 'generate-rss092)
   "rss_0.93"  (lazy-generator 'buran.format.rss 'generate-rss093)
   "rss_0.94"  (lazy-generator 'buran.format.rss 'generate-rss094)
   "rss_1.0"   (lazy-generator 'buran.format.rss 'generate-rss10)
   "rss_2.0"   (lazy-generator 'buran.format.rss 'generate-rss20)
   "atom_1.0"  (lazy-generator 'buran.format.atom 'generate-atom10)
   "atom_0.3"  (lazy-generator 'buran.format.atom 'generate-atom03)})

;; ---------------------------------------------------------------------------
;; Error wrapping

(defn- error-message
  [^Throwable t]
  (or (.getMessage t)
      (.getName (class t))))

(defn- typed-error?
  [throwable type]
  (and (instance? clojure.lang.ExceptionInfo throwable)
       (= type (:type (ex-data throwable)))))

(defn- wrap-error
  [type ^Throwable cause]
  (ex-info (error-message cause) {:type type} cause))

(defn- parse-error?
  [throwable]
  (typed-error? throwable :buran/parse-error))

(defn- generate-error?
  [throwable]
  (typed-error? throwable :buran/generate-error))

(defn- invalid-hiccup?
  [throwable]
  (typed-error? throwable ::data/invalid-hiccup))

(defn parse
  "Parse a JDOM2 Document into a Buran feed map.
  
  Detection follows the static ordered feed-type-detectors vector. Failures
  surface as ExceptionInfo with :type :buran/parse-error."
  ([^Document document]
   (parse document Locale/US))
  ([^Document document ^Locale locale]
   (try
     (if-let [[parser-id _] (matching-detector document)]
       (let [parser (get parser-dispatch parser-id)]
         (parser document (or locale Locale/US)))
       (throw (IllegalArgumentException. "Invalid document")))
     (catch Throwable t
       (if (or (parse-error? t) (invalid-hiccup? t))
         (throw t)
         (throw (wrap-error :buran/parse-error t)))))))

(defn- display-feed-type
  [feed-type]
  (if (nil? feed-type) "null" (str feed-type)))

(defn- validate-generator-feed-type!
  [feed-type]
  (cond
    (nil? feed-type)
    (throw (IllegalArgumentException. "Feed type cannot be null"))

    (not (contains? feed-type-generators feed-type))
    (throw (IllegalArgumentException.
            (str "Invalid feed type [" (display-feed-type feed-type) "]")))

    :else
    feed-type))

(defn generate
  "Generate a JDOM2 Document from a Buran feed map.
  
  Generator dispatch uses the explicit feed-type-generators map. Failures
  surface as ExceptionInfo with :type :buran/generate-error, except invalid
  Hiccup data errors which keep :buran.data/invalid-hiccup."
  [feed]
  (try
    (let [feed-type (get-in feed [:info :feed-type])
          _         (validate-generator-feed-type! feed-type)
          generator (get feed-type-generators feed-type)
          document  (generator feed)]
      (if-let [style-sheet (get-in feed [:info :style-sheet])]
        (output/prepend-style-sheet document style-sheet)
        document))
    (catch Throwable t
      (if (or (generate-error? t) (invalid-hiccup? t))
        (throw t)
        (throw (wrap-error :buran/generate-error t))))))
