(ns buran.format
  "Native feed format dispatch and shared parse/generate error contract."
  (:require [buran.data :as data]
            [buran.format.common :as common]
            [clojure.string :as str])
  (:import [java.util Locale]
           [org.jdom2 Attribute DocType Document Element Namespace]))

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

;; Parser functions take the parsed JDOM2 Document and Locale and return a
;; Buran feed map. RSS tasks and Atom tasks replace these explicit entries.
(def ^:private parser-dispatch
  {:rss090    (unimplemented-parser :rss090)
   :rss091n   (unimplemented-parser :rss091n)
   :rss091u   (unimplemented-parser :rss091u)
   :rss092    (unimplemented-parser :rss092)
   :rss093    (unimplemented-parser :rss093)
   :rss094    (unimplemented-parser :rss094)
   :rss10     (unimplemented-parser :rss10)
   :rss20-wns (unimplemented-parser :rss20-wns)
   :rss20     (unimplemented-parser :rss20)
   :atom10    (unimplemented-parser :atom10)
   :atom03    (unimplemented-parser :atom03)})

(defn- placeholder-rss-generator
  [feed-type]
  (fn [feed]
    ;; Keep the native Buran->wire conversion in the error path until the RSS
    ;; generator task replaces this placeholder.
    (common/buran->wire feed)
    (throw (UnsupportedOperationException.
            (str "Generator not implemented for " feed-type)))))

(defn- placeholder-atom-generator
  [feed-type]
  (fn [feed]
    ;; Atom placeholders remain isolated here until buran-wh5.7.
    (common/buran->synd feed)
    (throw (UnsupportedOperationException.
            (str "Generator not implemented for " feed-type)))))

;; Explicit feed-type -> generator map for all ten ROME feed types. Each
;; generator takes a Buran feed map and returns a JDOM2 Document.
(def feed-type-generators
  {"rss_0.9"   (placeholder-rss-generator "rss_0.9")
   "rss_0.91N" (placeholder-rss-generator "rss_0.91N")
   "rss_0.91U" (placeholder-rss-generator "rss_0.91U")
   "rss_0.92"  (placeholder-rss-generator "rss_0.92")
   "rss_0.93"  (placeholder-rss-generator "rss_0.93")
   "rss_0.94"  (placeholder-rss-generator "rss_0.94")
   "rss_1.0"   (placeholder-rss-generator "rss_1.0")
   "rss_2.0"   (placeholder-rss-generator "rss_2.0")
   "atom_1.0"  (placeholder-atom-generator "atom_1.0")
   "atom_0.3"  (placeholder-atom-generator "atom_0.3")})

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
          generator (get feed-type-generators feed-type)]
      (generator feed))
    (catch Throwable t
      (if (or (generate-error? t) (invalid-hiccup? t))
        (throw t)
        (throw (wrap-error :buran/generate-error t))))))
