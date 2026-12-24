;; Portions of this namespace are ported from ROME 2.2.0
;; (https://github.com/rometools/rome), licensed under the Apache License, Version 2.0.
;; See THIRD_PARTY_NOTICES.md for the notice and license text.
(ns buran.format.rss
  "Native RSS parser implementations ported from ROME 2.2.0."
  (:require [buran.date :as date]
            [buran.format.common :as common])
  (:import [java.util Locale]
           [org.jdom2 Content DocType Document Element EntityRef Namespace ProcessingInstruction Text]
           [org.jdom2.output XMLOutputter]))

(set! *warn-on-reflection* true)

(def ^:private rdf-uri "http://www.w3.org/1999/02/22-rdf-syntax-ns#")
(def ^:private rss09-uri "http://my.netscape.com/rdf/simple/0.9/")
(def ^:private rss10-uri "http://purl.org/rss/1.0/")
(def ^:private rss20-backend-uri "http://backend.userland.com/rss2")
(def ^:private content-uri "http://purl.org/rss/1.0/modules/content/")

(def ^:private ^Namespace rdf-ns (Namespace/getNamespace rdf-uri))
(def ^:private ^Namespace rss09-ns (Namespace/getNamespace rss09-uri))
(def ^:private ^Namespace rss10-ns (Namespace/getNamespace rss10-uri))
(def ^:private ^Namespace rss20-backend-ns (Namespace/getNamespace rss20-backend-uri))
(def ^:private ^Namespace content-ns (Namespace/getNamespace content-uri))
(def ^:private ^Namespace no-ns Namespace/NO_NAMESPACE)
(def ^:private ^Namespace rdf-gen-ns (Namespace/getNamespace "rdf" rdf-uri))
(def ^:private rss091-netscape-public-id
  "-//Netscape Communications//DTD RSS 0.91//EN")
(def ^:private rss091-netscape-system-id
  "http://my.netscape.com/publish/formats/rss-0.91.dtd")

(def ^:private valid-skip-days
  #{"sunday" "monday" "tuesday" "wednesday" "thursday" "friday" "saturday"})

;; ---------------------------------------------------------------------------
;; Small JDOM2 helpers

(defn- with-child-text
  [m ^Element parent ^String child-name ^Namespace ns k]
  (if-let [^Element child (.getChild parent child-name ns)]
    (assoc m k (.getText child))
    m))

(defn- parse-int
  [^String s]
  (when s
    (try
      (Integer/valueOf (.trim s))
      (catch Exception _
        nil))))

(defn- parse-long-or
  [^String s default]
  (if (nil? s)
    default
    (try
      (Long/parseLong (.trim s))
      (catch Exception _
        default))))

(defn- blank-string?
  [^String s]
  (or (nil? s)
      (zero? (.length s))
      (zero? (.length (.trim s)))))

(defn- style-sheet
  [^Document document]
  (loop [contents (seq (.getContent document))]
    (when-let [^Content c (first contents)]
      (if (instance? ProcessingInstruction c)
        (let [^ProcessingInstruction pi c]
          (if (= "text/xsl" (.getPseudoAttributeValue pi "type"))
            (.getPseudoAttributeValue pi "href")
            (recur (next contents))))
        (recur (next contents))))))

;; ---------------------------------------------------------------------------
;; Shared parser values

(defn- parse-categories
  [elements]
  (let [categories
        (vec
         (keep
          (fn [^Element e]
            (let [text (.getText e)]
              (when-not (blank-string? text)
                (assoc (common/new-rss-category)
                       :domain (.getAttributeValue e "domain")
                       :value text))))
          elements))]
    (when (seq categories)
      categories)))

(defn- parse-cloud
  [^Element e-cloud]
  (let [cloud (common/new-rss-cloud)
        cloud (if-let [v (.getAttributeValue e-cloud "domain")]
                (assoc cloud :domain v)
                cloud)
        cloud (if-let [v (.getAttributeValue e-cloud "port")]
                (assoc cloud :port (Integer/parseInt (.trim v)))
                cloud)
        cloud (if-let [v (.getAttributeValue e-cloud "path")]
                (assoc cloud :path v)
                cloud)
        cloud (if-let [v (.getAttributeValue e-cloud "registerProcedure")]
                (assoc cloud :register-procedure v)
                cloud)
        cloud (if-let [v (.getAttributeValue e-cloud "protocol")]
                (assoc cloud :protocol v)
                cloud)]
    cloud))

(defn- parse-source
  [^Element e-source]
  (assoc (common/new-rss-source)
         :url (.getAttributeValue e-source "url")
         :value (.getText e-source)))

(defn- parse-enclosure
  [^Element e-enclosure]
  (let [enclosure (common/new-rss-enclosure)
        enclosure (if-let [url (.getAttributeValue e-enclosure "url")]
                    (assoc enclosure :url url)
                    enclosure)
        enclosure (assoc enclosure
                         :length (parse-long-or (.getAttributeValue e-enclosure "length") 0))
        enclosure (if-let [type (.getAttributeValue e-enclosure "type")]
                    (assoc enclosure :type type)
                    enclosure)]
    enclosure))

(defn- extract-item-foreign-markup
  [^Element e-item ^Namespace rss-ns modules]
  (vec
   (remove
    (fn [^Element element]
      (and (= "encoded" (.getName element))
           (= content-ns (.getNamespace element))))
    (common/extract-foreign-markup e-item rss-ns modules))))

;; ---------------------------------------------------------------------------
;; Text formats

(defn- plain-item-description
  [^Element e-desc]
  (assoc (common/new-rss-description)
         :type "text/plain"
         :value (.getText e-desc)))

(defn- mixed-description-value
  [^Element e-desc]
  (let [sb (StringBuilder.)
        outputter (XMLOutputter.)]
    (doseq [^Content c (.getContent e-desc)]
      (cond
        (instance? Text c)
        (.append sb (.getValue c))

        (instance? EntityRef c)
        (.append sb (.getValue c))

        (instance? Element c)
        (.append sb (.outputString outputter ^Element c))

        :else nil))
    (.toString sb)))

(defn- mixed-item-description
  [^Element e-desc]
  (let [desc-type (or (.getAttributeValue e-desc "type") "text/html")]
    (assoc (common/new-rss-description)
           :type desc-type
           :value (mixed-description-value e-desc))))

;; ---------------------------------------------------------------------------
;; RSS 0.90 and 1.0 element lookups

(defn- parse-rss090-image
  [^Element e-image ^Namespace rss-ns]
  (when e-image
    (let [image (common/new-rss-image)]
      (-> image
          (with-child-text e-image "title" rss-ns :title)
          (with-child-text e-image "url" rss-ns :url)
          (with-child-text e-image "link" rss-ns :link)))))

(defn- parse-userland-image
  [^Element e-image ^Namespace rss-ns]
  (when-let [image (parse-rss090-image e-image rss-ns)]
    (let [image (if-let [^Element width (.getChild e-image "width" rss-ns)]
                  (if-let [value (parse-int (.getText width))]
                    (assoc image :width value)
                    image)
                  image)
          image (if-let [^Element height (.getChild e-image "height" rss-ns)]
                  (if-let [value (parse-int (.getText height))]
                    (assoc image :height value)
                    image)
                  image)
          image (if-let [^Element description (.getChild e-image "description" rss-ns)]
                  (assoc image :description (.getText description))
                  image)]
      image)))

(defn- parse-text-input
  [^Element e-text-input ^Namespace rss-ns]
  (when e-text-input
    (let [text-input (common/new-rss-text-input)]
      (-> text-input
          (with-child-text e-text-input "title" rss-ns :title)
          (with-child-text e-text-input "description" rss-ns :description)
          (with-child-text e-text-input "name" rss-ns :name)
          (with-child-text e-text-input "link" rss-ns :link)))))

;; ---------------------------------------------------------------------------
;; Item parsers

(defn- parse-rss090-item
  [_rss-root ^Element e-item ^Namespace rss-ns item-module-uris _content-ns locale]
  (let [item (common/new-rss-item)
        item (with-child-text item e-item "title" rss-ns :title)
        item (if-let [^Element e-link (.getChild e-item "link" rss-ns)]
               (let [value (.getText e-link)]
                 (assoc item :link value :uri value))
               item)
        modules (vec (common/parse-modules e-item item-module-uris locale))
        foreign (extract-item-foreign-markup e-item rss-ns modules)]
    (assoc item
           :modules modules
           :foreign-markup foreign)))

(defn- parse-userland-item
  [rss-root ^Element e-item ^Namespace rss-ns item-module-uris ^Namespace content-ns
   description-parser locale]
  (let [item (parse-rss090-item rss-root e-item rss-ns item-module-uris content-ns locale)
        item (if-let [^Element e-desc (.getChild e-item "description" rss-ns)]
               (assoc item :description (description-parser e-desc))
               item)
        item (if-let [^Element e-pub-date (.getChild e-item "pubDate" rss-ns)]
               (assoc item :pub-date (date/parse-date (.getText e-pub-date) locale))
               item)
        item (if-let [^Element e-encoded (.getChild e-item "encoded" content-ns)]
               (assoc item :content
                      (assoc (common/new-rss-content)
                             :type "html"
                             :value (.getText e-encoded)))
               item)]
    item))

(defn- parse-rss092-item
  [rss-root ^Element e-item ^Namespace rss-ns item-module-uris ^Namespace content-ns locale]
  (let [item (parse-userland-item rss-root e-item rss-ns item-module-uris content-ns
                                  mixed-item-description locale)
        item (if-let [^Element e-source (.getChild e-item "source" rss-ns)]
               (assoc item :source (parse-source e-source))
               item)
        enclosures (.getChildren e-item "enclosure")
        item (if (seq enclosures)
               (assoc item :enclosures (mapv parse-enclosure enclosures))
               item)
        categories (parse-categories (.getChildren e-item "category"))]
    (if categories
      (assoc item :categories categories)
      item)))

(defn- parse-rss093-item
  [rss-root ^Element e-item ^Namespace rss-ns item-module-uris ^Namespace content-ns locale]
  (let [item (parse-rss092-item rss-root e-item rss-ns item-module-uris content-ns locale)
        item (if-let [^Element e-pub-date (.getChild e-item "pubDate" rss-ns)]
               (assoc item :pub-date (date/parse-date (.getText e-pub-date) locale))
               item)
        item (if-let [^Element e-exp-date (.getChild e-item "expirationDate" rss-ns)]
               (assoc item :expiration-date (date/parse-date (.getText e-exp-date) locale))
               item)
        item (if-let [^Element e-desc (.getChild e-item "description" rss-ns)]
               (if-let [desc-type (.getAttributeValue e-desc "type")]
                 (assoc-in item [:description :type] desc-type)
                 item)
               item)]
    item))

(defn- parse-rss094-item
  [rss-root ^Element e-item ^Namespace rss-ns item-module-uris ^Namespace content-ns locale]
  (let [item (assoc (parse-rss093-item rss-root e-item rss-ns item-module-uris content-ns locale)
                    :expiration-date nil)
        item (with-child-text item e-item "author" rss-ns :author)
        item (if-let [^Element e-guid (.getChild e-item "guid" rss-ns)]
               (let [att (.getAttributeValue e-guid "isPermaLink")
                     perma-link (if att
                                  (.equalsIgnoreCase att "true")
                                  true)
                     guid (assoc (common/new-rss-guid)
                                 :perma-link perma-link
                                 :value (.getText e-guid))]
                 (assoc item :guid guid))
               item)
        item (with-child-text item e-item "comments" rss-ns :comments)]
    item))

(defn- parse-rss10-item
  [rss-root ^Element e-item ^Namespace rss-ns item-module-uris ^Namespace content-ns locale]
  (let [item (parse-rss090-item rss-root e-item rss-ns item-module-uris content-ns locale)
        item (if-let [^Element e-desc (.getChild e-item "description" rss-ns)]
               (assoc item :description (plain-item-description e-desc))
               item)
        item (if-let [^Element e-encoded (.getChild e-item "encoded" content-ns)]
               (assoc item :content
                      (assoc (common/new-rss-content)
                             :type "html"
                             :value (.getText e-encoded)))
               item)
        item (if-let [about (.getAttributeValue e-item "about" rdf-ns)]
               (assoc item :uri about)
               item)]
    item))

;; ---------------------------------------------------------------------------
;; Channel parsers

(defn- parse-base-channel
  [^Document document feed-type ^Namespace rss-ns feed-module-uris
   image-parser text-input-getter items-getter item-parser locale]
  (let [^Element root (.getRootElement document)
        ^Element e-channel (.getChild root "channel" rss-ns)
        channel (assoc (common/new-rss-channel feed-type)
                       :style-sheet (style-sheet document))
        channel (-> channel
                    (with-child-text e-channel "title" rss-ns :title)
                    (with-child-text e-channel "link" rss-ns :link)
                    (with-child-text e-channel "description" rss-ns :description))
        channel (assoc channel :image (image-parser root e-channel))
        channel (assoc channel :text-input
                       (parse-text-input (text-input-getter root e-channel) rss-ns))
        root-modules (vec (common/parse-modules root feed-module-uris locale))
        channel-modules (vec (common/parse-modules e-channel feed-module-uris locale))
        modules (into root-modules channel-modules)
        channel (assoc channel :modules modules)
        items (mapv (fn [^Element e-item]
                      (item-parser root e-item locale))
                    (items-getter root e-channel))
        channel (assoc channel :items items)
        foreign (common/extract-foreign-markup e-channel rss-ns modules)]
    (assoc channel :foreign-markup foreign)))

(defn- validate-skip-hours
  [hours]
  (doseq [hour hours]
    (when (or (< hour 0) (> hour 24))
      (throw (IllegalArgumentException. (str "Invalid hour [" hour "]")))))
  hours)

(defn- validate-skip-days
  [days]
  (mapv (fn [^String day]
          (let [lower (.toLowerCase day)]
            (when-not (contains? valid-skip-days lower)
              (throw (IllegalArgumentException. (str "Invalid day [" lower "]"))))
            lower))
        days))

(defn- parse-userland-channel
  [^Document document feed-type ^Namespace rss-ns feed-module-uris
   ^String text-input-label item-parser locale]
  (let [channel (parse-base-channel
                 document feed-type rss-ns feed-module-uris
                 (fn [^Element _root ^Element e-channel]
                   (parse-userland-image (.getChild e-channel "image" rss-ns) rss-ns))
                 (fn [^Element _root ^Element e-channel]
                   (.getChild e-channel text-input-label rss-ns))
                 (fn [^Element _root ^Element e-channel]
                   (.getChildren e-channel "item" rss-ns))
                 item-parser
                 locale)
        ^Element root (.getRootElement document)
        ^Element e-channel (.getChild root "channel" rss-ns)
        channel (-> channel
                    (with-child-text e-channel "language" rss-ns :language)
                    (with-child-text e-channel "rating" rss-ns :rating)
                    (with-child-text e-channel "copyright" rss-ns :copyright))
        channel (if-let [^Element e-pub-date (.getChild e-channel "pubDate" rss-ns)]
                  (assoc channel :pub-date (date/parse-date (.getText e-pub-date) locale))
                  channel)
        channel (if-let [^Element e-last-build-date (.getChild e-channel "lastBuildDate" rss-ns)]
                  (assoc channel :last-build-date
                         (date/parse-date (.getText e-last-build-date) locale))
                  channel)
        channel (-> channel
                    (with-child-text e-channel "docs" rss-ns :docs)
                    (with-child-text e-channel "generator" rss-ns :generator)
                    (with-child-text e-channel "managingEditor" rss-ns :managing-editor)
                    (with-child-text e-channel "webMaster" rss-ns :web-master))
        channel (if-let [^Element e-skip-hours (.getChild e-channel "skipHours")]
                  (let [hours (mapv (fn [^Element e-hour]
                                      (Integer/valueOf (.trim (.getText e-hour))))
                                    (.getChildren e-skip-hours "hour" rss-ns))]
                    (assoc channel :skip-hours (validate-skip-hours hours)))
                  channel)
        channel (if-let [^Element e-skip-days (.getChild e-channel "skipDays")]
                  (let [days (mapv (fn [^Element e-day]
                                     (.trim (.getText e-day)))
                                   (.getChildren e-skip-days "day" rss-ns))]
                    (assoc channel :skip-days (validate-skip-days days)))
                  channel)]
    channel))

(defn- parse-rss092-channel
  [^Document document feed-type ^Namespace rss-ns feed-module-uris item-parser locale]
  (let [channel (parse-userland-channel document feed-type rss-ns feed-module-uris
                                        "textInput" item-parser locale)
        ^Element root (.getRootElement document)
        ^Element e-channel (.getChild root "channel" rss-ns)]
    (if-let [^Element e-cloud (.getChild e-channel "cloud" rss-ns)]
      (assoc channel :cloud (parse-cloud e-cloud))
      channel)))

(defn- parse-rss094-channel
  [^Document document feed-type ^Namespace rss-ns feed-module-uris item-parser locale]
  (let [channel (parse-rss092-channel document feed-type rss-ns feed-module-uris item-parser locale)
        ^Element root (.getRootElement document)
        ^Element e-channel (.getChild root "channel" rss-ns)
        categories (parse-categories (.getChildren e-channel "category" rss-ns))
        channel (if categories
                  (assoc channel :categories categories)
                  channel)
        channel (if-let [^Element e-ttl (.getChild e-channel "ttl" rss-ns)]
                  (if-let [ttl (parse-int (.getText e-ttl))]
                    (assoc channel :ttl ttl)
                    channel)
                  channel)]
    channel))

(defn- parse-rss090-wire
  [^Document document locale]
  (parse-base-channel
   document "rss_0.9" rss09-ns []
   (fn [^Element root ^Element _e-channel]
     (parse-rss090-image (.getChild root "image" rss09-ns) rss09-ns))
   (fn [^Element root ^Element _e-channel]
     (.getChild root "textinput" rss09-ns))
   (fn [^Element root ^Element _e-channel]
     (.getChildren root "item" rss09-ns))
   (fn [root e-item item-locale]
     (parse-rss090-item root e-item rss09-ns [] content-ns item-locale))
   locale))

(defn- parse-rss10-wire
  [^Document document locale]
  (let [channel (parse-base-channel
                 document "rss_1.0" rss10-ns [common/sy-uri common/dc-uri]
                 (fn [^Element root ^Element _e-channel]
                   (parse-rss090-image (.getChild root "image" rss10-ns) rss10-ns))
                 (fn [^Element root ^Element _e-channel]
                   (.getChild root "textinput" rss10-ns))
                 (fn [^Element root ^Element _e-channel]
                   (.getChildren root "item" rss10-ns))
                 (fn [root e-item item-locale]
                   (parse-rss10-item root e-item rss10-ns [common/dc-uri] content-ns item-locale))
                 locale)
        ^Element root (.getRootElement document)
        ^Element e-channel (.getChild root "channel" rss10-ns)]
    (if-let [about (.getAttributeValue e-channel "about" rdf-ns)]
      (assoc channel :uri about)
      channel)))

(defn- parse-rss091u-wire
  [^Document document locale]
  (parse-userland-channel
   document "rss_0.91U" no-ns [] "textInput"
   (fn [root e-item item-locale]
     (parse-userland-item root e-item no-ns [] content-ns
                          plain-item-description item-locale))
   locale))

(defn- parse-rss091n-wire
  [^Document document locale]
  (parse-userland-channel
   document "rss_0.91N" no-ns [] "textinput"
   (fn [root e-item item-locale]
     (parse-userland-item root e-item no-ns [] content-ns
                          plain-item-description item-locale))
   locale))

(defn- parse-rss092-wire
  [^Document document locale]
  (parse-rss092-channel
   document "rss_0.92" no-ns []
   (fn [root e-item item-locale]
     (parse-rss092-item root e-item no-ns [] content-ns item-locale))
   locale))

(defn- parse-rss093-wire
  [^Document document locale]
  (parse-rss092-channel
   document "rss_0.93" no-ns []
   (fn [root e-item item-locale]
     (parse-rss093-item root e-item no-ns [] content-ns item-locale))
   locale))

(defn- parse-rss094-wire
  [^Document document locale]
  (parse-rss094-channel
   document "rss_0.94" no-ns []
   (fn [root e-item item-locale]
     (parse-rss094-item root e-item no-ns [] content-ns item-locale))
   locale))

(defn- parse-rss20-wire
  [^Document document locale]
  (parse-rss094-channel
   document "rss_2.0" no-ns [common/dc-uri]
   (fn [root e-item item-locale]
     (parse-rss094-item root e-item no-ns [common/dc-uri] content-ns item-locale))
   locale))

(defn- parse-rss20-wns-wire
  [^Document document locale]
  (parse-rss094-channel
   document "rss_2.0" rss20-backend-ns [common/dc-uri]
   (fn [root e-item item-locale]
     (parse-rss094-item root e-item rss20-backend-ns [common/dc-uri] content-ns item-locale))
   locale))

;; ---------------------------------------------------------------------------
;; Public parser entry points

(defn parse-rss090
  "Parse an RSS 0.90 document into a Buran feed map."
  [^Document document ^Locale locale]
  (common/wire->buran (parse-rss090-wire document (or locale Locale/US))))

(defn parse-rss091n
  "Parse an RSS 0.91 Netscape document into a Buran feed map."
  [^Document document ^Locale locale]
  (common/wire->buran (parse-rss091n-wire document (or locale Locale/US))))

(defn parse-rss091u
  "Parse an RSS 0.91 Userland document into a Buran feed map."
  [^Document document ^Locale locale]
  (common/wire->buran (parse-rss091u-wire document (or locale Locale/US))))

(defn parse-rss092
  "Parse an RSS 0.92 document into a Buran feed map."
  [^Document document ^Locale locale]
  (common/wire->buran (parse-rss092-wire document (or locale Locale/US))))

(defn parse-rss093
  "Parse an RSS 0.93 document into a Buran feed map."
  [^Document document ^Locale locale]
  (common/wire->buran (parse-rss093-wire document (or locale Locale/US))))

(defn parse-rss094
  "Parse an RSS 0.94 document into a Buran feed map."
  [^Document document ^Locale locale]
  (common/wire->buran (parse-rss094-wire document (or locale Locale/US))))

(defn parse-rss10
  "Parse an RSS 1.0 document into a Buran feed map."
  [^Document document ^Locale locale]
  (common/wire->buran (parse-rss10-wire document (or locale Locale/US))))

(defn parse-rss20
  "Parse an RSS 2.0 document into a Buran feed map."
  [^Document document ^Locale locale]
  (common/wire->buran (parse-rss20-wire document (or locale Locale/US))))

(defn parse-rss20-wns
  "Parse an RSS 2.0 document using the backend namespace into a Buran feed map."
  [^Document document ^Locale locale]
  (common/wire->buran (parse-rss20-wns-wire document (or locale Locale/US))))

;; ---------------------------------------------------------------------------
;; RSS 2.0 generator

(def ^:private ^Namespace content-gen-ns (Namespace/getNamespace "content" content-uri))

(defn- ^Element simple-element
  [^String name value ^Namespace namespace]
  (let [element (Element. name namespace)]
    (when (some? value)
      (.addContent element (str value)))
    element))

(defn- add-literal-element
  [^Element parent ^String name value]
  (when (some? value)
    (.addContent parent (simple-element name value no-ns))))

(defn- ^Element generate-category
  [category]
  (let [element (Element. "category" no-ns)]
    (when (some? (:domain category))
      (.setAttribute element "domain" (str (:domain category))))
    (when (some? (:value category))
      (.addContent element (str (:value category))))
    element))

(defn- ^Element generate-cloud
  [cloud]
  (let [element (Element. "cloud" no-ns)
        port    (long (or (:port cloud) 0))]
    (when (some? (:domain cloud))
      (.setAttribute element "domain" (str (:domain cloud))))
    (when-not (zero? port)
      (.setAttribute element "port" (str port)))
    (when (some? (:path cloud))
      (.setAttribute element "path" (str (:path cloud))))
    (when (some? (:register-procedure cloud))
      (.setAttribute element "registerProcedure"
                     (str (:register-procedure cloud))))
    (when (some? (:protocol cloud))
      (.setAttribute element "protocol" (str (:protocol cloud))))
    element))

(defn- ^Element generate-source
  [source]
  (let [element (Element. "source" no-ns)]
    (when (some? (:url source))
      (.setAttribute element "url" (str (:url source))))
    (when (some? (:value source))
      (.addContent element (str (:value source))))
    element))

(defn- ^Element generate-enclosure
  [enclosure]
  (let [element (Element. "enclosure" no-ns)]
    (when (some? (:url enclosure))
      (.setAttribute element "url" (str (:url enclosure))))
    (.setAttribute element "length"
                   (str (long (or (:length enclosure) 0))))
    (when (some? (:type enclosure))
      (.setAttribute element "type" (str (:type enclosure))))
    element))

(defn- populate-image
  [image ^Element e-image]
  (add-literal-element e-image "title" (:title image))
  (add-literal-element e-image "url" (:url image))
  (add-literal-element e-image "link" (:link image))
  (add-literal-element e-image "width" (:width image))
  (add-literal-element e-image "height" (:height image))
  (add-literal-element e-image "description" (:description image))
  e-image)

(defn- populate-text-input
  [text-input ^Element e-text-input]
  (add-literal-element e-text-input "title" (:title text-input))
  (add-literal-element e-text-input "description" (:description text-input))
  (add-literal-element e-text-input "name" (:name text-input))
  (add-literal-element e-text-input "link" (:link text-input))
  e-text-input)

(defn- populate-channel
  [channel ^Element e-channel]
  (add-literal-element e-channel "title" (:title channel))
  (add-literal-element e-channel "link" (:link channel))
  (add-literal-element e-channel "description" (:description channel))
  (add-literal-element e-channel "language" (:language channel))
  (add-literal-element e-channel "rating" (:rating channel))
  (add-literal-element e-channel "copyright" (:copyright channel))
  (when-let [pub-date (:pub-date channel)]
    (.addContent e-channel
                 (simple-element "pubDate"
                                 (date/format-rfc822 pub-date Locale/US)
                                 no-ns)))
  (when-let [last-build-date (:last-build-date channel)]
    (.addContent e-channel
                 (simple-element "lastBuildDate"
                                 (date/format-rfc822 last-build-date Locale/US)
                                 no-ns)))
  (add-literal-element e-channel "docs" (:docs channel))
  (add-literal-element e-channel "managingEditor" (:managing-editor channel))
  (add-literal-element e-channel "webMaster" (:web-master channel))
  (when (seq (:skip-hours channel))
    (let [skip-hours (Element. "skipHours" no-ns)]
      (doseq [hour (:skip-hours channel)]
        (.addContent skip-hours (simple-element "hour" hour no-ns)))
      (.addContent e-channel skip-hours)))
  (when (seq (:skip-days channel))
    (let [skip-days (Element. "skipDays" no-ns)]
      (doseq [day (:skip-days channel)]
        (.addContent skip-days (simple-element "day" day no-ns)))
      (.addContent e-channel skip-days)))
  (when-let [cloud (:cloud channel)]
    (.addContent e-channel (generate-cloud cloud)))
  (add-literal-element e-channel "generator" (:generator channel))
  (when-let [ttl (:ttl channel)]
    (when (> ttl -1)
      (.addContent e-channel (simple-element "ttl" ttl no-ns))))
  (doseq [category (:categories channel)]
    (.addContent e-channel (generate-category category)))
  (common/generate-foreign-markup e-channel (:foreign-markup channel))
  e-channel)

(defn- populate-item
  [item ^Element e-item]
  (add-literal-element e-item "title" (:title item))
  (add-literal-element e-item "link" (:link item))
  (common/generate-foreign-markup e-item (:foreign-markup item))
  (when-let [description (:description item)]
    (.addContent e-item
                 (simple-element "description" (:value description) no-ns)))
  (let [content         (:content item)
        content-module? (some #(= content-uri (:uri %)) (:modules item))]
    (when (and content (not content-module?))
      (let [e-content (Element. "encoded" content-gen-ns)]
        (when (some? (:value content))
          (.addContent e-content (str (:value content))))
        (.addContent e-item e-content))))
  (when-let [source (:source item)]
    (.addContent e-item (generate-source source)))
  (doseq [enclosure (:enclosures item)]
    (.addContent e-item (generate-enclosure enclosure)))
  (doseq [category (:categories item)]
    (.addContent e-item (generate-category category)))
  (when-let [pub-date (:pub-date item)]
    (.addContent e-item
                 (simple-element "pubDate"
                                 (date/format-rfc822 pub-date Locale/US)
                                 no-ns)))
  (add-literal-element e-item "author" (:author item))
  (add-literal-element e-item "comments" (:comments item))
  (when-let [guid (:guid item)]
    (let [e-guid (simple-element "guid" (:value guid) no-ns)]
      (when (false? (:perma-link guid))
        (.setAttribute e-guid "isPermaLink" "false"))
      (.addContent e-item e-guid)))
  e-item)

(defn- check-channel-constraints
  [^Element e-channel]
  (common/check-not-null-and-length "rss_2.0" e-channel "title" 0 -1 no-ns)
  (common/check-not-null-and-length "rss_2.0" e-channel "description" 0 -1 no-ns)
  (common/check-not-null-and-length "rss_2.0" e-channel "link" 0 -1 no-ns))

(defn- check-image-constraints
  [^Element e-image]
  (common/check-not-null-and-length "rss_2.0" e-image "title" 0 -1 no-ns)
  (common/check-not-null-and-length "rss_2.0" e-image "url" 0 -1 no-ns))

(defn- check-text-input-constraints
  [^Element e-text-input]
  (common/check-not-null-and-length "rss_2.0" e-text-input "title" 0 -1 no-ns)
  (common/check-not-null-and-length "rss_2.0" e-text-input "description" 0 -1 no-ns)
  (common/check-not-null-and-length "rss_2.0" e-text-input "name" 0 -1 no-ns)
  (common/check-not-null-and-length "rss_2.0" e-text-input "link" 0 -1 no-ns))

(defn- add-image
  [channel ^Element e-channel]
  (when-let [image (:image channel)]
    (let [e-image (Element. "image" no-ns)]
      (populate-image image e-image)
      (check-image-constraints e-image)
      (.addContent e-channel e-image))))

(defn- add-text-input
  [channel ^Element e-channel]
  (when-let [text-input (:text-input channel)]
    (let [e-text-input (Element. "textInput" no-ns)]
      (populate-text-input text-input e-text-input)
      (check-text-input-constraints e-text-input)
      (.addContent e-channel e-text-input))))

(defn- add-item
  [item ^Element e-channel]
  (let [e-item (Element. "item" no-ns)]
    (populate-item item e-item)
    (common/generate-item-modules (:modules item) e-item)
    (.addContent e-channel e-item)))

(defn- add-items
  [channel ^Element e-channel]
  (doseq [item (:items channel)]
    (add-item item e-channel)))

(defn- add-channel
  [channel ^Element root]
  (let [e-channel (Element. "channel" no-ns)]
    (populate-channel channel e-channel)
    (check-channel-constraints e-channel)
    (.addContent root e-channel)
    (common/generate-feed-modules (:modules channel) e-channel)
    (add-image channel e-channel)
    (add-text-input channel e-channel)
    (add-items channel e-channel)
    e-channel))

(defn- ^Element create-rss20-root
  [channel]
  (let [root (Element. "rss" no-ns)]
    (.setAttribute root "version" "2.0")
    (.addNamespaceDeclaration root content-gen-ns)
    (common/generate-module-namespace-defs root [common/dc-uri])
    root))

(defn- generate-rss20-wire
  [wire]
  (let [root (create-rss20-root wire)]
    (add-channel wire root)
    (common/purge-unused-namespace-declarations root)
    (Document. root)))

(defn generate-rss20
  "Generate an RSS 2.0 JDOM2 Document from a Buran feed map."
  [feed]
  (generate-rss20-wire (common/buran->wire feed)))

;; ---------------------------------------------------------------------------
;; RSS 0.90 generator

(defn- overlay-lost-channel-field
  [wire info feed field]
  (cond
    (contains? info field) (assoc wire field (get info field))
    (contains? feed field) (assoc wire field (get feed field))
    :else wire))

(defn- feed->generator-wire
  [feed]
  (let [feed (or feed {})
        info (or (:info feed) {})
        wire (reduce (fn [wire field]
                       (overlay-lost-channel-field wire info feed field))
                     (common/buran->wire feed)
                     [:rating :last-build-date :skip-hours :skip-days :text-input])
        raw-image (:image info)]
    (if (and (map? raw-image) (contains? raw-image :description))
      (assoc-in wire [:image :description] (:description raw-image))
      wire)))

(defn- add-literal-element-in
  [^Element parent ^String name value ^Namespace namespace]
  (when (some? value)
    (.addContent parent (simple-element name value namespace)))
  parent)

(defn- populate-rss090-channel
  [channel ^Element e-channel]
  (add-literal-element-in e-channel "title" (:title channel) rss09-ns)
  (add-literal-element-in e-channel "link" (:link channel) rss09-ns)
  (add-literal-element-in e-channel "description" (:description channel) rss09-ns)
  e-channel)

(defn- check-rss090-channel-constraints
  [^Element e-channel]
  (common/check-not-null-and-length "rss_0.9" e-channel "title" 0 40 rss09-ns)
  (common/check-not-null-and-length "rss_0.9" e-channel "description" 0 500 rss09-ns)
  (common/check-not-null-and-length "rss_0.9" e-channel "link" 0 500 rss09-ns))

(defn- add-rss090-channel
  [channel ^Element root]
  (let [e-channel (Element. "channel" rss09-ns)]
    (populate-rss090-channel channel e-channel)
    (check-rss090-channel-constraints e-channel)
    (.addContent root e-channel)
    e-channel))

(defn- populate-rss090-image
  [image ^Element e-image]
  (add-literal-element-in e-image "title" (:title image) rss09-ns)
  (add-literal-element-in e-image "url" (:url image) rss09-ns)
  (add-literal-element-in e-image "link" (:link image) rss09-ns)
  e-image)

(defn- check-rss090-image-constraints
  [^Element e-image]
  (common/check-not-null-and-length "rss_0.9" e-image "title" 0 40 rss09-ns)
  (common/check-not-null-and-length "rss_0.9" e-image "url" 0 500 rss09-ns)
  (common/check-not-null-and-length "rss_0.9" e-image "link" 0 500 rss09-ns))

(defn- add-rss090-image
  [channel ^Element root]
  (when-let [image (:image channel)]
    (let [e-image (Element. "image" rss09-ns)]
      (populate-rss090-image image e-image)
      (check-rss090-image-constraints e-image)
      (.addContent root e-image))))

(defn- populate-rss090-text-input
  [text-input ^Element e-text-input]
  (add-literal-element-in e-text-input "title" (:title text-input) rss09-ns)
  (add-literal-element-in e-text-input "description" (:description text-input) rss09-ns)
  (add-literal-element-in e-text-input "name" (:name text-input) rss09-ns)
  (add-literal-element-in e-text-input "link" (:link text-input) rss09-ns)
  e-text-input)

(defn- check-rss090-text-input-constraints
  [^Element e-text-input]
  (common/check-not-null-and-length "rss_0.9" e-text-input "title" 0 40 rss09-ns)
  (common/check-not-null-and-length "rss_0.9" e-text-input "description" 0 100 rss09-ns)
  (common/check-not-null-and-length "rss_0.9" e-text-input "name" 0 500 rss09-ns)
  (common/check-not-null-and-length "rss_0.9" e-text-input "link" 0 500 rss09-ns))

(defn- add-rss090-text-input
  [channel ^Element root]
  (when-let [text-input (:text-input channel)]
    (let [e-text-input (Element. "textInput" rss09-ns)]
      (populate-rss090-text-input text-input e-text-input)
      (check-rss090-text-input-constraints e-text-input)
      (.addContent root e-text-input))))

(defn- populate-rss090-item
  [item ^Element e-item]
  (add-literal-element-in e-item "title" (:title item) rss09-ns)
  (add-literal-element-in e-item "link" (:link item) rss09-ns)
  (common/generate-foreign-markup e-item (:foreign-markup item))
  e-item)

(defn- check-rss090-item-constraints
  [^Element e-item]
  (common/check-not-null-and-length "rss_0.9" e-item "title" 0 100 rss09-ns)
  (common/check-not-null-and-length "rss_0.9" e-item "link" 0 500 rss09-ns))

(defn- add-rss090-item
  [item ^Element root]
  (let [e-item (Element. "item" rss09-ns)]
    (populate-rss090-item item e-item)
    (check-rss090-item-constraints e-item)
    (.addContent root e-item)))

(defn- add-rss090-items
  [channel ^Element root]
  (doseq [item (:items channel)]
    (add-rss090-item item root))
  (let [item-count (count (.getChildren root "item" rss09-ns))]
    (when (or (< item-count 1) (> item-count 15))
      (throw (IllegalArgumentException.
              (str "Invalid rss_0.9 feed, item count is " item-count
                   " it must be between 1 an 15"))))))

(defn- ^Element create-rss090-root
  []
  (let [root (Element. "RDF" rdf-gen-ns)]
    (.addNamespaceDeclaration root rss09-ns)
    (.addNamespaceDeclaration root rdf-gen-ns)
    (.addNamespaceDeclaration root content-gen-ns)
    (common/generate-module-namespace-defs root [])
    root))

(defn- generate-rss090-wire
  [wire]
  (let [root (create-rss090-root)]
    (add-rss090-channel wire root)
    (add-rss090-image wire root)
    (add-rss090-text-input wire root)
    (add-rss090-items wire root)
    (common/generate-foreign-markup root (:foreign-markup wire))
    (common/purge-unused-namespace-declarations root)
    (Document. root)))

(defn generate-rss090
  "Generate an RSS 0.90 JDOM2 Document from a Buran feed map."
  [feed]
  (generate-rss090-wire (feed->generator-wire feed)))

;; ---------------------------------------------------------------------------
;; RSS 0.91 Userland and Netscape generators

(defn- populate-rss091-channel
  [channel ^Element e-channel]
  (add-literal-element e-channel "title" (:title channel))
  (add-literal-element e-channel "link" (:link channel))
  (add-literal-element e-channel "description" (:description channel))
  (add-literal-element e-channel "language" (:language channel))
  (add-literal-element e-channel "rating" (:rating channel))
  (add-literal-element e-channel "copyright" (:copyright channel))
  (when-let [pub-date (:pub-date channel)]
    (.addContent e-channel
                 (simple-element "pubDate"
                                 (date/format-rfc822 pub-date Locale/US)
                                 no-ns)))
  (when-let [last-build-date (:last-build-date channel)]
    (.addContent e-channel
                 (simple-element "lastBuildDate"
                                 (date/format-rfc822 last-build-date Locale/US)
                                 no-ns)))
  (add-literal-element e-channel "docs" (:docs channel))
  (add-literal-element e-channel "managingEditor" (:managing-editor channel))
  (add-literal-element e-channel "webMaster" (:web-master channel))
  (when (seq (:skip-hours channel))
    (let [e-skip-hours (Element. "skipHours" no-ns)]
      (doseq [hour (:skip-hours channel)]
        (.addContent e-skip-hours (simple-element "hour" (str hour) no-ns)))
      (.addContent e-channel e-skip-hours)))
  (when (seq (:skip-days channel))
    (let [e-skip-days (Element. "skipDays" no-ns)]
      (doseq [day (:skip-days channel)]
        (.addContent e-skip-days (simple-element "day" (str day) no-ns)))
      (.addContent e-channel e-skip-days)))
  e-channel)

(defn- check-rss091-skip-hours
  [hour-format-24? ^Element e-channel]
  (when-let [^Element e-skip-hours (.getChild e-channel "skipHours" no-ns)]
    (doseq [^Element e-hour (.getChildren e-skip-hours)]
      (let [value (Integer/parseInt (.trim (.getText e-hour)))]
        (if hour-format-24?
          (when (or (< value 1) (> value 24))
            (throw (IllegalArgumentException.
                    (str "Invalid hour value " value
                         ", it must be between 1 and 24"))))
          (when (or (< value 0) (> value 23))
            (throw (IllegalArgumentException.
                    (str "Invalid hour value " value
                         ", it must be between 0 and 23")))))))))

(defn- check-rss091-channel-constraints
  [feed-type hour-format-24? ^Element e-channel]
  (common/check-not-null-and-length feed-type e-channel "title" 1 100 no-ns)
  (common/check-not-null-and-length feed-type e-channel "description" 1 500 no-ns)
  (common/check-not-null-and-length feed-type e-channel "link" 1 500 no-ns)
  (common/check-not-null-and-length feed-type e-channel "language" 2 5 no-ns)
  (common/check-length feed-type e-channel "rating" 20 500 no-ns)
  (common/check-length feed-type e-channel "copyright" 1 100 no-ns)
  (common/check-length feed-type e-channel "pubDate" 1 100 no-ns)
  (common/check-length feed-type e-channel "lastBuildDate" 1 100 no-ns)
  (common/check-length feed-type e-channel "docs" 1 500 no-ns)
  (common/check-length feed-type e-channel "managingEditor" 1 100 no-ns)
  (common/check-length feed-type e-channel "webMaster" 1 100 no-ns)
  (check-rss091-skip-hours hour-format-24? e-channel))

(defn- populate-rss091-image
  [image ^Element e-image]
  (add-literal-element e-image "title" (:title image))
  (add-literal-element e-image "url" (:url image))
  (add-literal-element e-image "link" (:link image))
  (when-let [width (:width image)]
    (.addContent e-image (simple-element "width" (str width) no-ns)))
  (when-let [height (:height image)]
    (.addContent e-image (simple-element "height" (str height) no-ns)))
  (when-let [description (:description image)]
    (.addContent e-image (simple-element "description" description no-ns)))
  e-image)

(defn- check-rss091-image-constraints
  [feed-type ^Element e-image]
  (common/check-not-null-and-length feed-type e-image "title" 1 100 no-ns)
  (common/check-not-null-and-length feed-type e-image "url" 1 500 no-ns)
  (common/check-length feed-type e-image "link" 1 500 no-ns)
  (common/check-length feed-type e-image "width" 1 3 no-ns)
  (common/check-length feed-type e-image "description" 1 100 no-ns))

(defn- add-rss091-image
  [feed-type channel ^Element e-channel]
  (when-let [image (:image channel)]
    (let [e-image (Element. "image" no-ns)]
      (populate-rss091-image image e-image)
      (check-rss091-image-constraints feed-type e-image)
      (.addContent e-channel e-image))))

(defn- populate-rss091-text-input
  [text-input ^Element e-text-input]
  (add-literal-element e-text-input "title" (:title text-input))
  (add-literal-element e-text-input "description" (:description text-input))
  (add-literal-element e-text-input "name" (:name text-input))
  (add-literal-element e-text-input "link" (:link text-input))
  e-text-input)

(defn- check-rss091-text-input-constraints
  [feed-type ^Element e-text-input]
  (common/check-not-null-and-length feed-type e-text-input "title" 1 100 no-ns)
  (common/check-not-null-and-length feed-type e-text-input "description" 1 500 no-ns)
  (common/check-not-null-and-length feed-type e-text-input "name" 1 20 no-ns)
  (common/check-not-null-and-length feed-type e-text-input "link" 1 500 no-ns))

(defn- add-rss091-text-input
  [feed-type text-input-label channel ^Element e-channel]
  (when-let [text-input (:text-input channel)]
    (let [e-text-input (Element. ^String text-input-label no-ns)]
      (populate-rss091-text-input text-input e-text-input)
      (check-rss091-text-input-constraints feed-type e-text-input)
      (.addContent e-channel e-text-input))))

(defn- populate-rss091-item
  [item ^Element e-item]
  (add-literal-element e-item "title" (:title item))
  (add-literal-element e-item "link" (:link item))
  (common/generate-foreign-markup e-item (:foreign-markup item))
  (when-let [description (:description item)]
    (.addContent e-item (simple-element "description" (:value description) no-ns)))
  (let [content         (:content item)
        content-module? (some #(= content-uri (:uri %)) (:modules item))]
    (when (and content (not content-module?))
      (let [e-content (Element. "encoded" content-gen-ns)]
        (when (some? (:value content))
          (.addContent e-content (str (:value content))))
        (.addContent e-item e-content))))
  e-item)

(defn- check-rss091-item-constraints
  [feed-type ^Element e-item]
  (common/check-not-null-and-length feed-type e-item "title" 1 100 no-ns)
  (common/check-not-null-and-length feed-type e-item "link" 1 500 no-ns)
  (common/check-length feed-type e-item "description" 1 500 no-ns))

(defn- add-rss091-item
  [feed-type item ^Element e-channel]
  (let [e-item (Element. "item" no-ns)]
    (populate-rss091-item item e-item)
    (check-rss091-item-constraints feed-type e-item)
    (.addContent e-channel e-item)))

(defn- add-rss091-items
  [feed-type channel ^Element e-channel]
  (doseq [item (:items channel)]
    (add-rss091-item feed-type item e-channel))
  (let [item-count (count (.getChildren e-channel "item" no-ns))]
    (when (or (< item-count 1) (> item-count 15))
      (throw (IllegalArgumentException.
              (str "Invalid " feed-type " feed, item count is " item-count
                   " it must be between 1 an 15"))))))

(defn- add-rss091-channel
  [feed-type text-input-label hour-format-24? channel ^Element root]
  (let [e-channel (Element. "channel" no-ns)]
    (populate-rss091-channel channel e-channel)
    (check-rss091-channel-constraints feed-type hour-format-24? e-channel)
    (.addContent root e-channel)
    (add-rss091-image feed-type channel e-channel)
    (add-rss091-text-input feed-type text-input-label channel e-channel)
    (add-rss091-items feed-type channel e-channel)
    e-channel))

(defn- ^Element create-rss091-root
  []
  (let [root (Element. "rss" no-ns)]
    (.setAttribute root "version" "0.91")
    (.addNamespaceDeclaration root content-gen-ns)
    (common/generate-module-namespace-defs root [])
    root))

(defn- generate-rss091-wire
  [feed-type text-input-label hour-format-24? doctype? wire]
  (let [root (create-rss091-root)]
    (add-rss091-channel feed-type text-input-label hour-format-24? wire root)
    (common/purge-unused-namespace-declarations root)
    (let [document (Document. root)]
      (when doctype?
        (.setDocType document
                     (DocType. "rss"
                               rss091-netscape-public-id
                               rss091-netscape-system-id)))
      document)))

(defn generate-rss091u
  "Generate an RSS 0.91 Userland JDOM2 Document from a Buran feed map."
  [feed]
  (generate-rss091-wire "rss_0.91U" "textInput" true false
                        (feed->generator-wire feed)))

(defn generate-rss091n
  "Generate an RSS 0.91 Netscape JDOM2 Document from a Buran feed map."
  [feed]
  (generate-rss091-wire "rss_0.91N" "textinput" false true
                        (feed->generator-wire feed)))

;; ---------------------------------------------------------------------------
;; RSS 0.92, 0.93, and 0.94 generators

(defn- populate-rss092-channel
  [channel ^Element e-channel]
  (populate-rss091-channel channel e-channel)
  (when-let [cloud (:cloud channel)]
    (.addContent e-channel (generate-cloud cloud)))
  e-channel)

(defn- populate-rss092-item-base
  [item ^Element e-item enclosures]
  (populate-rss091-item item e-item)
  (when-let [source (:source item)]
    (.addContent e-item (generate-source source)))
  (doseq [enclosure enclosures]
    (.addContent e-item (generate-enclosure enclosure)))
  (doseq [category (:categories item)]
    (.addContent e-item (generate-category category)))
  e-item)

(defn- populate-rss092-item
  [item ^Element e-item]
  (populate-rss092-item-base item e-item
                             (when (seq (:enclosures item))
                               [(first (:enclosures item))])))

(defn- populate-rss093-item
  [item ^Element e-item]
  (populate-rss092-item-base item e-item (:enclosures item))
  (when-let [pub-date (:pub-date item)]
    (.addContent e-item
                 (simple-element "pubDate"
                                 (date/format-rfc822 pub-date Locale/US)
                                 no-ns)))
  (when-let [expiration-date (:expiration-date item)]
    (.addContent e-item
                 (simple-element "expirationDate"
                                 (date/format-rfc822 expiration-date Locale/US)
                                 no-ns)))
  e-item)

(defn- populate-rss094-item
  [item ^Element e-item]
  (populate-rss093-item item e-item)
  (when-let [description (:description item)]
    (when-let [description-type (:type description)]
      (when-let [^Element e-description (.getChild e-item "description" no-ns)]
        (.setAttribute e-description "type" (str description-type)))))
  (doseq [^Element e-expiration (.getChildren e-item "expirationDate" no-ns)]
    (.removeContent e-item e-expiration))
  e-item)

(defn- check-rss092-channel-constraints
  [feed-type ^Element e-channel]
  (common/check-not-null-and-length feed-type e-channel "title" 0 -1 no-ns)
  (common/check-not-null-and-length feed-type e-channel "description" 0 -1 no-ns)
  (common/check-not-null-and-length feed-type e-channel "link" 0 -1 no-ns))

(defn- check-rss092-image-constraints
  [feed-type ^Element e-image]
  (common/check-not-null-and-length feed-type e-image "title" 0 -1 no-ns)
  (common/check-not-null-and-length feed-type e-image "url" 0 -1 no-ns))

(defn- check-rss092-text-input-constraints
  [feed-type ^Element e-text-input]
  (common/check-not-null-and-length feed-type e-text-input "title" 0 -1 no-ns)
  (common/check-not-null-and-length feed-type e-text-input "description" 0 -1 no-ns)
  (common/check-not-null-and-length feed-type e-text-input "name" 0 -1 no-ns)
  (common/check-not-null-and-length feed-type e-text-input "link" 0 -1 no-ns))

(defn- add-rss092-image
  [feed-type channel ^Element e-channel]
  (when-let [image (:image channel)]
    (let [e-image (Element. "image" no-ns)]
      (populate-rss091-image image e-image)
      (check-rss092-image-constraints feed-type e-image)
      (.addContent e-channel e-image))))

(defn- add-rss092-text-input
  [feed-type channel ^Element e-channel]
  (when-let [text-input (:text-input channel)]
    (let [e-text-input (Element. "textInput" no-ns)]
      (populate-rss091-text-input text-input e-text-input)
      (check-rss092-text-input-constraints feed-type e-text-input)
      (.addContent e-channel e-text-input))))

(defn- add-rss092-items
  [populate-item-fn channel ^Element e-channel]
  (doseq [item (:items channel)]
    (let [e-item (Element. "item" no-ns)]
      (populate-item-fn item e-item)
      (.addContent e-channel e-item))))

(defn- add-rss092-channel
  [feed-type populate-item-fn channel ^Element root]
  (let [e-channel (Element. "channel" no-ns)]
    (populate-rss092-channel channel e-channel)
    (check-rss092-channel-constraints feed-type e-channel)
    (.addContent root e-channel)
    (add-rss092-image feed-type channel e-channel)
    (add-rss092-text-input feed-type channel e-channel)
    (add-rss092-items populate-item-fn channel e-channel)
    e-channel))

(defn- ^Element create-rss09x-root
  [version]
  (let [root (Element. "rss" no-ns)]
    (.setAttribute root "version" version)
    (.addNamespaceDeclaration root content-gen-ns)
    (common/generate-module-namespace-defs root [])
    root))

(defn- generate-rss09x-wire
  [feed-type version populate-item-fn wire]
  (let [root (create-rss09x-root version)]
    (add-rss092-channel feed-type populate-item-fn wire root)
    (common/purge-unused-namespace-declarations root)
    (Document. root)))

(defn generate-rss092
  "Generate an RSS 0.92 JDOM2 Document from a Buran feed map."
  [feed]
  (generate-rss09x-wire "rss_0.92" "0.92" populate-rss092-item
                        (feed->generator-wire feed)))

(defn generate-rss093
  "Generate an RSS 0.93 JDOM2 Document from a Buran feed map."
  [feed]
  (generate-rss09x-wire "rss_0.93" "0.93" populate-rss093-item
                        (feed->generator-wire feed)))

(defn generate-rss094
  "Generate an RSS 0.94 JDOM2 Document from a Buran feed map."
  [feed]
  (generate-rss09x-wire "rss_0.94" "0.94" populate-rss094-item
                        (feed->generator-wire feed)))

;; ---------------------------------------------------------------------------
;; RSS 1.0 generator

(defn- populate-rss10-channel
  [channel ^Element e-channel]
  (add-literal-element-in e-channel "title" (:title channel) rss10-ns)
  (add-literal-element-in e-channel "link" (:link channel) rss10-ns)
  (add-literal-element-in e-channel "description" (:description channel) rss10-ns)
  (when-let [channel-uri (:uri channel)]
    (.setAttribute e-channel "about" (str channel-uri) rdf-gen-ns))
  (when (seq (:items channel))
    (let [e-items (Element. "items" rss10-ns)
          e-seq   (Element. "Seq" rdf-gen-ns)]
      (doseq [item (:items channel)]
        (let [e-li (Element. "li" rdf-gen-ns)]
          (when-let [uri (:uri item)]
            (.setAttribute e-li "resource" (str uri) rdf-gen-ns))
          (.addContent e-seq e-li)))
      (.addContent e-items e-seq)
      (.addContent e-channel e-items)))
  e-channel)

(defn- populate-rss10-item
  [item ^Element e-item]
  (add-literal-element-in e-item "title" (:title item) rss10-ns)
  (add-literal-element-in e-item "link" (:link item) rss10-ns)
  (common/generate-foreign-markup e-item (:foreign-markup item))
  (when-let [about (or (:uri item) (:link item))]
    (.setAttribute e-item "about" (str about) rdf-gen-ns))
  (when-let [description (:description item)]
    (.addContent e-item
                 (simple-element "description" (:value description) rss10-ns)))
  (let [content         (:content item)
        content-module? (some #(= content-uri (:uri %)) (:modules item))]
    (when (and content (not content-module?))
      (let [e-content (Element. "encoded" content-gen-ns)]
        (when (some? (:value content))
          (.addContent e-content (str (:value content))))
        (.addContent e-item e-content))))
  e-item)

(defn- check-rss10-channel-constraints
  [^Element e-channel]
  (common/check-not-null-and-length "rss_1.0" e-channel "title" 0 -1 rss10-ns)
  (common/check-not-null-and-length "rss_1.0" e-channel "description" 0 -1 rss10-ns)
  (common/check-not-null-and-length "rss_1.0" e-channel "link" 0 -1 rss10-ns))

(defn- check-rss10-image-constraints
  [^Element e-image]
  (common/check-not-null-and-length "rss_1.0" e-image "title" 0 -1 rss10-ns)
  (common/check-not-null-and-length "rss_1.0" e-image "url" 0 -1 rss10-ns)
  (common/check-not-null-and-length "rss_1.0" e-image "link" 0 -1 rss10-ns))

(defn- check-rss10-text-input-constraints
  [^Element e-text-input]
  (common/check-not-null-and-length "rss_1.0" e-text-input "title" 0 -1 rss10-ns)
  (common/check-not-null-and-length "rss_1.0" e-text-input "description" 0 -1 rss10-ns)
  (common/check-not-null-and-length "rss_1.0" e-text-input "name" 0 -1 rss10-ns)
  (common/check-not-null-and-length "rss_1.0" e-text-input "link" 0 -1 rss10-ns))

(defn- check-rss10-item-constraints
  [^Element e-item]
  (common/check-not-null-and-length "rss_1.0" e-item "title" 0 -1 rss10-ns)
  (common/check-not-null-and-length "rss_1.0" e-item "link" 0 -1 rss10-ns))

(defn- add-rss10-channel
  [channel ^Element root]
  (let [e-channel (Element. "channel" rss10-ns)]
    (populate-rss10-channel channel e-channel)
    (check-rss10-channel-constraints e-channel)
    (.addContent root e-channel)
    (common/generate-feed-modules (:modules channel) e-channel)
    e-channel))

(defn- populate-rss10-image
  [image ^Element e-image]
  (add-literal-element-in e-image "title" (:title image) rss10-ns)
  (add-literal-element-in e-image "url" (:url image) rss10-ns)
  (add-literal-element-in e-image "link" (:link image) rss10-ns)
  e-image)

(defn- populate-rss10-text-input
  [text-input ^Element e-text-input]
  (add-literal-element-in e-text-input "title" (:title text-input) rss10-ns)
  (add-literal-element-in e-text-input "description" (:description text-input) rss10-ns)
  (add-literal-element-in e-text-input "name" (:name text-input) rss10-ns)
  (add-literal-element-in e-text-input "link" (:link text-input) rss10-ns)
  e-text-input)

(defn- add-rss10-image
  [channel ^Element root]
  (when-let [image (:image channel)]
    (let [e-image (Element. "image" rss10-ns)]
      (populate-rss10-image image e-image)
      (check-rss10-image-constraints e-image)
      (.addContent root e-image))))

(defn- add-rss10-text-input
  [channel ^Element root]
  (when-let [text-input (:text-input channel)]
    (let [e-text-input (Element. "textInput" rss10-ns)]
      (populate-rss10-text-input text-input e-text-input)
      (check-rss10-text-input-constraints e-text-input)
      (.addContent root e-text-input))))

(defn- add-rss10-item
  [item ^Element root]
  (let [e-item (Element. "item" rss10-ns)]
    (populate-rss10-item item e-item)
    (check-rss10-item-constraints e-item)
    (common/generate-item-modules (:modules item) e-item)
    (.addContent root e-item)))

(defn- add-rss10-items
  [channel ^Element root]
  (doseq [item (:items channel)]
    (add-rss10-item item root)))

(defn- ^Element create-rss10-root
  []
  (let [root (Element. "RDF" rdf-gen-ns)]
    (.addNamespaceDeclaration root rss10-ns)
    (.addNamespaceDeclaration root rdf-gen-ns)
    (.addNamespaceDeclaration root content-gen-ns)
    (common/generate-module-namespace-defs root [common/dc-uri common/sy-uri])
    root))

(defn- generate-rss10-wire
  [wire]
  (let [root (create-rss10-root)]
    (add-rss10-channel wire root)
    (add-rss10-image wire root)
    (add-rss10-text-input wire root)
    (add-rss10-items wire root)
    (common/generate-foreign-markup root (:foreign-markup wire))
    (common/purge-unused-namespace-declarations root)
    (Document. root)))

(defn generate-rss10
  "Generate an RSS 1.0 JDOM2 Document from a Buran feed map."
  [feed]
  (generate-rss10-wire (feed->generator-wire feed)))
