(ns buran.format.atom
  "Native Atom 0.3 parser and generator ported from ROME 2.2.0."
  (:require [buran.date :as date]
            [buran.format.common :as common]
            [clojure.string :as str])
  (:import [java.io StringReader]
           [java.nio.charset StandardCharsets]
           [java.util Base64 Locale]
           [org.jdom2 Content Document Element Namespace ProcessingInstruction]
           [org.jdom2.input SAXBuilder]
           [org.jdom2.output XMLOutputter]))

(def ^:private atom03-uri "http://purl.org/atom/ns#")
(def ^:private atom03-ns (Namespace/getNamespace atom03-uri))
(def ^:private no-ns Namespace/NO_NAMESPACE)
(def ^:private content-modes #{"xml" "base64" "escaped"})
(def ^:private feed-module-uris [common/sy-uri common/dc-uri])
(def ^:private item-module-uris [common/dc-uri])

;; ---------------------------------------------------------------------------
;; Shared Atom 0.3 wire helpers

(defn- attr-value
  [^Element element ^String name]
  (if-let [attribute (.getAttribute element name)]
    (.getValue attribute)
    (when-let [attribute (.getAttribute element name atom03-ns)]
      (.getValue attribute))))

(defn- valid-content-mode
  [mode]
  (when (or (nil? mode) (not (contains? content-modes mode)))
    (throw (IllegalArgumentException.
            (str "Invalid mode [" (if (nil? mode) "null" mode) "]"))))
  (str/lower-case mode))

(defn- base64-encode
  [^String value]
  (when (nil? value)
    (throw (IllegalArgumentException. "Cannot encode null")))
  (String. (.encode (Base64/getEncoder) (.getBytes value))))

(defn- base64-decode
  [^String value]
  (when (nil? value)
    (throw (IllegalArgumentException. "Cannot decode null")))
  (let [encoded        (String. (.getBytes value) StandardCharsets/ISO_8859_1)
        without-padding (.replace encoded "=" "")
        decoded-bytes  (.decode (Base64/getMimeDecoder) without-padding)]
    (String. decoded-bytes)))

(defn- style-sheet
  [^Document document]
  (loop [contents (seq (.getContent document))]
    (when-let [^Content content (first contents)]
      (if (instance? ProcessingInstruction content)
        (let [^ProcessingInstruction pi content]
          (if (= "text/xsl" (.getPseudoAttributeValue pi "type"))
            (.getPseudoAttributeValue pi "href")
            (recur (next contents))))
        (recur (next contents))))))

;; ---------------------------------------------------------------------------
;; JDOM2 -> Atom 0.3 wire

(defn- parse-content
  [^Element element]
  (let [type       (or (attr-value element "type") "text/plain")
        mode       (or (attr-value element "mode") "xml")
        value      (cond
                     (= "escaped" mode) (.getText element)

                     (= "base64" mode) (base64-decode (.getText element))

                     (= "xml" mode)
                     (let [contents (.getContent element)]
                       (doseq [^Content content contents]
                         (when (instance? Element content)
                           (let [^Element child content]
                             (when (= atom03-ns (.getNamespace child))
                               (.setNamespace child no-ns)))))
                       (let [outputter (XMLOutputter.)]
                         (.outputString outputter contents)))

                     :else nil)
        valid-mode (valid-content-mode mode)]
    {:type type :mode valid-mode :value value}))

(defn- parse-link
  [^Element element]
  (let [link {:href nil :rel "alternate" :type nil :hreflang nil
              :title nil :length 0}
        link (if-let [rel (attr-value element "rel")]
               (assoc link :rel rel)
               link)
        link (if-let [type (attr-value element "type")]
               (assoc link :type type)
               link)
        link (if-let [href (attr-value element "href")]
               (assoc link :href href)
               link)]
    link))

(defn- parse-links
  [elements alternate?]
  (vec
   (keep
    (fn [^Element element]
      (let [rel (attr-value element "rel")]
        (when (if alternate?
                (= "alternate" rel)
                (not= "alternate" rel))
          (parse-link element))))
    elements)))

(defn- parse-person
  [^Element element]
  (let [person {:name nil :email nil :uri nil}
        person (if-let [name (.getChild element "name" atom03-ns)]
                 (assoc person :name (.getText name))
                 person)
        person (if-let [url (.getChild element "url" atom03-ns)]
                 (assoc person :uri (.getText url))
                 person)
        person (if-let [email (.getChild element "email" atom03-ns)]
                 (assoc person :email (.getText email))
                 person)]
    person))

(defn- parse-generator
  [^Element element]
  (let [generator {:url nil :version nil :value (.getText element)}
        generator (if-let [url (attr-value element "url")]
                    (assoc generator :url url)
                    generator)
        generator (if-let [version (attr-value element "version")]
                    (assoc generator :version version)
                    generator)]
    generator))

(declare parse-entry-wire entry-wire->synd)

(defn- parse-feed-wire
  [^Element root ^Locale locale]
  (let [document       (.getDocument root)
        style          (style-sheet document)
        title          (.getChild root "title" atom03-ns)
        link-elements  (.getChildren root "link" atom03-ns)
        alternate      (parse-links link-elements true)
        other          (parse-links link-elements false)
        author         (.getChild root "author" atom03-ns)
        contributors   (.getChildren root "contributor" atom03-ns)
        tagline        (.getChild root "tagline" atom03-ns)
        id             (.getChild root "id" atom03-ns)
        generator      (.getChild root "generator" atom03-ns)
        copyright      (.getChild root "copyright" atom03-ns)
        info           (.getChild root "info" atom03-ns)
        modified       (.getChild root "modified" atom03-ns)
        modules        (common/parse-modules root feed-module-uris locale)
        entry-elements (.getChildren root "entry" atom03-ns)
        entries        (mapv #(parse-entry-wire % locale) entry-elements)
        foreign        (common/extract-foreign-markup root atom03-ns modules)]
    {:feed-type       "atom_0.3"
     :encoding        nil
     :style-sheet     style
     :title           (when title (parse-content title))
     :alternate-links alternate
     :other-links     other
     :authors         (if author [(parse-person author)] [])
     :contributors    (mapv parse-person contributors)
     :tagline         (when tagline (parse-content tagline))
     :id              (when id (.getText id))
     :generator       (when generator (parse-generator generator))
     :copyright       (when copyright (.getText copyright))
     :info            (when info (parse-content info))
     :modified        (when modified
                        (date/parse-date (.getText modified) locale))
     :modules         modules
     :entries         entries
     :foreign-markup  foreign}))

(defn- parse-entry-wire
  [^Element element ^Locale locale]
  (let [title          (.getChild element "title" atom03-ns)
        link-elements  (.getChildren element "link" atom03-ns)
        alternate      (parse-links link-elements true)
        other          (parse-links link-elements false)
        author         (.getChild element "author" atom03-ns)
        contributors   (.getChildren element "contributor" atom03-ns)
        id             (.getChild element "id" atom03-ns)
        modified       (.getChild element "modified" atom03-ns)
        issued         (.getChild element "issued" atom03-ns)
        created        (.getChild element "created" atom03-ns)
        summary        (.getChild element "summary" atom03-ns)
        contents       (.getChildren element "content" atom03-ns)
        modules        (common/parse-modules element item-module-uris locale)
        foreign        (common/extract-foreign-markup element atom03-ns modules)]
    {:title           (when title (parse-content title))
     :alternate-links alternate
     :other-links     other
     :authors         (if author [(parse-person author)] [])
     :contributors    (mapv parse-person contributors)
     :id              (when id (.getText id))
     :modified        (when modified
                        (date/parse-date (.getText modified) locale))
     :issued          (when issued
                        (date/parse-date (.getText issued) locale))
     :created         (when created
                        (date/parse-date (.getText created) locale))
     :summary         (when summary (parse-content summary))
     :contents        (mapv parse-content contents)
     :modules         modules
     :foreign-markup  foreign}))

;; ---------------------------------------------------------------------------
;; Atom 0.3 wire -> Synd model

(defn- update-dc-module
  [object f]
  (let [modules (vec (or (:modules object) []))
        index   (first (keep-indexed (fn [i module]
                                       (when (= common/dc-uri (:uri module)) i))
                                     modules))
        modules (if (some? index)
                  (assoc modules index (f (nth modules index)))
                  (conj modules (f (common/new-dc-module))))]
    (assoc object :modules modules)))

(defn- set-dc-values
  [object k values]
  (update-dc-module object #(assoc % k (vec values))))

(defn- set-dc-single
  [object k value]
  (set-dc-values object k [value]))

(defn- dc-first-value
  [object k]
  (first (get (common/get-dc-module object) k)))

(defn- wire-content->synd
  [content]
  (when content
    (let [value (:value content)
          title-content (-> (common/new-synd-content)
                            (assoc :type nil :mode nil :value value))]
      title-content)))

(defn- wire-content->synd-content
  [content]
  (when content
    (assoc (common/new-synd-content)
           :type (:type content)
           :mode (:mode content)
           :value (:value content))))

(defn- wire-link->synd
  [link]
  (assoc (common/new-synd-link)
         :rel (:rel link)
         :type (:type link)
         :href (:href link)
         :title (:title link)
         :hreflang nil
         :length 0))

(defn- wire-person->synd
  [person]
  (assoc (common/new-synd-person)
         :name (:name person)
         :email (:email person)
         :uri (:uri person)))

(defn- wire-links->synd
  [links]
  (vec
   (keep (fn [link]
           (when (not= "enclosure" (:rel link))
             (wire-link->synd link)))
         links)))

(defn- feed-wire->synd
  [wire]
  (let [alternate-links (:alternate-links wire)
        other-links     (:other-links wire)
        all-links       (concat alternate-links other-links)
        links           (wire-links->synd all-links)
        link            (when (seq alternate-links)
                          (:href (first alternate-links)))
        title           (:title wire)
        tagline         (:tagline wire)
        title-value     (when title (:value title))
        tagline-value   (when tagline (:value tagline))
        modules         (vec (or (common/clone-modules (:modules wire)) []))
        entries         (mapv entry-wire->synd (:entries wire))
        authors         (mapv wire-person->synd (:authors wire))
        foreign         (:foreign-markup wire)
        synd-feed       (-> (common/new-synd-feed)
                            (assoc :feed-type "atom_0.3"
                                   :encoding (:encoding wire)
                                   :style-sheet (:style-sheet wire)
                                   :modules modules
                                   :foreign-markup (if (seq foreign) (vec foreign) [])
                                   :entries entries
                                   :links links
                                   :authors authors
                                   :contributors []
                                   :categories []
                                   :title (wire-content->synd title)
                                   :description (when tagline
                                                  (wire-content->synd tagline))
                                   :link link
                                   :uri (:id wire)
                                   :image nil
                                   :icon nil
                                   :published-date nil
                                   :copyright nil
                                   :language nil
                                   :author nil
                                   :docs nil
                                   :managing-editor nil
                                   :web-master nil
                                   :generator nil))
        synd-feed       (if (some? (:copyright wire))
                          (set-dc-single synd-feed :rights (:copyright wire))
                          synd-feed)
        synd-feed       (if (some? (:modified wire))
                          (set-dc-single synd-feed :dates (:modified wire))
                          synd-feed)]
    (assoc synd-feed
           :title-value title-value
           :description-value tagline-value)))

(defn- entry-wire->synd
  [wire]
  (let [alternate-links (:alternate-links wire)
        other-links     (:other-links wire)
        link            (when (= 1 (count alternate-links))
                          (:href (first alternate-links)))
        enclosures      (vec
                         (keep (fn [link]
                                 (when (= "enclosure" (:rel link))
                                   (assoc (common/new-synd-enclosure)
                                          :url (:href link)
                                          :type (:type link)
                                          :length (:length link))))
                               other-links))
        links           (wire-links->synd
                         (concat alternate-links other-links))
        title           (:title wire)
        title-value     (when title (:value title))
        summary         (:summary wire)
        contents        (:contents wire)
        authors         (mapv wire-person->synd (:authors wire))
        foreign         (:foreign-markup wire)
        id              (:id wire)
        uri             (if (some? id) id link)
        synd-entry      (-> (common/new-synd-entry)
                            (assoc :uri uri
                                   :title (wire-content->synd title)
                                   :description (when summary
                                                  (assoc (common/new-synd-content)
                                                         :type (:type summary)
                                                         :mode nil
                                                         :value (:value summary)))
                                   :link link
                                   :comments nil
                                   :published-date nil
                                   :updated-date nil
                                   :author nil
                                   :source nil
                                   :contents (mapv wire-content->synd-content contents)
                                   :categories []
                                   :links links
                                   :authors authors
                                   :contributors []
                                   :enclosures enclosures
                                   :modules (vec (or (common/clone-modules (:modules wire)) []))
                                   :foreign-markup (if (seq foreign) (vec foreign) [])))
        date            (or (:modified wire)
                            (:issued wire)
                            (:created wire))
        synd-entry      (if (some? date)
                          (set-dc-single synd-entry :dates date)
                          synd-entry)]
    (assoc synd-entry :title-value title-value)))

;; ---------------------------------------------------------------------------
;; Synd model -> Atom 0.3 wire

(defn- synd-content->atom-title
  [content]
  (when content
    (let [mode (:mode content)]
      (when (some? mode)
        (valid-content-mode mode))
      {:type (:type content)
       :mode (when (some? mode) (valid-content-mode mode))
       :value (:value content)})))

(defn- synd-person->wire
  [person]
  {:name (:name person) :email (:email person) :uri (:uri person)})

(defn- synd-link->atom-link
  [synd-link]
  (assoc (common/new-synd-link)
         :rel (:rel synd-link)
         :type (:type synd-link)
         :href (:href synd-link)
         :title (:title synd-link)
         :length (:length synd-link)))

(defn- alternate-link?
  [link]
  (or (str/blank? (:rel link))
      (= "alternate" (:rel link))))

(defn- synd-description->atom-content
  [description]
  (when description
    (let [value (if (map? description) (:value description) description)]
      (when (some? value)
        {:type nil :mode nil :value value}))))

(defn- synd-entry-get-author
  [entry]
  (let [authors (:authors entry)
        author  (if (seq authors)
                  (:name (first authors))
                  (dc-first-value entry :creators))]
    (or author "")))

(declare synd-entry->atom-wire)

(defn- synd-feed->atom-wire
  [synd]
  (let [synd-links      (:links synd)
        atom-links      (mapv synd-link->atom-link synd-links)
        alternate-links (vec (filter alternate-link? atom-links))
        other-links     (vec (remove alternate-link? atom-links))
        alternate-links (if (and (empty? alternate-links)
                                 (some? (:link synd)))
                          (conj alternate-links
                                (assoc (common/new-synd-link)
                                       :rel "alternate"
                                       :href (:link synd)))
                          alternate-links)
        authors         (:authors synd)
        entries         (mapv synd-entry->atom-wire (:entries synd))
        copyright       (dc-first-value synd :rights)
        modified        (dc-first-value synd :dates)]
    {:encoding        (:encoding synd)
     :style-sheet     (:style-sheet synd)
     :title           (synd-content->atom-title (:title synd))
     :alternate-links alternate-links
     :other-links     other-links
     :authors         (if (seq authors)
                        (mapv synd-person->wire authors)
                        [])
     :contributors    []
     :tagline         (synd-description->atom-content (:description synd))
     :id              (:uri synd)
     :generator       nil
     :copyright       (when (some? copyright) copyright)
     :info            nil
     :modified        (when (some? modified) modified)
     :modules         (common/clone-modules (:modules synd))
     :entries         entries
     :foreign-markup  []}))

(defn- synd-entry->atom-wire
  [entry]
  (let [synd-links      (:links entry)
        atom-links      (mapv synd-link->atom-link synd-links)
        alternate-links (vec (filter alternate-link? atom-links))
        other-links     (vec (remove alternate-link? atom-links))
        alternate-links (if (and (empty? alternate-links)
                                 (some? (:link entry)))
                          (conj alternate-links
                                (assoc (common/new-synd-link)
                                       :rel "alternate"
                                       :href (:link entry)))
                          alternate-links)
        enclosures      (:enclosures entry)
        other-links     (into other-links
                              (map (fn [enclosure]
                                     (assoc (common/new-synd-link)
                                            :rel "enclosure"
                                            :type (:type enclosure)
                                            :href (:url enclosure)
                                            :length (:length enclosure)))
                                   enclosures))
        summary         (:description entry)
        contents        (:contents entry)
        authors         (:authors entry)
        author          (synd-entry-get-author entry)
        wire-authors    (if (seq authors)
                          (mapv synd-person->wire authors)
                          [(assoc (common/new-synd-person) :name author)])
        date            (dc-first-value entry :dates)]
    {:title           (synd-content->atom-title (:title entry))
     :alternate-links alternate-links
     :other-links     other-links
     :authors         wire-authors
     :contributors    []
     :id              (:uri entry)
     :modified        (when (some? date) date)
     :issued          (when (some? date) date)
     :created         nil
     :summary         (when (some? summary)
                        {:type (:type summary)
                         :mode "escaped"
                         :value (:value summary)})
     :contents        (mapv (fn [content]
                              (let [mode (:mode content)]
                                (valid-content-mode mode)
                                {:type (:type content)
                                 :mode (valid-content-mode mode)
                                 :value (:value content)}))
                            contents)
     :modules         (common/clone-modules (:modules entry))
     :foreign-markup  []}))

;; ---------------------------------------------------------------------------
;; Atom 0.3 wire -> JDOM2

(defn- fill-content-element
  [^Element element content]
  (when-let [type (:type content)]
    (.setAttribute element "type" (str type)))
  (when-let [mode (:mode content)]
    (.setAttribute element "mode" (str mode)))
  (when (some? (:value content))
    (let [value (:value content)
          mode  (:mode content)]
      (cond
        (or (nil? mode) (= "escaped" mode))
        (.addContent element ^String (str value))

        (= "base64" mode)
        (.addContent element ^String (base64-encode (str value)))

        (= "xml" mode)
        (let [tmp-doc-string (str "<tmpdoc>" value "</tmpdoc>")
              tmp-doc       (try
                              (.build (SAXBuilder.)
                                      (StringReader. tmp-doc-string))
                              (catch Exception exception
                                (throw (Exception. "Invalid XML" exception))))
              children      (.removeContent (.getRootElement tmp-doc))]
          (doseq [^Content child children]
            (.addContent element child)))))))

(defn- fill-person-element
  [^Element element person]
  (when-let [name (:name person)]
    (.addContent element ^Element
                 (common/generate-simple-element atom03-ns "name" name)))
  (when-let [uri (:uri person)]
    (.addContent element ^Element
                 (common/generate-simple-element atom03-ns "url" uri)))
  (when-let [email (:email person)]
    (.addContent element ^Element
                 (common/generate-simple-element atom03-ns "email" email)))
  element)

(defn- generate-link-element
  [link]
  (let [element (Element. "link" atom03-ns)]
    (when-let [rel (:rel link)]
      (.setAttribute element "rel" (str rel)))
    (when-let [type (:type link)]
      (.setAttribute element "type" (str type)))
    (when-let [href (:href link)]
      (.setAttribute element "href" (str href)))
    element))

(defn- generate-date-element
  [^Element parent element-name date]
  (let [element (Element. ^String element-name atom03-ns)]
    (.addContent element ^String (date/format-w3c-date-time date Locale/US))
    (.addContent parent element)
    element))

(defn- generate-generator-element
  [generator]
  (let [element (Element. "generator" atom03-ns)]
    (when-let [url (:url generator)]
      (.setAttribute element "url" (str url)))
    (when-let [version (:version generator)]
      (.setAttribute element "version" (str version)))
    (when (some? (:value generator))
      (.addContent element ^String (str (:value generator))))
    element))

(defn- populate-feed-header
  [^Element root wire]
  (when-let [title (:title wire)]
    (let [element (Element. "title" atom03-ns)]
      (fill-content-element element title)
      (.addContent root element)))
  (doseq [link (:alternate-links wire)]
    (.addContent root ^Element (generate-link-element link)))
  (doseq [link (:other-links wire)]
    (.addContent root ^Element (generate-link-element link)))
  (when-let [author (first (:authors wire))]
    (let [element (Element. "author" atom03-ns)]
      (fill-person-element element author)
      (.addContent root element)))
  (doseq [contributor (:contributors wire)]
    (let [element (Element. "contributor" atom03-ns)]
      (fill-person-element element contributor)
      (.addContent root element)))
  (when-let [tagline (:tagline wire)]
    (let [element (Element. "tagline" atom03-ns)]
      (fill-content-element element tagline)
      (.addContent root element)))
  (when-let [id (:id wire)]
    (.addContent root ^Element
                 (common/generate-simple-element atom03-ns "id" id)))
  (when-let [generator (:generator wire)]
    (.addContent root ^Element (generate-generator-element generator)))
  (when-let [copyright (:copyright wire)]
    (.addContent root ^Element
                 (common/generate-simple-element atom03-ns "copyright" copyright)))
  (when-let [info (:info wire)]
    (let [element (Element. "info" atom03-ns)]
      (fill-content-element element info)
      (.addContent root element)))
  (when-let [modified (:modified wire)]
    (generate-date-element root "modified" modified))
  root)

(defn- populate-entry
  [^Element entry wire]
  (when-let [title (:title wire)]
    (let [element (Element. "title" atom03-ns)]
      (fill-content-element element title)
      (.addContent entry element)))
  (doseq [link (:alternate-links wire)]
    (.addContent entry ^Element (generate-link-element link)))
  (doseq [link (:other-links wire)]
    (.addContent entry ^Element (generate-link-element link)))
  (when-let [author (first (:authors wire))]
    (let [element (Element. "author" atom03-ns)]
      (fill-person-element element author)
      (.addContent entry element)))
  (doseq [contributor (:contributors wire)]
    (let [element (Element. "contributor" atom03-ns)]
      (fill-person-element element contributor)
      (.addContent entry element)))
  (when-let [id (:id wire)]
    (.addContent entry ^Element
                 (common/generate-simple-element atom03-ns "id" id)))
  (when-let [modified (:modified wire)]
    (generate-date-element entry "modified" modified))
  (when-let [issued (:issued wire)]
    (generate-date-element entry "issued" issued))
  (when-let [created (:created wire)]
    (generate-date-element entry "created" created))
  (when-let [summary (:summary wire)]
    (let [element (Element. "summary" atom03-ns)]
      (fill-content-element element summary)
      (.addContent entry element)))
  (doseq [content (:contents wire)]
    (let [element (Element. "content" atom03-ns)]
      (fill-content-element element content)
      (.addContent entry element)))
  (common/generate-foreign-markup entry (:foreign-markup wire))
  entry)

(defn- generate-atom-wire
  [wire]
  (let [root (Element. "feed" atom03-ns)]
    (.addNamespaceDeclaration root atom03-ns)
    (.setAttribute root "version" "0.3")
    (common/generate-module-namespace-defs root feed-module-uris)
    (populate-feed-header root wire)
    (common/generate-modules (:modules wire) root feed-module-uris)
    (common/generate-foreign-markup root (:foreign-markup wire))
    (doseq [entry-wire (:entries wire)]
      (let [entry (Element. "entry" atom03-ns)]
        (populate-entry entry entry-wire)
        (common/generate-modules (:modules entry-wire) entry item-module-uris)
        (.addContent root entry)))
    (common/purge-unused-namespace-declarations root)
    (Document. root)))

;; ---------------------------------------------------------------------------
;; Public parser and generator

(defn parse-atom03
  "Parse an Atom 0.3 JDOM2 Document into a Buran feed map."
  [^Document document ^Locale locale]
  (let [root (parse-feed-wire (.getRootElement document) (or locale Locale/US))
        synd (feed-wire->synd root)]
    (common/synd->buran synd)))

(defn generate-atom03
  "Generate an Atom 0.3 JDOM2 Document from a Buran feed map."
  [feed]
  (generate-atom-wire (synd-feed->atom-wire (common/buran->synd feed))))
