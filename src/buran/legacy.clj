(ns buran.legacy
  "Temporary ROME-backed model conversion used by buran.core until the native switch; remove at task buran-wh5.8."
  (:require [clojure.string :as str])
  (:import
   [com.rometools.rome.feed.synd
    SyndFeed SyndFeedImpl
    SyndEntry SyndEntryImpl
    SyndImage SyndImageImpl
    SyndCategory SyndCategoryImpl
    SyndPerson SyndPersonImpl
    SyndLink SyndLinkImpl
    SyndContent SyndContentImpl
    SyndEnclosure SyndEnclosureImpl]
   [org.jdom2 Attribute Comment Element Namespace Text]))

;; rome->clj transformers

(defn enclosure->clj [^SyndEnclosure o]
  {:url    (.getUrl o)
   :type   (.getType o)
   :length (.getLength o)})

(defn content->clj [^SyndContent o]
  {:mode  (.getMode o)
   :type  (.getType o)
   :value (.getValue o)})

(defn link->clj [^SyndLink o]
  {:hreflang (.getHreflang o)
   :title    (.getTitle o)
   :href     (.getHref o)
   :type     (.getType o)
   :rel      (.getRel o)
   :length   (.getLength o)})

(defn person->clj [^SyndPerson o]
  {:name  (.getName o)
   :email (.getEmail o)
   :uri   (.getUri o)})

(defn category->clj [^SyndCategory o]
  {:name         (.getName o)
   :taxonomy-uri (.getTaxonomyUri o)})

(defn image->clj [^SyndImage o]
  {:title       (.getTitle o)
   :url         (.getUrl o)
   :width       (.getWidth o)
   :description (.getDescription o)
   :height      (.getHeight o)
   :link        (.getLink o)})

(def ^:private xml-namespace-uri
  "http://www.w3.org/XML/1998/namespace")

(defn- invalid-hiccup
  [message data]
  (throw (ex-info message (assoc data :type ::invalid-hiccup))))

(defn- qualified-keyword
  [^Namespace ns local-name]
  (let [prefix (.getPrefix ns)]
    (if (empty? prefix)
      (keyword local-name)
      (keyword prefix local-name))))

(defn- namespace-declaration-key
  [prefix]
  (if (empty? prefix)
    :xmlns
    (keyword "xmlns" prefix)))

(defn- needed-namespace-declaration
  [scope ^Namespace ns]
  (let [prefix (.getPrefix ns)
        uri    (.getURI ns)]
    (cond
      (and (seq uri) (not= uri (get scope prefix)))
      [prefix uri]

      (and (empty? uri) (empty? prefix) (seq (get scope prefix)))
      [prefix ""]

      :else nil)))

(defn- jdom2->hiccup
  "Convert JDOM2 Element to Hiccup format."
  [^Element elem scope]
  (let [elem-ns    (.getNamespace elem)
        attr-list  (.getAttributes elem)
        namespaces (concat [elem-ns]
                           (.getAdditionalNamespaces elem)
                           (map (fn [^Attribute a] (.getNamespace a)) attr-list))
        [scope declarations]
        (reduce
         (fn [[scope declarations] ^Namespace ns]
           (if-let [[prefix uri] (needed-namespace-declaration scope ns)]
             [(assoc scope prefix uri)
              (assoc declarations (namespace-declaration-key prefix) uri)]
             [scope declarations]))
         [scope {}]
         namespaces)
        attrs      (merge
                    (into {}
                          (map (fn [^Attribute a]
                                 [(qualified-keyword (.getNamespace a) (.getName a))
                                  (.getValue a)])
                               attr-list))
                    declarations)
        children   (keep (fn [content]
                           (cond
                             (instance? Element content) (jdom2->hiccup content scope)
                             (instance? Text content)    (let [text (.getText ^Text content)]
                                                           (when (seq text) text))
                             (instance? Comment content) [:!-- (.getText ^Comment content)]
                             :else nil))
                         (.getContent elem))
        tag        (qualified-keyword elem-ns (.getName elem))]
    (into [tag attrs] children)))

(defn- foreign-markup->hiccup
  "Convert JDOM2 foreign-markup to a vector of Hiccup forms."
  [nodes]
  (when-let [items (seq nodes)]
    (mapv #(jdom2->hiccup % {"xml" xml-namespace-uri}) items)))

(defn entry->clj [^SyndEntry o]
  {:updated-date   (.getUpdatedDate o)
   :title          (.getTitle o)
   :foreign-markup (foreign-markup->hiccup (.getForeignMarkup o))
   :categories     (map category->clj (.getCategories o))
   :comments       (.getComments o)
   :contributors   (map person->clj (.getContributors o))
   :contents       (map content->clj (.getContents o))
   :published-date (.getPublishedDate o)
   :uri            (.getUri o)
   :links          (map link->clj (.getLinks o))
   :author         (.getAuthor o)
   :description    (when-let [v (.getDescription o)] (content->clj v))
   :authors        (map person->clj (.getAuthors o))
   :link           (.getLink o)
   :enclosures     (map enclosure->clj (.getEnclosures o))})

(defn- alternate-link? [{:keys [rel]}]
  (or (str/blank? rel)
      (= "alternate" rel)))

(defn- legacy-atom-link [links]
  (some->> links
           (filter alternate-link?)
           first
           :href))

(defn feed->clj [^SyndFeed o]
  (let [links       (map link->clj (.getLinks o))
        feed-type   (.getFeedType o)
        legacy-link (if (= "atom_1.0" feed-type)
                      (legacy-atom-link links)
                      (.getLink o))]
    {:info           {:feed-type       feed-type
                      :web-master      (.getWebMaster o)
                      :encoding        (.getEncoding o)
                      :title           (.getTitle o)
                      :categories      (map category->clj (.getCategories o))
                      :generator       (.getGenerator o)
                      :contributors    (map person->clj (.getContributors o))
                      :published-date  (.getPublishedDate o)
                      :copyright       (.getCopyright o)
                      :image           (when-let [v (.getImage o)] (image->clj v))
                      :uri             (.getUri o)
                      :links           links
                      :author          (.getAuthor o)
                      :description     (not-empty (.getDescription o))
                      :docs            (.getDocs o)
                      :style-sheet     (.getStyleSheet o)
                      :authors         (map person->clj (.getAuthors o))
                      :language        (.getLanguage o)
                      :icon            (when-let [v (.getIcon o)] (image->clj v))
                      :link            legacy-link
                      :managing-editor (.getManagingEditor o)}
     :entries        (map entry->clj (.getEntries o))
     :foreign-markup (foreign-markup->hiccup (.getForeignMarkup o))}))

;; clj->rome transformers

(defn ^SyndEnclosure clj->enclosure [m]
  (doto
   (SyndEnclosureImpl.)
    (.setUrl            (:url m))
    (.setType           (:type m))
    (.setLength         (:length m))))

(defn ^SyndContent clj->content [m]
  (doto
   (SyndContentImpl.)
    (.setMode           (:mode m))
    (.setType           (:type m))
    (.setValue          (:value m))))

(defn ^SyndLink clj->link [m]
  (doto
   (SyndLinkImpl.)
    (.setHreflang       (:hreflang m))
    (.setTitle          (:title m))
    (.setHref           (:href m))
    (.setType           (:type m))
    (.setRel            (:rel m))
    (.setLength         (:length m))))

(defn ^SyndPerson clj->person [m]
  (doto
   (SyndPersonImpl.)
    (.setName           (:name m))
    (.setEmail          (:email m))
    (.setUri            (:uri m))))

(defn ^SyndCategory clj->category [m]
  (doto
   (SyndCategoryImpl.)
    (.setName           (:name m))
    (.setTaxonomyUri    (:taxonomy-uri m))))

(defn ^SyndImage clj->image [m]
  (doto
   (SyndImageImpl.)
    (.setTitle          (:title m))
    (.setUrl            (:url m))
    (.setWidth          (some-> (:width m) int))
    (.setDescription    (:description m))
    (.setHeight         (some-> (:height m) int))
    (.setLink           (:link m))))

(defn- namespace-context
  []
  {"xml" (Namespace/getNamespace "xml" xml-namespace-uri)})

(defn- attribute-value-string
  [k v]
  (cond
    (nil? v)
    nil

    (or (string? v) (number? v) (true? v) (false? v)
        (keyword? v) (symbol? v) (char? v))
    (str v)

    :else
    (invalid-hiccup "Hiccup attribute value must be a scalar or nil"
                    {:attribute k :value v})))

(defn- namespace-attribute?
  [k]
  (or (= k :xmlns)
      (= (namespace k) "xmlns")))

(defn- comment-tag?
  [tag]
  (and (nil? (namespace tag))
       (= (name tag) "!--")))

(defn- hiccup->jdom2
  "Convert Hiccup form to JDOM2 Element or Comment."
  [form ns-context]
  (when-not (vector? form)
    (invalid-hiccup "Hiccup form must be a vector"
                    {:form form}))
  (let [[tag & more] form]
    (when-not (keyword? tag)
      (invalid-hiccup "Hiccup tag must be a keyword"
                      {:form form}))
    (if (comment-tag? tag)
      (let [content (cond
                      (empty? more)
                      ""

                      (and (= 1 (count more)) (string? (first more)))
                      (first more)

                      :else
                      (invalid-hiccup "Comment form must be [:!-- \"text\"]"
                                      {:form form}))]
        (Comment. content))
      (let [attrs?        (map? (first more))
            attrs         (if attrs? (first more) {})
            kids          (if attrs? (rest more) more)
            _             (doseq [k (keys attrs)]
                            (when-not (keyword? k)
                              (invalid-hiccup "Hiccup attribute key must be a keyword"
                                              {:form form :attribute k})))
            attr-entries  (keep (fn [[k v]]
                                  (when-let [s (attribute-value-string k v)]
                                    [k s]))
                                attrs)
            xmlns-attrs   (filter (fn [[k _]] (namespace-attribute? k)) attr-entries)
            regular-attrs (remove (fn [[k _]] (namespace-attribute? k)) attr-entries)
            local-decls   (reduce
                           (fn [ctx [k uri]]
                             (let [prefix (if (= k :xmlns) "" (name k))
                                   ns     (if (empty? uri)
                                            Namespace/NO_NAMESPACE
                                            (Namespace/getNamespace prefix uri))]
                               (assoc ctx prefix ns)))
                           {}
                           xmlns-attrs)
            ns-ctx        (merge ns-context local-decls)
            tag-prefix    (namespace tag)
            elem-ns       (if tag-prefix
                            (let [ns (get ns-ctx tag-prefix)]
                              (if (or (nil? ns) (= Namespace/NO_NAMESPACE ns))
                                (invalid-hiccup "Unknown namespace prefix for tag"
                                                {:form form :prefix tag-prefix})
                                ns))
                            (or (get ns-ctx "")
                                Namespace/NO_NAMESPACE))
            elem          ^Element (Element. (name tag) elem-ns)]
        (doseq [[k uri] xmlns-attrs]
          (when (seq uri)
            (let [prefix (if (= k :xmlns) "" (name k))
                  ns     (Namespace/getNamespace prefix uri)]
              (when-not (some #(= ns %) (.getAdditionalNamespaces elem))
                (.addNamespaceDeclaration elem ns)))))
        (doseq [[k v] regular-attrs]
          (if-let [prefix (namespace k)]
            (let [ns (get ns-ctx prefix)]
              (if (or (nil? ns) (= Namespace/NO_NAMESPACE ns))
                (invalid-hiccup "Unknown namespace prefix for attribute"
                                {:form form :attribute k :prefix prefix})
                (.setAttribute elem (Attribute. (name k) v ns))))
            (.setAttribute elem (name k) v)))
        (doseq [kid kids]
          (cond
            (string? kid)
            (.addContent elem (Text. kid))

            (vector? kid)
            (.addContent elem (hiccup->jdom2 kid ns-ctx))

            :else
            (invalid-hiccup "Hiccup child must be a string or form"
                            {:form form :child kid})))
        elem))))

(defn- foreign-markup->jdom2
  "Convert a vector of Hiccup foreign-markup forms to JDOM2 Elements for Rome."
  [foreign-markup]
  (cond
    (nil? foreign-markup)
    nil

    (and (vector? foreign-markup) (empty? foreign-markup))
    nil

    (not (vector? foreign-markup))
    (invalid-hiccup "foreign-markup must be a vector of Hiccup forms"
                    {:foreign-markup foreign-markup})

    :else
    (let [elements (mapv #(hiccup->jdom2 % (namespace-context)) foreign-markup)]
      (when (some #(instance? Comment %) elements)
        (invalid-hiccup "Top-level foreign-markup forms must be elements"
                        {:foreign-markup foreign-markup}))
      elements)))

(defn ^SyndEntry clj->entry [m]
  (let [entry (doto
               (SyndEntryImpl.)
                (.setTitle (:title m))
                (.setForeignMarkup (foreign-markup->jdom2 (:foreign-markup m)))
                (.setCategories (map clj->category (:categories m)))
                (.setComments (:comments m))
                (.setContributors (map clj->person (:contributors m)))
                (.setContents (map clj->content (:contents m)))
                (.setPublishedDate (:published-date m))
                (.setUri (:uri m))
                (.setLinks (map clj->link (:links m)))
                (.setAuthor (:author m))
                (.setDescription (when-let [r (:description m)] (clj->content r)))
                (.setAuthors (map clj->person (:authors m)))
                (.setLink (:link m))
                (.setEnclosures (map clj->enclosure (:enclosures m))))
        _     (when-let [updated-date (:updated-date m)]
                (.setUpdatedDate entry updated-date))]
    entry))

(defn- rss-description [info]
  (let [description (:description info)
        feed-type   (:feed-type info)]
    (if (and (nil? description)
             (string? feed-type)
             (.startsWith ^String feed-type "rss_"))
      ""
      description)))

(defn ^SyndFeed clj->feed [{:keys [info entries foreign-markup]}]
  (doto
   (SyndFeedImpl.)
    (.setFeedType       (:feed-type info))
    (.setWebMaster      (:web-master info))
    (.setEncoding       (:encoding info))
    (.setTitle          (:title info))
    (.setForeignMarkup  (foreign-markup->jdom2 foreign-markup))
    (.setCategories     (map clj->category (:categories info)))
    (.setGenerator      (:generator info))
    (.setContributors   (map clj->person (:contributors info)))
    (.setPublishedDate  (:published-date info))
    (.setCopyright      (:copyright info))
    (.setEntries        (map clj->entry entries))
    (.setImage          (when-let [r (:image info)] (clj->image r)))
    (.setUri            (:uri info))
    (.setLinks          (map clj->link (:links info)))
    (.setAuthor         (:author info))
    (.setDescription    (rss-description info))
    (.setDocs           (:docs info))
    (.setStyleSheet     (:style-sheet info))
    (.setAuthors        (map clj->person (:authors info)))
    (.setLanguage       (:language info))
    (.setIcon           (when-let [r (:icon info)] (clj->image r)))
    (.setLink           (:link info))
    (.setManagingEditor (:managing-editor info))))
