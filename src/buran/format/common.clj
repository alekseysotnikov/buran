;; Portions of this namespace are ported from ROME 2.2.0
;; (https://github.com/rometools/rome), licensed under the Apache License, Version 2.0.
;; See THIRD_PARTY_NOTICES.md for the notice and license text.
(ns buran.format.common
  "Shared ROME-like wire/synd models and RSS converter parity helpers."
  (:require [buran.data :as data]
            [buran.date :as date]
            [clojure.string :as str])
  (:import [java.util Locale]
           [org.jdom2 Element Namespace Parent]))

(set! *warn-on-reflection* true)

(def dc-uri "http://purl.org/dc/elements/1.1/")
(def sy-uri "http://purl.org/rss/1.0/modules/syndication/")

(def ^:private sy-periods
  #{"hourly" "daily" "weekly" "monthly" "yearly"})

;; ---------------------------------------------------------------------------
;; Wire model constructors

(defn new-rss-channel
  ([] (new-rss-channel nil))
  ([feed-type]
   {:feed-type       feed-type
    :encoding        nil
    :style-sheet     nil
    :modules         []
    :foreign-markup  []
    :title           nil
    :link            nil
    :description     nil
    :language        nil
    :copyright       nil
    :managing-editor nil
    :web-master      nil
    :pub-date        nil
    :last-build-date nil
    :categories      []
    :docs            nil
    :cloud           nil
    :ttl             -1
    :image           nil
    :rating          nil
    :text-input      nil
    :skip-hours      []
    :skip-days       []
    :generator       nil
    :items           []
    :uri             nil}))

(defn new-rss-image
  []
  {:title       nil
   :url         nil
   :link        nil
   :width       -1
   :height      -1
   :description nil})

(defn new-rss-guid
  []
  {:perma-link true
   :value      nil})

(defn new-rss-enclosure
  []
  {:url    nil
   :length 0
   :type   nil})

(defn new-rss-category
  []
  {:domain nil
   :value  nil})

(defn new-rss-cloud
  []
  {:domain             nil
   :port               0
   :path               nil
   :register-procedure nil
   :protocol           nil})

(defn new-rss-text-input
  []
  {:title       nil
   :description nil
   :name        nil
   :link        nil})

(defn new-rss-source
  []
  {:url   nil
   :value nil})

(defn new-rss-description
  []
  {:type  nil
   :value nil})

(defn new-rss-content
  []
  {:type  nil
   :value nil})

(defn new-rss-item
  []
  {:title           nil
   :link            nil
   :uri             nil
   :description     nil
   :content         nil
   :source          nil
   :enclosures      []
   :categories      []
   :guid            nil
   :comments        nil
   :author          nil
   :pub-date        nil
   :expiration-date nil
   :modules         []
   :foreign-markup  []})

;; ---------------------------------------------------------------------------
;; Synd model constructors

(defn new-synd-content
  ([] {:mode nil :type nil :value nil})
  ([value-or-map]
   (if (map? value-or-map)
     {:mode  (:mode value-or-map)
      :type  (:type value-or-map)
      :value (:value value-or-map)}
     {:mode nil :type nil :value value-or-map}))
  ([type value]
   {:mode nil :type type :value value})
  ([mode type value]
   {:mode mode :type type :value value}))

(defn new-synd-link
  []
  {:hreflang nil
   :title    nil
   :href     nil
   :type     nil
   :rel      nil
   :length   0})

(defn new-synd-person
  []
  {:name  nil
   :email nil
   :uri   nil})

(defn new-synd-category
  []
  {:name         nil
   :taxonomy-uri nil})

(defn new-synd-image
  []
  {:title       nil
   :url         nil
   :width       nil
   :height      nil
   :link        nil
   :description nil})

(defn new-synd-enclosure
  []
  {:url    nil
   :type   nil
   :length 0})

(defn new-synd-feed
  []
  {:feed-type       nil
   :encoding        nil
   :style-sheet     nil
   :modules         []
   :foreign-markup  []
   :entries         []
   :links           []
   :authors         []
   :contributors    []
   :categories      []
   :title           nil
   :description     nil
   :link            nil
   :uri             nil
   :image           nil
   :icon            nil
   :published-date  nil
   :copyright       nil
   :language        nil
   :author          nil
   :docs            nil
   :managing-editor nil
   :web-master      nil
   :generator       nil})

(defn new-synd-entry
  []
  {:uri             nil
   :title           nil
   :description     nil
   :link            nil
   :comments        nil
   :published-date  nil
   :updated-date    nil
   :author          nil
   :source          nil
   :contents        []
   :categories      []
   :links           []
   :authors         []
   :contributors    []
   :enclosures      []
   :modules         []
   :foreign-markup  []})

;; ---------------------------------------------------------------------------
;; Modules

(defn new-dc-module
  []
  {:uri         dc-uri
   :titles      []
   :creators    []
   :subjects    []
   :descriptions []
   :publishers  []
   :contributors []
   :dates       []
   :types       []
   :formats     []
   :identifiers []
   :sources     []
   :languages   []
   :relations   []
   :coverages   []
   :rights      []})

(defn new-sy-module
  []
  {:uri              sy-uri
   :update-period    nil
   :update-frequency 0
   :update-base      nil})

(defn copy-date
  [d]
  (when d
    (java.util.Date. (.getTime ^java.util.Date d))))

(defn normalize-uri
  [uri]
  (when uri uri))

(defn- clone-value
  [v]
  (cond
    (instance? java.util.Date v) (copy-date v)
    (map? v) (into {} (map (fn [[k x]] [k (clone-value x)]) v))
    (vector? v) (mapv clone-value v)
    (sequential? v) (mapv clone-value v)
    :else v))

(defn- clone-module
  [module]
  (into {} (map (fn [[k v]] [k (clone-value v)]) module)))

(defn clone-modules
  [modules]
  (when modules
    (mapv clone-module modules)))

(defn get-module
  [modules-or-object uri]
  (let [modules (if (map? modules-or-object)
                  (:modules modules-or-object)
                  modules-or-object)]
    (some (fn [module]
            (when (= uri (:uri module))
              module))
          modules)))

(defn get-dc-module
  [object]
  (or (get-module object dc-uri)
      (new-dc-module)))

(defn get-sy-module
  [object]
  (get-module object sy-uri))

(defn get-in-dc-value
  [object k]
  (first (get (get-dc-module object) k)))

(defn- update-module
  [object uri constructor f]
  (let [modules (vec (or (:modules object) []))
        idx     (first (keep-indexed (fn [i module]
                                       (when (= uri (:uri module)) i))
                                     modules))]
    (if (some? idx)
      (assoc object :modules (assoc modules idx (f (nth modules idx))))
      (assoc object :modules (conj modules (f (constructor)))))))

(defn- update-dc-module
  [object f]
  (update-module object dc-uri new-dc-module f))

(defn- set-dc-list
  [object k values]
  (update-dc-module object #(assoc % k (vec (or values [])))))

(defn- set-dc-single
  [object k value]
  (set-dc-list object k [value]))

(defn set-sy-update-period
  [sy-module period]
  (when-not (contains? sy-periods period)
    (throw (IllegalArgumentException.
            (str "Invalid period [" (if (nil? period) "null" period) "]"))))
  (assoc sy-module :update-period period))

;; ---------------------------------------------------------------------------
;; Module parsers (DC and Syndication modules)

(def ^:private rdf-uri "http://www.w3.org/1999/02/22-rdf-syntax-ns#")
(def ^:private taxo-uri "http://purl.org/rss/1.0/modules/taxonomy/")

(def ^:private ^Namespace dc-namespace (Namespace/getNamespace dc-uri))
(def ^:private ^Namespace sy-namespace (Namespace/getNamespace sy-uri))
(def ^:private ^Namespace rdf-namespace (Namespace/getNamespace rdf-uri))
(def ^:private ^Namespace taxo-namespace (Namespace/getNamespace taxo-uri))

(defn- child-values
  [elements]
  (mapv #(.getText ^Element %) elements))

(defn- parse-dc-subjects
  [subjects]
  (vec
   (mapcat
    (fn [^Element e-subject]
      (if-let [^Element description (.getChild e-subject "Description" rdf-namespace)]
        (let [taxonomy (when-let [^Element topic (.getChild description "topic" taxo-namespace)]
                         (.getAttributeValue topic "resource" rdf-namespace))]
          (mapv (fn [^Element value]
                  {:name (.getText value)
                   :taxonomy-uri taxonomy})
                (.getChildren description "value" rdf-namespace)))
        [{:name (.getText e-subject)
          :taxonomy-uri nil}]))
    subjects)))

(defn- dc-field-key
  [^String name]
  (case name
    "title" :titles
    "creator" :creators
    "subject" :subjects
    "description" :descriptions
    "publisher" :publishers
    "contributor" :contributors
    "date" :dates
    "type" :types
    "format" :formats
    "identifier" :identifiers
    "source" :sources
    "language" :languages
    "relation" :relations
    "coverage" :coverages
    "rights" :rights
    nil))

(defn parse-dc-module
  "Parse a Dublin Core module from a JDOM2 element, or return nil when absent."
  [^Element root ^Locale locale]
  (let [n (.getContentSize root)
        groups (loop [i 0
                      groups {}]
                 (if (< i n)
                   (let [content (.getContent root (int i))]
                     (if (instance? Element content)
                       (let [^Element child content]
                         (if (.equals dc-namespace (.getNamespace child))
                           (if-let [k (dc-field-key (.getName child))]
                             (recur (inc i)
                                    (assoc groups k
                                           (conj (get groups k []) child)))
                             (recur (inc i) groups))
                           (recur (inc i) groups)))
                       (recur (inc i) groups)))
                   groups))]
    (when (seq groups)
      (cond-> (new-dc-module)
        (get groups :titles)
        (assoc :titles (child-values (get groups :titles)))
        (get groups :creators)
        (assoc :creators (child-values (get groups :creators)))
        (get groups :subjects)
        (assoc :subjects (parse-dc-subjects (get groups :subjects)))
        (get groups :descriptions)
        (assoc :descriptions (child-values (get groups :descriptions)))
        (get groups :publishers)
        (assoc :publishers (child-values (get groups :publishers)))
        (get groups :contributors)
        (assoc :contributors (child-values (get groups :contributors)))
        (get groups :dates)
        (assoc :dates (mapv #(date/parse-date (.getText ^Element %) locale)
                            (get groups :dates)))
        (get groups :types)
        (assoc :types (child-values (get groups :types)))
        (get groups :formats)
        (assoc :formats (child-values (get groups :formats)))
        (get groups :identifiers)
        (assoc :identifiers (child-values (get groups :identifiers)))
        (get groups :sources)
        (assoc :sources (child-values (get groups :sources)))
        (get groups :languages)
        (assoc :languages (child-values (get groups :languages)))
        (get groups :relations)
        (assoc :relations (child-values (get groups :relations)))
        (get groups :coverages)
        (assoc :coverages (child-values (get groups :coverages)))
        (get groups :rights)
        (assoc :rights (child-values (get groups :rights)))))))

(defn parse-sy-module
  "Parse a Syndication module from a JDOM2 element, or return nil when absent."
  [^Element root ^Locale locale]
  (let [update-period    (.getChild root "updatePeriod" sy-namespace)
        update-frequency (.getChild root "updateFrequency" sy-namespace)
        update-base      (.getChild root "updateBase" sy-namespace)]
    (when (or update-period update-frequency update-base)
      (cond-> (new-sy-module)
        update-period
        (set-sy-update-period (.trim (.getText ^Element update-period)))

        update-frequency
        (assoc :update-frequency
               (Integer/parseInt (.trim (.getText ^Element update-frequency))))

        update-base
        (assoc :update-base
               (date/parse-date (.getText ^Element update-base) locale))))))

(def ^:private module-parsers
  {dc-uri parse-dc-module
   sy-uri parse-sy-module})

(defn parse-modules
  "Parse modules from a JDOM2 element in the given URI order."
  [^Element root module-uris ^Locale locale]
  (let [n (.getContentSize root)
        present (loop [i 0
                       present #{}]
                  (if (< i n)
                    (let [content (.getContent root (int i))]
                      (if (instance? Element content)
                        (recur (inc i)
                               (conj present
                                     (.getURI (.getNamespace ^Element content))))
                        (recur (inc i) present)))
                    present))]
    (vec
     (keep
      (fn [uri]
        (when (contains? present uri)
          (when-let [parser (get module-parsers uri)]
            (parser root locale))))
      module-uris))))

(defn extract-foreign-markup
  "Clone foreign child elements, excluding the handled namespace and parsed modules."
  [^Element root ^Namespace handled-namespace modules]
  (let [module-uris (set (keep :uri modules))
        n (.getContentSize root)]
    (loop [i 0
           out (transient [])]
      (if (< i n)
        (let [content (.getContent root (int i))]
          (if (instance? Element content)
            (let [^Element child content
                  child-namespace (.getNamespace child)
                  child-uri (.getURI child-namespace)]
              (if (and (not (.equals handled-namespace child-namespace))
                       (not (contains? module-uris child-uri)))
                (let [^Element cloned (.clone child)]
                  (.detach cloned)
                  (recur (inc i) (conj! out cloned)))
                (recur (inc i) out)))
            (recur (inc i) out)))
        (persistent! out)))))

;; ---------------------------------------------------------------------------
;; Module generators (DC and Syndication modules) and shared generator helpers

(def ^:private ^Namespace dc-gen-namespace (Namespace/getNamespace "dc" dc-uri))
(def ^:private ^Namespace sy-gen-namespace (Namespace/getNamespace "sy" sy-uri))
(def ^:private ^Namespace rdf-gen-namespace (Namespace/getNamespace "rdf" rdf-uri))
(def ^:private ^Namespace taxo-gen-namespace (Namespace/getNamespace "taxo" taxo-uri))

(defn generate-simple-element
  "Create a JDOM2 Element with optional text content in namespace.
  Accepts either [element-name value namespace] or [namespace element-name value]."
  [a b c]
  (let [[element-name value namespace] (if (instance? Namespace a)
                                         [b c a]
                                         [a b c])
        ^Namespace ns (if (instance? Namespace namespace)
                        namespace
                        (Namespace/getNamespace (str namespace)))
        element       (Element. (str element-name) ns)]
    (when (some? value)
      (.addContent element (str value)))
    element))

(defn- add-dc-simple-list
  [^Element element dc k element-name]
  (let [values (get dc k)]
    (when (first values)
      (doseq [value values]
        (.addContent element ^Element (generate-simple-element
                                       dc-gen-namespace element-name value))))
    element))

(defn- generate-dc-subject
  [subject]
  (let [subject-element (Element. "subject" dc-gen-namespace)
        taxonomy-uri   (:taxonomy-uri subject)
        value          (:name subject)]
    (if (some? taxonomy-uri)
      (let [topic       (Element. "topic" taxo-gen-namespace)
            description (Element. "Description" rdf-gen-namespace)]
        (.setAttribute topic "resource" taxonomy-uri rdf-gen-namespace)
        (.addContent description topic)
        (when (some? value)
          (.addContent description ^Element
                       (generate-simple-element rdf-gen-namespace "value" value)))
        (.addContent subject-element description))
      (when (some? value)
        (.addContent subject-element (str value))))
    subject-element))

(defn generate-dc-module
  "Generate built-in Dublin Core module elements into element in ROME order."
  [dc-module ^Element element]
  (add-dc-simple-list element dc-module :titles "title")
  (add-dc-simple-list element dc-module :creators "creator")
  (doseq [subject (:subjects dc-module)]
    (.addContent element ^Element (generate-dc-subject subject)))
  (add-dc-simple-list element dc-module :descriptions "description")
  (add-dc-simple-list element dc-module :publishers "publisher")
  (let [contributors (:contributors dc-module)]
    (when (some? contributors)
      (doseq [value contributors]
        (.addContent element ^Element (generate-simple-element
                                       dc-gen-namespace "contributor" value)))))
  (let [dates (:dates dc-module)]
    (when (first dates)
      (doseq [d dates]
        (.addContent element ^Element
                     (generate-simple-element
                      dc-gen-namespace "date"
                      (date/format-w3c-date-time d Locale/US))))))
  (add-dc-simple-list element dc-module :types "type")
  (add-dc-simple-list element dc-module :formats "format")
  (add-dc-simple-list element dc-module :identifiers "identifier")
  (add-dc-simple-list element dc-module :sources "source")
  (add-dc-simple-list element dc-module :languages "language")
  (add-dc-simple-list element dc-module :relations "relation")
  (add-dc-simple-list element dc-module :coverages "coverage")
  (add-dc-simple-list element dc-module :rights "rights")
  element)

(defn generate-sy-module
  "Generate built-in Syndication module elements into element in ROME order."
  [sy-module ^Element element]
  (when-let [update-period (:update-period sy-module)]
    (.addContent element ^Element
                 (generate-simple-element sy-gen-namespace
                                          "updatePeriod" update-period)))
  (.addContent element ^Element
               (generate-simple-element sy-gen-namespace
                                        "updateFrequency"
                                        (str (or (:update-frequency sy-module) 0))))
  (when-let [update-base (:update-base sy-module)]
    (.addContent element ^Element
                 (generate-simple-element
                  sy-gen-namespace "updateBase"
                  (date/format-w3c-date-time update-base Locale/US))))
  element)

(def ^:private module-generator-order [dc-uri sy-uri])

(def ^:private module-generators
  {dc-uri {:uri        dc-uri
           :namespaces [dc-gen-namespace rdf-gen-namespace taxo-gen-namespace]
           :generate   generate-dc-module}
   sy-uri {:uri        sy-uri
           :namespaces [sy-gen-namespace]
           :generate   generate-sy-module}})

(defn get-module-generator
  "Return the built-in module generator descriptor for uri, or nil."
  [uri]
  (get module-generators uri))

(defn- distinct-namespaces
  [namespaces]
  (loop [remaining namespaces
         seen      #{}
         result    []]
    (if-let [^Namespace namespace (first remaining)]
      (let [uri (.getURI namespace)]
        (if (contains? seen uri)
          (recur (next remaining) seen result)
          (recur (next remaining) (conj seen uri) (conj result namespace))))
      result)))

(defn all-module-namespaces
  "Return built-in module generator namespaces in stable order.
  With module-uris, return only namespaces for the selected generator URIs."
  ([]
   (all-module-namespaces module-generator-order))
  ([module-uris]
   (distinct-namespaces
    (mapcat (fn [uri]
              (:namespaces (get module-generators uri)))
            module-uris))))

(defn generate-module-namespace-defs
  "Add built-in module namespace declarations to root element and return root."
  ([^Element root]
   (generate-module-namespace-defs root module-generator-order))
  ([^Element root module-uris]
   (doseq [^Namespace namespace (all-module-namespaces module-uris)]
     (.addNamespaceDeclaration root namespace))
   root))

(defn generate-modules
  "Generate built-in module elements for modules into element, ignoring unknown URIs.
  With module-uris, only generate modules whose URI is in the selected generator URIs."
  ([modules ^Element element]
   (generate-modules modules element module-generator-order))
  ([modules ^Element element module-uris]
   (let [allowed (set module-uris)]
     (doseq [module modules]
       (let [uri       (:uri module)
             generator (get module-generators uri)]
         (when (and generator (contains? allowed uri))
           ((:generate generator) module element))))
     element)))

(defn generate-feed-modules
  "Generate built-in feed-level module elements into element, optionally limited to module-uris."
  ([modules element]
   (generate-modules modules element))
  ([modules element module-uris]
   (generate-modules modules element module-uris)))

(defn generate-item-modules
  "Generate built-in item-level module elements into element, optionally limited to module-uris."
  ([modules element]
   (generate-modules modules element))
  ([modules element module-uris]
   (generate-modules modules element module-uris)))

(defn generate-person-modules
  "Generate built-in person-level module elements into element, optionally limited to module-uris."
  ([modules element]
   (generate-modules modules element))
  ([modules element module-uris]
   (generate-modules modules element module-uris)))

(defn generate-foreign-markup
  "Move foreign JDOM2 elements onto element, detaching them from prior parents."
  [^Element element foreign-elements]
  (doseq [^Element foreign-element foreign-elements]
    (when-let [^Parent parent (.getParent foreign-element)]
      (.removeContent parent foreign-element))
    (.addContent element foreign-element))
  element)

(defn check-length
  "Validate the text length of a child element, matching ROME constraint messages.
  The optional namespace defaults to the parent element namespace."
  ([feed-type ^Element parent child-name min-len max-len]
   (check-length feed-type parent child-name min-len max-len (.getNamespace parent)))
  ([feed-type ^Element parent child-name min-len max-len ^Namespace namespace]
   (when-let [^Element child (.getChild parent child-name namespace)]
     (let [length (.length (.getText child))]
       (when (and (pos? min-len) (< length min-len))
         (throw (IllegalArgumentException.
                 (str "Invalid " feed-type " feed, " (.getName parent) " "
                      child-name "short of " min-len " length"))))
       (when (and (> max-len -1) (> length max-len))
         (throw (IllegalArgumentException.
                 (str "Invalid " feed-type " feed, " (.getName parent) " "
                      child-name "exceeds " max-len " length"))))))
   nil))

(defn check-not-null-and-length
  "Require a child element then validate its text length, matching ROME constraints.
  The optional namespace defaults to the parent element namespace."
  ([feed-type ^Element parent child-name min-len max-len]
   (check-not-null-and-length feed-type parent child-name min-len max-len
                              (.getNamespace parent)))
  ([feed-type ^Element parent child-name min-len max-len ^Namespace namespace]
   (when-not (.getChild parent child-name namespace)
     (throw (IllegalArgumentException.
             (str "Invalid " feed-type " feed, missing " (.getName parent) " "
                  child-name))))
   (check-length feed-type parent child-name min-len max-len namespace)
   nil))

(defn- collect-used-prefixes
  [^Element element]
  (let [prefix (.getNamespacePrefix element)
        own    (if (and prefix (pos? (.length prefix)))
                 #{prefix}
                 #{})]
    (reduce (fn [acc child]
              (into acc (collect-used-prefixes child)))
            own
            (.getChildren element))))

(defn purge-unused-namespace-declarations
  "Remove root namespace declarations with non-empty prefixes unused in the tree, and return root."
  [^Element root]
  (let [used-prefixes   (collect-used-prefixes root)
        declarations    (vec (.getAdditionalNamespaces root))]
    (doseq [^Namespace namespace declarations]
      (let [prefix (.getPrefix namespace)]
        (when (and prefix (pos? (.length prefix))
                   (not (contains? used-prefixes prefix)))
          (.removeNamespaceDeclaration root namespace))))
    root))

;; ---------------------------------------------------------------------------
;; Content, foreign markup, and Buran map helpers

(defn- content-value
  [content]
  (cond
    (map? content) (:value content)
    (string? content) content
    :else nil))

(defn- set-synd-title
  [synd title]
  (let [existing (:title synd)
        content  (if (map? existing)
                   (assoc existing :value title)
                   (assoc (new-synd-content) :value title))]
    (assoc synd :title content)))

(defn- set-synd-description
  [synd description]
  (let [existing (:description synd)
        content  (if (map? existing)
                   (assoc existing :value description)
                   (assoc (new-synd-content) :value description))]
    (assoc synd :description content)))

(defn- set-synd-entry-title
  [entry title]
  (let [existing (:title entry)
        content  (if (map? existing)
                   (assoc existing :value title)
                   (assoc (new-synd-content) :value title))]
    (assoc entry :title content)))

(defn- set-synd-entry-description
  [entry content]
  (assoc entry :description content))

(defn- set-synd-entry-published-date
  [entry date]
  (-> entry
      (assoc :published-date date)
      (set-dc-single :dates date)))

(defn- set-synd-published-date
  [feed date]
  (-> feed
      (assoc :published-date date)
      (set-dc-single :dates date)))

(defn set-synd-categories
  [synd categories]
  (let [subjects (mapv (fn [category]
                         {:name         (:name category)
                          :taxonomy-uri (:taxonomy-uri category)})
                       categories)]
    (-> synd
        (assoc :categories subjects)
        (set-dc-list :subjects subjects))))

(defn- foreign-markup->jdom
  [foreign-markup]
  (or (data/foreign-markup->jdom2 foreign-markup)
      []))

(defn- foreign-markup->hiccup
  [foreign-markup]
  (data/foreign-markup->hiccup foreign-markup))

(defn- rss-description
  [info]
  (let [description (:description info)
        feed-type   (:feed-type info)]
    (if (and (nil? description)
             (string? feed-type)
             (.startsWith ^String feed-type "rss_"))
      ""
      description)))

(defn- alternate-link?
  [{:keys [rel]}]
  (or (str/blank? rel)
      (= "alternate" rel)))

(defn- legacy-atom-link
  [links]
  (some->> links
           (filter alternate-link?)
           first
           :href))

(defn- clj->synd-content
  [content]
  (when content
    {:mode  (:mode content)
     :type  (:type content)
     :value (:value content)}))

(defn- clj->synd-link
  [link]
  (when link
    {:hreflang (:hreflang link)
     :title    (:title link)
     :href     (:href link)
     :type     (:type link)
     :rel      (:rel link)
     :length   (or (:length link) 0)}))

(defn- clj->synd-person
  [person]
  (when person
    {:name  (:name person)
     :email (:email person)
     :uri   (:uri person)}))

(defn- clj->synd-category
  [category]
  (when category
    {:name         (:name category)
     :taxonomy-uri (:taxonomy-uri category)}))

(defn- clj->synd-image
  [image]
  (when image
    {:title       (:title image)
     :url         (:url image)
     :width       (when (some? (:width image)) (int (:width image)))
     :description (:description image)
     :height      (when (some? (:height image)) (int (:height image)))
     :link        (:link image)}))

(defn- clj->synd-enclosure
  [enclosure]
  (when enclosure
    {:url    (:url enclosure)
     :type   (:type enclosure)
     :length (or (:length enclosure) 0)}))

(defn- buran-entry->synd
  [entry]
  (let [entry (or entry {})
        synd-entry
        (-> (new-synd-entry)
            (assoc :foreign-markup (foreign-markup->jdom (:foreign-markup entry))
                   :categories (mapv clj->synd-category (:categories entry))
                   :comments (:comments entry)
                   :contributors (mapv clj->synd-person (:contributors entry))
                   :contents (mapv clj->synd-content (:contents entry))
                   :updated-date (copy-date (:updated-date entry))
                   :uri (normalize-uri (:uri entry))
                   :links (mapv clj->synd-link (:links entry))
                   :description (clj->synd-content (:description entry))
                   :authors (mapv clj->synd-person (:authors entry))
                   :link (:link entry)
                   :enclosures (mapv clj->synd-enclosure (:enclosures entry)))
            (set-synd-entry-title (:title entry))
            (set-dc-single :dates (:published-date entry))
            (set-dc-single :creators (:author entry))
            (set-synd-entry-description (clj->synd-content (:description entry)))
            (assoc :published-date (:published-date entry)))
        authors (:authors synd-entry)
        creators (vec (get (get-dc-module synd-entry) :creators))
        author (if (seq authors)
                 (or (:name (first authors)) "")
                 (or (first creators) ""))]
    (assoc synd-entry :author author)))

(defn buran->synd
  [{:keys [info entries foreign-markup]}]
  (let [info (or info {})
        categories (mapv clj->synd-category (:categories info))
        feed
        (-> (new-synd-feed)
            (assoc :feed-type (:feed-type info)
                   :web-master (:web-master info)
                   :encoding (:encoding info)
                   :foreign-markup (foreign-markup->jdom foreign-markup)
                   :generator (:generator info)
                   :contributors (mapv clj->synd-person (:contributors info))
                   :entries (mapv buran-entry->synd entries)
                   :image (clj->synd-image (:image info))
                   :uri (normalize-uri (:uri info))
                   :links (mapv clj->synd-link (:links info))
                   :docs (:docs info)
                   :style-sheet (:style-sheet info)
                   :authors (mapv clj->synd-person (:authors info))
                   :icon (clj->synd-image (:icon info))
                   :link (:link info)
                   :managing-editor (:managing-editor info)
                   :published-date (:published-date info)
                   :copyright (:copyright info)
                   :author (:author info)
                   :language (:language info))
            (set-synd-title (:title info))
            (set-synd-description (rss-description info))
            (set-synd-categories categories)
            (set-dc-single :dates (:published-date info))
            (set-dc-single :rights (:copyright info))
            (set-dc-single :creators (:author info))
            (set-dc-single :languages (:language info)))]
    feed))

;; ---------------------------------------------------------------------------
;; Synd/Buran -> Buran maps

(defn- synd-image->clj
  [image]
  (when image
    {:title       (:title image)
     :url         (:url image)
     :width       (:width image)
     :description (:description image)
     :height      (:height image)
     :link        (:link image)}))

(defn- synd-link->clj
  [link]
  {:hreflang (:hreflang link)
   :title    (:title link)
   :href     (:href link)
   :type     (:type link)
   :rel      (:rel link)
   :length   (:length link)})

(defn- synd-person->clj
  [person]
  {:name  (:name person)
   :email (:email person)
   :uri   (:uri person)})

(defn- synd-category->clj
  [category]
  {:name         (:name category)
   :taxonomy-uri (:taxonomy-uri category)})

(defn- synd-content->clj
  [content]
  (when content
    {:mode  (:mode content)
     :type  (:type content)
     :value (:value content)}))

(defn- synd-enclosure->clj
  [enclosure]
  {:url    (:url enclosure)
   :type   (:type enclosure)
   :length (:length enclosure)})

(defn- dc-list-values
  [object k direct-key]
  (let [values (vec (or (get (get-dc-module object) k) []))]
    (if (seq values)
      values
      (vec (or (get object direct-key) [])))))

(defn- dc-first-value
  [object k direct-key]
  (let [values (vec (or (get (get-dc-module object) k) []))]
    (if (seq values)
      (first values)
      (get object direct-key))))

(defn- synd-feed-author
  [feed]
  (dc-first-value feed :creators :author))

(defn- synd-feed-categories
  [feed]
  (dc-list-values feed :subjects :categories))

(defn- synd-entry-author
  [entry]
  (let [authors (:authors entry)]
    (if (seq authors)
      (or (:name (first authors)) "")
      (or (first (dc-list-values entry :creators :author)) ""))))

(defn- synd-entry-published-date
  [entry]
  (dc-first-value entry :dates :published-date))

(defn- synd-entry->buran
  [entry]
  (let [authors (:authors entry)
        contents (:contents entry)
        description (:description entry)
        foreign-markup (:foreign-markup entry)]
    {:updated-date   (copy-date (:updated-date entry))
     :title          (content-value (:title entry))
     :foreign-markup (foreign-markup->hiccup foreign-markup)
     :categories     (mapv synd-category->clj (:categories entry))
     :comments       (:comments entry)
     :contributors   (mapv synd-person->clj (:contributors entry))
     :contents       (mapv synd-content->clj contents)
     :published-date (synd-entry-published-date entry)
     :uri            (:uri entry)
     :links          (mapv synd-link->clj (:links entry))
     :author         (synd-entry-author entry)
     :description    (synd-content->clj description)
     :authors        (mapv synd-person->clj authors)
     :link           (:link entry)
     :enclosures     (mapv synd-enclosure->clj (:enclosures entry))}))

(defn synd->buran
  [feed]
  (let [links (mapv synd-link->clj (:links feed))
        feed-type (:feed-type feed)
        feed-link (if (= "atom_1.0" feed-type)
                    (legacy-atom-link links)
                    (:link feed))]
    {:info
     {:feed-type       feed-type
      :web-master      (:web-master feed)
      :encoding        (:encoding feed)
      :title           (content-value (:title feed))
      :categories      (mapv synd-category->clj (synd-feed-categories feed))
      :generator       (:generator feed)
      :contributors    (mapv synd-person->clj (:contributors feed))
      :published-date  (dc-first-value feed :dates :published-date)
      :copyright       (dc-first-value feed :rights :copyright)
      :image           (synd-image->clj (:image feed))
      :uri             (:uri feed)
      :links           links
      :author          (synd-feed-author feed)
      :description     (not-empty (content-value (:description feed)))
      :docs            (:docs feed)
      :style-sheet     (:style-sheet feed)
      :authors         (mapv synd-person->clj (:authors feed))
      :language        (dc-first-value feed :languages :language)
      :icon            (synd-image->clj (:icon feed))
      :link            feed-link
      :managing-editor (:managing-editor feed)}
     :entries        (mapv synd-entry->buran (:entries feed))
     :foreign-markup (foreign-markup->hiccup (:foreign-markup feed))}))

;; ---------------------------------------------------------------------------
;; RSS wire <-> synd converters

(def ^:private rss-features
  {"rss_0.9"   #{}
   "rss_0.91U" #{:userland}
   "rss_0.91N" #{:userland}
   "rss_0.92"  #{:userland :rss092}
   "rss_0.93"  #{:userland :rss092 :rss093}
   "rss_0.94"  #{:userland :rss092 :rss093 :rss094}
   "rss_2.0"   #{:userland :rss092 :rss093 :rss094}
   "rss_1.0"   #{:rss10}})

(defn- display-feed-type
  [feed-type]
  (if (nil? feed-type) "null" (str feed-type)))

(defn- invalid-feed-type
  [feed-type]
  (throw (IllegalArgumentException.
          (str "Invalid feed type [" (display-feed-type feed-type) "]"))))

(defn- rss-features-for
  [feed-type]
  (or (get rss-features feed-type)
      (invalid-feed-type feed-type)))

(defn- ensure-dc-modules
  [modules]
  (let [modules (vec (or modules []))]
    (if (get-module modules dc-uri)
      modules
      (conj modules (new-dc-module)))))

(defn- modules-with-dc
  [object]
  (ensure-dc-modules (:modules object)))

(defn- add-dc-creator
  [object author]
  (let [creators (vec (or (get (get-dc-module object) :creators) []))]
    (if (some #(= author %) creators)
      object
      (set-dc-list object :creators (vec (distinct (concat creators [author])))))))

(defn- synd-image-base
  [wire-image]
  (when wire-image
    {:title       (:title wire-image)
     :url         (:url wire-image)
     :width       (:width wire-image)
     :height      (:height wire-image)
     :link        (:link wire-image)
     :description nil}))

(defn- create-synd-source
  [source]
  (when source
    (-> (new-synd-feed)
        (set-synd-title (:value source))
        (assoc :link (:url source)
               :uri (normalize-uri (:url source))))))

(defn- rss-base-entry
  [item]
  (let [entry (-> (new-synd-entry)
                  (assoc :modules (clone-modules (or (:modules item) []))
                         :foreign-markup (if (seq (:foreign-markup item))
                                           (:foreign-markup item)
                                           [])
                         :uri (normalize-uri (:uri item))
                         :link (:link item)))
        entry (set-synd-entry-title entry (:title item))]
    (assoc entry :source (create-synd-source (:source item)))))

(defn- rss-base-feed
  [wire]
  (let [feed (-> (new-synd-feed)
                 (assoc :feed-type (:feed-type wire)
                        :modules (clone-modules (or (:modules wire) []))
                        :foreign-markup (if (seq (:foreign-markup wire))
                                          (:foreign-markup wire)
                                          [])
                        :style-sheet (:style-sheet wire)
                        :encoding (:encoding wire)
                        :link (:link wire)))
        feed (set-synd-title feed (:title wire))
        feed (set-synd-description feed (:description wire))
        image (synd-image-base (:image wire))]
    (-> feed
        (assoc :image image
               :entries (mapv rss-base-entry (or (:items wire) []))))))

(defn- synd-categories-from-wire
  [categories]
  (mapv (fn [category]
          {:name         (:value category)
           :taxonomy-uri (:domain category)})
        categories))

(defn- apply-userland-forward-feed
  [feed wire]
  (let [feed (-> feed
                 (assoc :language (:language wire)
                        :copyright (:copyright wire)
                        :docs (:docs wire)
                        :managing-editor (:managing-editor wire)
                        :web-master (:web-master wire)
                        :generator (:generator wire))
                 (set-dc-single :languages (:language wire))
                 (set-dc-single :rights (:copyright wire)))
        pub-date (:pub-date wire)
        last-build-date (:last-build-date wire)
        feed (cond
               pub-date (set-synd-published-date feed pub-date)
               last-build-date (set-synd-published-date feed last-build-date)
               :else feed)
        author (:managing-editor wire)
        feed (if (some? author)
               (add-dc-creator feed author)
               feed)
        image (:image wire)]
    (if image
      (assoc-in feed [:image :description] (:description image))
      feed)))

(defn- apply-userland-forward-entry
  [entry item]
  (let [entry (assoc entry :comments (:comments item))
        entry (if (nil? (synd-entry-published-date entry))
                (set-synd-entry-published-date entry (:pub-date item))
                entry)
        desc (:description item)
        entry (if desc
                (set-synd-entry-description
                 entry
                 {:mode nil :type (:type desc) :value (:value desc)})
                entry)
        content (:content item)]
    (if content
      (assoc entry :contents [{:mode nil :type (:type content) :value (:value content)}])
      entry)))

(defn- apply-rss092-forward-entry
  [entry item]
  (let [categories (:categories item)
        entry (if (seq categories)
                (let [converted (synd-categories-from-wire categories)
                      existing  (:categories entry)]
                  (assoc entry :categories (vec (distinct (concat converted existing)))))
                entry)
        enclosures (:enclosures item)]
    (if (seq enclosures)
      (assoc entry :enclosures
             (mapv (fn [enclosure]
                     {:url    (:url enclosure)
                      :type   (:type enclosure)
                      :length (:length enclosure)})
                   enclosures))
      entry)))

(defn- apply-rss093-forward-entry
  [entry item]
  (let [pub-date (:pub-date item)
        published-date (synd-entry-published-date entry)]
    (if (and pub-date (nil? published-date))
      (set-synd-entry-published-date entry pub-date)
      entry)))

(defn- apply-rss094-forward-feed
  [feed wire]
  (let [categories (:categories wire)]
    (if (seq categories)
      (let [converted (synd-categories-from-wire categories)
            existing  (synd-feed-categories feed)
            merged    (vec (distinct (concat converted existing)))]
        (set-synd-categories feed merged))
      feed)))

(defn- apply-rss094-forward-entry
  [entry item]
  (let [author (:author item)
        entry  (if (some? author)
                 (add-dc-creator entry author)
                 entry)
        guid   (:guid item)
        link   (:link item)]
    (if guid
      (let [guid-value (:value guid)
            entry (assoc entry :uri (normalize-uri guid-value))]
        (if (and (nil? link) (:perma-link guid))
          (assoc entry :link guid-value)
          entry))
      (assoc entry :uri (normalize-uri link)))))

(defn- apply-rss10-forward-feed
  [feed wire]
  (assoc feed :uri (normalize-uri (or (:uri wire) (:link wire)))))

(defn- apply-rss10-forward-entry
  [entry item]
  (let [desc (:description item)
        entry (if desc
                (set-synd-entry-description
                 entry
                 {:mode nil :type (:type desc) :value (:value desc)})
                entry)
        content (:content item)]
    (if content
      (assoc entry :contents [{:mode nil :type (:type content) :value (:value content)}])
      entry)))

(defn rss-wire->synd
  [wire]
  (let [feed-type (:feed-type wire)
        features  (rss-features-for feed-type)
        base      (rss-base-feed wire)
        feed      (if (:userland features)
                    (apply-userland-forward-feed base wire)
                    base)
        entries   (:entries feed)
        entries   (if (:userland features)
                    (mapv #(apply-userland-forward-entry %1 %2) entries (:items wire))
                    entries)
        feed      (assoc feed :entries entries)
        entries   (if (:rss092 features)
                    (mapv #(apply-rss092-forward-entry %1 %2) entries (:items wire))
                    entries)
        entries   (if (:rss093 features)
                    (mapv #(apply-rss093-forward-entry %1 %2) entries (:items wire))
                    entries)
        feed      (if (:rss094 features)
                    (apply-rss094-forward-feed feed wire)
                    feed)
        entries   (if (:rss094 features)
                    (mapv #(apply-rss094-forward-entry %1 %2) entries (:items wire))
                    entries)
        feed      (if (:rss10 features)
                    (apply-rss10-forward-feed feed wire)
                    feed)
        entries   (if (:rss10 features)
                    (mapv #(apply-rss10-forward-entry %1 %2) entries (:items wire))
                    entries)]
    (assoc feed :entries entries)))

(defn wire->buran
  [wire]
  (synd->buran (rss-wire->synd wire)))

;; ---------------------------------------------------------------------------
;; Synd -> RSS wire reverse converters

(defn- synd-title-value
  [synd]
  (content-value (:title synd)))

(defn- synd-description-value
  [synd]
  (content-value (:description synd)))

(defn- synd-image->wire-base
  [image]
  (when image
    (-> (new-rss-image)
        (assoc :title  (:title image)
               :url    (:url image)
               :link   (:link image)
               :height (:height image)
               :width  (:width image)))))

(defn- create-wire-source
  [source]
  (when source
    (assoc (new-rss-source)
           :url (:uri source)
           :value (synd-title-value source))))

(defn- synd-entry->wire-base
  [entry]
  (let [uri (:uri entry)]
    (cond-> (-> (new-rss-item)
                (assoc :modules (clone-modules (modules-with-dc entry))
                       :title (synd-title-value entry)
                       :link (:link entry)
                       :foreign-markup (if (seq (:foreign-markup entry))
                                         (:foreign-markup entry)
                                         [])
                       :source (create-wire-source (:source entry))))
      uri (assoc :uri uri))))

(defn- synd->wire-base
  [synd feed-type]
  (let [link  (:link synd)
        links (:links synd)
        channel-link (if (some? link)
                       link
                       (when (seq links)
                         (:href (first links))))
        image (synd-image->wire-base (:image synd))]
    (-> (new-rss-channel feed-type)
        (assoc :modules (clone-modules (modules-with-dc synd))
               :style-sheet (:style-sheet synd)
               :encoding (:encoding synd)
               :title (synd-title-value synd)
               :link channel-link
               :description (synd-description-value synd)
               :image image
               :items (mapv synd-entry->wire-base (:entries synd))
               :foreign-markup (if (seq (:foreign-markup synd))
                                 (:foreign-markup synd)
                                 [])))))

(defn- apply-userland-reverse-feed
  [channel synd]
  (let [authors (:authors synd)
        channel (-> channel
                    (assoc :language (dc-first-value synd :languages :language)
                           :copyright (dc-first-value synd :rights :copyright)
                           :pub-date (copy-date (dc-first-value synd :dates :published-date))
                           :docs (:docs synd)
                           :managing-editor (:managing-editor synd)
                           :web-master (:web-master synd)
                           :generator (:generator synd)))
        channel (if (seq authors)
                  (assoc channel :managing-editor (:name (first authors)))
                  channel)
        image (:image synd)]
    (if image
      (assoc-in channel [:image :description] (:description image))
      channel)))

(defn- apply-userland-reverse-entry
  [item entry]
  (let [item (assoc item :comments (:comments entry))
        description (:description entry)
        item (if description
               (assoc item :description
                      {:type (:type description) :value (:value description)})
               item)
        contents (:contents entry)]
    (if (seq contents)
      (let [content (first contents)]
        (assoc item :content {:type (:type content) :value (:value content)}))
      item)))

(defn- apply-rss092-reverse-entry
  [item entry]
  (let [categories (:categories entry)
        item (if (seq categories)
               (assoc item :categories
                      (mapv (fn [category]
                              {:domain (:taxonomy-uri category)
                               :value  (:name category)})
                            categories))
               item)
        enclosures (:enclosures entry)]
    (if (seq enclosures)
      (assoc item :enclosures
             (mapv (fn [enclosure]
                     {:url    (:url enclosure)
                      :type   (:type enclosure)
                      :length (:length enclosure)})
                   enclosures))
      item)))

(defn- apply-rss093-reverse-entry
  [item entry]
  (assoc item :pub-date (copy-date (synd-entry-published-date entry))))

(defn- apply-rss094-reverse-feed
  [channel synd]
  (let [categories (synd-feed-categories synd)]
    (if (seq categories)
      (assoc channel :categories
             (mapv (fn [category]
                     {:domain (:taxonomy-uri category)
                      :value  (:name category)})
                   categories))
      channel)))

(defn- find-related-link
  [entry relation]
  (some (fn [link]
          (when (= relation (:rel link))
            link))
        (:links entry)))

(defn- apply-rss094-reverse-entry
  [item entry]
  (let [authors (:authors entry)
        item (if (seq authors)
               (assoc item :author (:email (first authors)))
               item)
        uri (:uri entry)
        link (:link entry)
        guid (cond
               (some? uri) {:value uri :perma-link false}
               (some? link) {:value link :perma-link true}
               :else nil)
        item (assoc item :guid guid)
        comments (find-related-link entry "comments")
        type (:type comments)]
    (if (and comments
             (or (nil? type)
                 (.endsWith ^String type "html")))
      (assoc item :comments (:href comments))
      item)))

(defn- apply-rss10-reverse-feed
  [channel synd]
  (let [uri (:uri synd)]
    (assoc channel :uri (if (some? uri) uri (:link synd)))))

(defn- apply-rss10-reverse-entry
  [item entry]
  (let [description (:description entry)
        item (if description
               (assoc item :description
                      {:type (:type description) :value (:value description)})
               item)
        contents (:contents entry)
        item (if (seq contents)
               (let [content (first contents)]
                 (assoc item :content {:type (:type content) :value (:value content)}))
               item)
        uri (:uri entry)]
    (if (some? uri)
      (assoc item :uri uri)
      item)))

(defn synd->wire
  [synd]
  (let [feed-type (:feed-type synd)]
    (when (nil? feed-type)
      (throw (IllegalArgumentException. "Feed type cannot be null")))
    (let [features (rss-features-for feed-type)
          channel  (synd->wire-base synd feed-type)
          channel  (if (:userland features)
                     (apply-userland-reverse-feed channel synd)
                     channel)
          items    (:items channel)
          items    (if (:userland features)
                     (mapv #(apply-userland-reverse-entry %1 %2) items (:entries synd))
                     items)
          items    (if (:rss092 features)
                     (mapv #(apply-rss092-reverse-entry %1 %2) items (:entries synd))
                     items)
          items    (if (:rss093 features)
                     (mapv #(apply-rss093-reverse-entry %1 %2) items (:entries synd))
                     items)
          channel  (if (:rss094 features)
                     (apply-rss094-reverse-feed channel synd)
                     channel)
          items    (if (:rss094 features)
                     (mapv #(apply-rss094-reverse-entry %1 %2) items (:entries synd))
                     items)
          channel  (if (:rss10 features)
                     (apply-rss10-reverse-feed channel synd)
                     channel)
          items    (if (:rss10 features)
                     (mapv #(apply-rss10-reverse-entry %1 %2) items (:entries synd))
                     items)]
      (assoc channel :items items))))

(defn buran->wire
  [buran]
  (synd->wire (buran->synd buran)))
