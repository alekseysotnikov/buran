;; Portions of this namespace are ported from ROME 2.2.0
;; (https://github.com/rometools/rome), licensed under the Apache License, Version 2.0.
;; See THIRD_PARTY_NOTICES.md for the notice and license text.
(ns buran.format.modules
  "Built-in Dublin Core and Syndication module policy tables and dispatch."
  (:require [buran.date :as date]
            [buran.format.jdom :as jdom]
            [buran.format.model :as model])
  (:import [java.util Locale]
           [org.jdom2 Element Namespace]))

(when-not (System/getProperty "org.graalvm.nativeimage.imagecode")
  (set! *warn-on-reflection* true))

(def ^:private dc-uri model/dc-uri)
(def ^:private sy-uri model/sy-uri)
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
      (cond-> (model/new-dc-module)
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
      (cond-> (model/new-sy-module)
        update-period
        (model/set-sy-update-period (.trim (.getText ^Element update-period)))

        update-frequency
        (assoc :update-frequency
               (Integer/parseInt (.trim (.getText ^Element update-frequency))))

        update-base
        (assoc :update-base
               (date/parse-date (.getText ^Element update-base) locale))))))

(def ^:private module-parsers
  {model/dc-uri parse-dc-module
   model/sy-uri parse-sy-module})

(defn parse-modules
  "Parse modules from a JDOM2 element in the given URI order.
  With module-parsers, uses the supplied URI to parser function table."
  ([^Element root module-uris ^Locale locale]
   (let [n       (.getContentSize root)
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
           (when-let [^clojure.lang.IFn parser (get module-parsers uri)]
             (parser root locale))))
       module-uris))))
  ([^Element root module-uris ^Locale locale module-parsers]
   (let [n       (.getContentSize root)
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
           (when-let [^clojure.lang.IFn parser (get module-parsers uri)]
             (parser root locale))))
       module-uris)))))

;; ---------------------------------------------------------------------------
;; Module generators (DC and Syndication modules) and shared generator helpers

(def ^:private ^Namespace dc-gen-namespace (Namespace/getNamespace "dc" dc-uri))
(def ^:private ^Namespace sy-gen-namespace (Namespace/getNamespace "sy" sy-uri))
(def ^:private ^Namespace rdf-gen-namespace (Namespace/getNamespace "rdf" rdf-uri))
(def ^:private ^Namespace taxo-gen-namespace (Namespace/getNamespace "taxo" taxo-uri))

(defn- add-dc-simple-list
  [^Element element dc k element-name]
  (let [values (get dc k)]
    (when (first values)
      (doseq [value values]
        (.addContent element ^Element (jdom/generate-simple-element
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
                       (jdom/generate-simple-element rdf-gen-namespace "value" value)))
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
        (.addContent element ^Element (jdom/generate-simple-element
                                       dc-gen-namespace "contributor" value)))))
  (let [dates (:dates dc-module)]
    (when (first dates)
      (doseq [d dates]
        (.addContent element ^Element
                     (jdom/generate-simple-element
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
                 (jdom/generate-simple-element sy-gen-namespace
                                               "updatePeriod" update-period)))
  (.addContent element ^Element
               (jdom/generate-simple-element sy-gen-namespace
                                             "updateFrequency"
                                             (str (or (:update-frequency sy-module) 0))))
  (when-let [update-base (:update-base sy-module)]
    (.addContent element ^Element
                 (jdom/generate-simple-element
                  sy-gen-namespace "updateBase"
                  (date/format-w3c-date-time update-base Locale/US))))
  element)

(def ^:private module-generator-order [model/dc-uri model/sy-uri])

(def ^:private module-generators
  {model/dc-uri {:uri        model/dc-uri
                 :namespaces [dc-gen-namespace rdf-gen-namespace taxo-gen-namespace]
                 :generate   generate-dc-module}
   model/sy-uri {:uri        model/sy-uri
                 :namespaces [sy-gen-namespace]
                 :generate   generate-sy-module}})

(defn get-module-generator
  "Return the built-in module generator descriptor for uri, or nil.
  With module-generators, looks up URI in the supplied generator table."
  ([uri]
   (get module-generators uri))
  ([uri module-generators]
   (get module-generators uri)))

(defn all-module-namespaces
  "Return built-in module generator namespaces in stable order.
  With module-uris, return only namespaces for the selected generator URIs.
  With module-generators, use the supplied URI to generator descriptor table."
  ([]
   (all-module-namespaces module-generator-order module-generators))
  ([module-uris]
   (jdom/distinct-namespaces
    (mapcat (fn [uri]
              (:namespaces (get module-generators uri)))
            module-uris)))
  ([module-uris module-generators]
   (jdom/distinct-namespaces
    (mapcat (fn [uri]
              (:namespaces (get module-generators uri)))
            module-uris))))

(defn generate-module-namespace-defs
  "Add built-in module namespace declarations to root element and return root.
  With module-uris, limit declarations to the selected generator URIs.
  With module-generators, use the supplied URI to generator descriptor table."
  ([^Element root]
   (generate-module-namespace-defs root module-generator-order))
  ([^Element root module-uris]
   (doseq [^Namespace namespace (all-module-namespaces module-uris)]
     (.addNamespaceDeclaration root namespace))
   root)
  ([^Element root module-uris module-generators]
   (doseq [^Namespace namespace (all-module-namespaces module-uris module-generators)]
     (.addNamespaceDeclaration root namespace))
   root))

(defn generate-modules
  "Generate built-in module elements for modules into element, ignoring unknown URIs.
  With module-uris, only generate modules whose URI is in the selected generator URIs.
  With module-generators, use the supplied URI to generator descriptor/function table."
  ([modules ^Element element]
   (generate-modules modules element module-generator-order module-generators))
  ([modules ^Element element module-uris]
   (let [allowed (set module-uris)]
     (doseq [module modules]
       (let [uri       (:uri module)
             generator (get module-generators uri)]
         (when (and generator (contains? allowed uri))
           ((:generate generator) module element))))
     element))
  ([modules ^Element element module-uris module-generators]
   (let [allowed (set module-uris)]
     (doseq [module modules]
       (let [uri          (:uri module)
             generator    (get module-generators uri)
             ^clojure.lang.IFn generate-fn
             (if (map? generator) (:generate generator) generator)]
         (when (and generate-fn (contains? allowed uri))
           (generate-fn module element))))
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
