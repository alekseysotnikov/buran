;; Portions of this namespace are ported from ROME 2.2.0
;; (https://github.com/rometools/rome), licensed under the Apache License, Version 2.0.
;; See THIRD_PARTY_NOTICES.md for the notice and license text.
(ns buran.format.jdom
  "Generic Hiccup/JDOM2 conversion and JDOM2 tree primitives."
  (:import [java.util Locale]
           [org.jdom2 Attribute Comment Element Namespace Parent Text]))

(when-not (System/getProperty "org.graalvm.nativeimage.imagecode")
  (set! *warn-on-reflection* true))

(def ^:private xml-namespace-uri "http://www.w3.org/XML/1998/namespace")

(defn- invalid-hiccup
  [message data]
  (throw (ex-info message (assoc data :type :buran.data/invalid-hiccup))))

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

(defn foreign-markup->hiccup
  "Convert JDOM2 foreign-markup content nodes to a vector of Hiccup forms.

  Returns nil when there are no nodes."
  [nodes]
  (when-let [items (seq nodes)]
    (mapv #(jdom2->hiccup % {"xml" (Namespace/getNamespace "xml" xml-namespace-uri)}) items)))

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
            ^String tag-name (name tag)
            ^Namespace elem-ns (if tag-prefix
                                 (let [ns (get ns-ctx tag-prefix)]
                                   (if (or (nil? ns) (= Namespace/NO_NAMESPACE ns))
                                     (invalid-hiccup "Unknown namespace prefix for tag"
                                                     {:form form :prefix tag-prefix})
                                     ns))
                                 (or (get ns-ctx "")
                                     Namespace/NO_NAMESPACE))
            ^Element elem (Element. tag-name elem-ns)]
        (doseq [[k uri] xmlns-attrs]
          (when (seq uri)
            (let [prefix (if (= k :xmlns) "" (name k))
                  ns     (Namespace/getNamespace prefix uri)]
              (when-not (some #(= ns %) (.getAdditionalNamespaces elem))
                (.addNamespaceDeclaration elem ns)))))
        (doseq [[k v] regular-attrs]
          (let [^String attr-name (name k)
                ^String attr-value v]
            (if-let [prefix (namespace k)]
              (let [^Namespace ns (get ns-ctx prefix)]
                (if (or (nil? ns) (= Namespace/NO_NAMESPACE ns))
                  (invalid-hiccup "Unknown namespace prefix for attribute"
                                  {:form form :attribute k :prefix prefix})
                  (.setAttribute elem (Attribute. attr-name attr-value ns))))
              (.setAttribute elem attr-name attr-value))))
        (doseq [kid kids]
          (cond
            (string? kid)
            (let [^String text kid
                  ^org.jdom2.Content child (Text. text)]
              (.addContent elem child))

            (vector? kid)
            (let [^org.jdom2.Content child (hiccup->jdom2 kid ns-ctx)]
              (.addContent elem child))

            :else
            (invalid-hiccup "Hiccup child must be a string or form"
                            {:form form :child kid})))
        elem))))

(defn foreign-markup->jdom2
  "Convert a vector of Hiccup foreign-markup forms to JDOM2 Elements.

  Returns nil for nil or empty foreign markup."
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

(defn foreign-markup->jdom
  "Convert Hiccup foreign markup to JDOM2 elements, returning [] when absent."
  [foreign-markup]
  (or (foreign-markup->jdom2 foreign-markup) []))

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

(defn distinct-namespaces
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
