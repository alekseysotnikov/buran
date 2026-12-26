(ns buran.data-test
  (:require [buran.data :as data]
            [buran.xml :as xml]
            [clojure.test :refer :all]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop])
  (:import [org.jdom2 Element]))

(defn- invalid-hiccup-data [f]
  (try
    (f)
    nil
    (catch clojure.lang.ExceptionInfo e
      (when (= :buran.data/invalid-hiccup (:type (ex-data e)))
        {:message (.getMessage e)
         :data    (ex-data e)}))))

(deftest foreign-markup-jdom2-to-hiccup
  (let [doc    (xml/parse (str "<root xmlns=\"urn:r\" xmlns:w=\"urn:w\" xmlns:xlink=\"http://www.w3.org/1999/xlink\">"
                               "<w:block w:a=\"1\">before<w:child>inside</w:child>"
                               "after<!-- note --><![CDATA[cdata<text>]]>"
                               "<link xlink:href=\"http://example.com\" />"
                               "</w:block>"
                               "<plain>text  space\n</plain>"
                               "</root>"))
        markup (data/foreign-markup->hiccup (.getContent (.getRootElement doc)))]
    (is (= [[:w/block {:w/a "1" :xmlns/w "urn:w"}
             "before"
             [:w/child {} "inside"]
             "after"
             [:!-- " note "]
             "cdata<text>"
             [:link {:xlink/href "http://example.com" :xmlns "urn:r" :xmlns/xlink "http://www.w3.org/1999/xlink"}]]
            [:plain {:xmlns "urn:r"} "text  space\n"]]
           markup))))

(deftest foreign-markup-hiccup-to-jdom2
  (testing "Hiccup forms convert to JDOM2 elements and round-trip"
    (let [forms [[:foo/block {:xmlns/foo "urn:foo" :foo/a "1"}
                  "before"
                  [:foo/child {} "inside"]
                  "after"
                  [:!-- " note "]
                  "tail"]]
          elems (data/foreign-markup->jdom2 forms)]
      (is (= 1 (count elems)))
      (is (instance? Element (first elems)))
      (is (= forms (data/foreign-markup->hiccup elems)))))
  (testing "nil and empty vectors mean no foreign markup"
    (is (nil? (data/foreign-markup->jdom2 nil)))
    (is (nil? (data/foreign-markup->jdom2 []))))
  (testing "nil and empty nodes convert to nil"
    (is (nil? (data/foreign-markup->hiccup nil)))
    (is (nil? (data/foreign-markup->hiccup []))))
  (testing "attribute values are coerced and nil omitted"
    (let [elems (data/foreign-markup->jdom2
                 [[:plain {:a nil :b 1 :c true :d false :e :kw :f 'sym :g \x} "text"]])]
      (is (= [[:plain {:b "1" :c "true" :d "false" :e ":kw" :f "sym" :g "x"} "text"]]
             (data/foreign-markup->hiccup elems))))))

(deftest foreign-markup-validation
  (doseq [[label form expected-message]
          [["non-vector markup" "nope"
            "foreign-markup must be a vector of Hiccup forms"]
           ["top-level comment" [[:!-- "comment"]]
            "Top-level foreign-markup forms must be elements"]
           ["scalar child" [[:plain {} :bad]]
            "Hiccup child must be a string or form"]
           ["non-keyword tag" [["plain" {} "text"]]
            "Hiccup tag must be a keyword"]
           ["invalid attribute value" [[:plain {:x [1 2]}]]
            "Hiccup attribute value must be a scalar or nil"]
           ["non-keyword attribute" [[:plain {"x" "v"}]]
            "Hiccup attribute key must be a keyword"]
           ["unknown tag prefix" [[:foo/block {} "text"]]
            "Unknown namespace prefix for tag"]
           ["unknown attribute prefix" [[:plain {:foo/a "v"}]]
            "Unknown namespace prefix for attribute"]]]
    (let [result (invalid-hiccup-data
                  #(data/foreign-markup->jdom2 form))]
      (is (some? result) label)
      (is (= expected-message (:message result)) label))))

(deftest foreign-markup-comment-validation
  (is (some? (invalid-hiccup-data
              #(data/foreign-markup->jdom2 [[:plain {} [:!-- "a" "b"]]])))))

(deftest rss-description-helper
  (is (= "" (data/rss-description {:feed-type "rss_2.0" :description nil})))
  (is (= "" (data/rss-description {:feed-type "rss_0.9" :description nil})))
  (is (= "desc" (data/rss-description {:feed-type "rss_2.0" :description "desc"})))
  (is (nil? (data/rss-description {:feed-type "atom_1.0" :description nil})))
  (is (nil? (data/rss-description {:feed-type nil :description nil})))
  (is (= false (data/rss-description {:feed-type "rss_2.0" :description false}))))

(deftest legacy-atom-link-helper
  (let [links [{:rel "self" :href "https://example.com/self"}
               {:rel "alternate" :href "https://example.com/alt"}
               {:href "https://example.com/blank"}]]
    (is (= "https://example.com/alt" (data/legacy-atom-link links)))
    (is (= "https://example.com/blank"
           (data/legacy-atom-link [{:rel "" :href "https://example.com/blank"}
                                   {:rel "alternate" :href "https://example.com/alt"}])))
    (is (nil? (data/legacy-atom-link [{:rel "self" :href "https://example.com/self"}])))
    (is (nil? (data/legacy-atom-link nil)))))

(def ^:private text-samples
  ["alpha" "beta & gamma" "x < y > z" "line1\nline2"
   "cdata <raw> & ]]>" " padded "])

(def ^:private comment-samples
  [" note " "cdata-ish <&>" "multi\nline" "comment"])

(defn- random-choice [^java.util.Random r xs]
  (nth xs (.nextInt r (count xs))))

(defn- random-attrs [^java.util.Random r prefixes]
  (let [prefix-choices (conj (vec prefixes) nil)
        attr-count     (.nextInt r 4)]
    (into {}
          (for [i (range attr-count)]
            (let [prefix (random-choice r prefix-choices)
                  local  (str "attr" i)
                  k      (if prefix
                           (keyword prefix local)
                           (keyword local))]
              [k (random-choice r ["v1" "a&b" "123" "true" "x < y"])])))))

(defn- random-element
  ([^java.util.Random r prefixes depth]
   (random-element r prefixes depth {}))
  ([^java.util.Random r prefixes depth base-attrs]
   (let [prefix-choice (conj (vec prefixes) nil)
         prefix        (random-choice r prefix-choice)
         local-name    (random-choice r ["item" "entry" "node"])
         tag           (if prefix
                         (keyword prefix local-name)
                         (keyword local-name))
         attrs         (merge base-attrs (random-attrs r prefixes))
         child-count   (.nextInt r 4)
         children      (vec
                        (for [_ (range child-count)]
                          (let [kind (.nextInt r 3)]
                            (cond
                              (= kind 0) (random-choice r text-samples)
                              (= kind 1) [:!-- (random-choice r comment-samples)]
                              (pos? depth) (random-element r prefixes (dec depth))
                              :else (random-choice r text-samples)))))]
     (into [tag attrs] children))))

(defn- random-markup-form [^java.util.Random r]
  (let [decls (into {}
                    (remove nil?
                            [(when (.nextBoolean r) ["foo" "urn:foo"])
                             (when (.nextBoolean r) ["bar" "urn:bar"])]))
        prefixes (vec (remove #(= "" %) (keys decls)))
        decl-attrs (into {}
                         (map (fn [[prefix uri]]
                                [(if (empty? prefix)
                                   :xmlns
                                   (keyword "xmlns" prefix))
                                 uri]))
                         decls)]
    [prefixes decl-attrs]))

(defn- generated-markup-cases []
  (for [seed (range 200)]
    (let [r (java.util.Random. (long seed))
          [prefixes decl-attrs] (random-markup-form r)]
      [(random-element r prefixes 2 decl-attrs)])))

(deftest foreign-markup-property-round-trips
  (doseq [[i forms] (map-indexed vector (generated-markup-cases))]
    (let [elems  (data/foreign-markup->jdom2 forms)
          hiccup (data/foreign-markup->hiccup elems)
          elems2 (data/foreign-markup->jdom2 hiccup)]
      (is (= forms hiccup) (str "case " i " Hiccup->JDOM->Hiccup"))
      (is (= hiccup (data/foreign-markup->hiccup elems2))
          (str "case " i " second round-trip")))))

(deftest foreign-markup-cdata-round-trip
  (let [elem (Element. "p")]
    (.addContent elem (org.jdom2.CDATA. "<raw> & text"))
    (let [forms  (data/foreign-markup->hiccup [elem])
          elems  (data/foreign-markup->jdom2 forms)]
      (is (= [[:p {} "<raw> & text"]] forms))
      (is (= forms (data/foreign-markup->hiccup elems))))))

(def ^:private markup-xml-namespace-uri
  "http://www.w3.org/XML/1998/namespace")
(def ^:private markup-prefixes ["a" "b" "c"])
(def ^:private markup-prefix-uris
  {"a" "urn:a" "b" "urn:b" "c" "urn:c"})
(def ^:private markup-names ["root" "item" "node" "entry"])
(def ^:private markup-attr-values ["" "v" "a&b" "x < y" " padded "])
(def ^:private markup-text-values ["text" "a&b" "x < y" " padded " "line1\nline2"])
(def ^:private markup-comment-values [" note " "cdata <&>" "multi\nline" "comment"])

(defn- markup-decl-key [prefix]
  (if (empty? prefix)
    :xmlns
    (keyword "xmlns" prefix)))

(defn- markup-declarations-gen [ctx]
  (gen/fmap
   (fn [prefixes]
     (reduce (fn [decls prefix]
               (let [uri (get markup-prefix-uris prefix)]
                 (if (= uri (get ctx prefix))
                   decls
                   (assoc decls prefix uri))))
             {}
             (distinct prefixes)))
   (gen/vector (gen/elements markup-prefixes) 0 3)))

(defn- markup-tag-gen [ctx]
  (let [prefixes (vec (remove (fn [prefix]
                                (or (empty? prefix)
                                    (= "xml" prefix)
                                    (empty? (get ctx prefix))))
                              (keys ctx)))]
    (gen/let [prefix (gen/elements (conj prefixes nil))
              local-name (gen/elements markup-names)]
      (if prefix
        (keyword prefix local-name)
        (keyword local-name)))))

(defn- markup-attr-key-gen [ctx]
  (let [prefixes (vec (remove (fn [prefix]
                                (or (empty? prefix)
                                    (= "xml" prefix)
                                    (empty? (get ctx prefix))))
                              (keys ctx)))]
    (gen/let [prefix (gen/elements (conj prefixes nil))
              local-name (gen/elements ["attr0" "attr1" "attr2" "lang" "href"])]
      (if prefix
        (keyword prefix local-name)
        (keyword local-name)))))

(defn- markup-attrs-gen [ctx]
  (gen/fmap
   (fn [entries] (into {} entries))
   (gen/vector
    (gen/let [k (markup-attr-key-gen ctx)
              v (gen/elements markup-attr-values)]
      [k v])
    0 3)))

(def ^:private markup-text-child-gen
  (gen/elements markup-text-values))

(def ^:private markup-comment-child-gen
  (gen/fmap (fn [text] [:!-- text])
            (gen/elements markup-comment-values)))

(defn- markup-element-gen [ctx depth]
  (gen/bind
   (markup-declarations-gen ctx)
   (fn [decls]
     (let [ctx (merge ctx decls)]
       (gen/let [tag     (markup-tag-gen ctx)
                 attrs   (markup-attrs-gen ctx)
                 children
                 (if (pos? depth)
                   (gen/vector
                    (gen/one-of [markup-text-child-gen
                                 markup-comment-child-gen
                                 (markup-element-gen ctx (dec depth))])
                    0 3)
                   (gen/vector
                    (gen/one-of [markup-text-child-gen markup-comment-child-gen])
                    0 3))]
         (into [tag (merge attrs (into {}
                                       (map (fn [[prefix uri]]
                                              [(markup-decl-key prefix) uri]))
                                       decls))]
               children))))))

(def ^:private markup-forms-gen
  (gen/vector (markup-element-gen {"xml" markup-xml-namespace-uri} 2) 1 4))

(defspec foreign-markup-round-trip-property 100
  (prop/for-all [forms markup-forms-gen]
                (let [elements  (data/foreign-markup->jdom2 forms)
                      hiccup    (data/foreign-markup->hiccup elements)
                      elements2 (data/foreign-markup->jdom2 hiccup)]
                  (and (= forms hiccup)
                       (= hiccup (data/foreign-markup->hiccup elements2))))))
