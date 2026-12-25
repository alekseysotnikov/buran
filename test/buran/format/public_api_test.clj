(ns buran.format.public-api-test
  (:require [buran.core :as core]
            [buran.data :as data]
            [buran.date :as date]
            [buran.format :as format]
            [buran.format.atom :as atom]
            [buran.format.common :as common]
            [buran.format.jdom :as jdom]
            [buran.format.model :as model]
            [buran.format.modules :as modules]
            [buran.format.rss :as rss]
            [buran.format.runtime :as runtime]
            [buran.output :as output]
            [buran.xml :as xml]
            [buran.xml.config :as config]
            [clojure.test :refer :all])
  (:import [org.jdom2 Element Namespace]))

(def ^:private common-public-vars
  '[dc-uri sy-uri
    new-rss-channel new-rss-image new-rss-guid new-rss-enclosure
    new-rss-category new-rss-cloud new-rss-text-input new-rss-source
    new-rss-description new-rss-content new-rss-item
    new-synd-content new-synd-link new-synd-person new-synd-category
    new-synd-image new-synd-enclosure new-synd-feed new-synd-entry
    new-dc-module new-sy-module copy-date normalize-uri clone-modules
    get-module get-dc-module get-sy-module get-in-dc-value
    set-sy-update-period
    parse-dc-module parse-sy-module parse-modules extract-foreign-markup
    generate-simple-element generate-dc-module generate-sy-module
    get-module-generator all-module-namespaces
    generate-module-namespace-defs generate-modules
    generate-feed-modules generate-item-modules generate-person-modules
    generate-foreign-markup check-length check-not-null-and-length
    purge-unused-namespace-declarations
    set-synd-categories buran->synd synd->buran rss-wire->synd
    wire->buran synd->wire buran->wire])

(def ^:private data-public-vars
  '[foreign-markup->hiccup foreign-markup->jdom2
    legacy-atom-link rss-description])

(def ^:private common-alias-targets
  '{dc-uri                     [buran.format.model dc-uri]
    sy-uri                     [buran.format.model sy-uri]
    new-rss-channel            [buran.format.model new-rss-channel]
    new-rss-image              [buran.format.model new-rss-image]
    new-rss-guid               [buran.format.model new-rss-guid]
    new-rss-enclosure          [buran.format.model new-rss-enclosure]
    new-rss-category           [buran.format.model new-rss-category]
    new-rss-cloud              [buran.format.model new-rss-cloud]
    new-rss-text-input         [buran.format.model new-rss-text-input]
    new-rss-source             [buran.format.model new-rss-source]
    new-rss-description        [buran.format.model new-rss-description]
    new-rss-content            [buran.format.model new-rss-content]
    new-rss-item               [buran.format.model new-rss-item]
    new-synd-content           [buran.format.model new-synd-content]
    new-synd-link              [buran.format.model new-synd-link]
    new-synd-person            [buran.format.model new-synd-person]
    new-synd-category          [buran.format.model new-synd-category]
    new-synd-image             [buran.format.model new-synd-image]
    new-synd-enclosure         [buran.format.model new-synd-enclosure]
    new-synd-feed              [buran.format.model new-synd-feed]
    new-synd-entry             [buran.format.model new-synd-entry]
    new-dc-module              [buran.format.model new-dc-module]
    new-sy-module              [buran.format.model new-sy-module]
    copy-date                  [buran.format.model copy-date]
    normalize-uri              [buran.format.model normalize-uri]
    clone-modules              [buran.format.model clone-modules]
    get-module                 [buran.format.model get-module]
    get-dc-module              [buran.format.model get-dc-module]
    get-sy-module              [buran.format.model get-sy-module]
    get-in-dc-value            [buran.format.model get-in-dc-value]
    set-sy-update-period       [buran.format.model set-sy-update-period]
    set-synd-categories        [buran.format.model set-synd-categories]
    parse-dc-module            [buran.format.modules parse-dc-module]
    parse-sy-module            [buran.format.modules parse-sy-module]
    parse-modules              [buran.format.modules parse-modules]
    extract-foreign-markup     [buran.format.jdom extract-foreign-markup]
    generate-simple-element    [buran.format.jdom generate-simple-element]
    generate-dc-module         [buran.format.modules generate-dc-module]
    generate-sy-module         [buran.format.modules generate-sy-module]
    get-module-generator       [buran.format.modules get-module-generator]
    all-module-namespaces      [buran.format.modules all-module-namespaces]
    generate-module-namespace-defs [buran.format.modules generate-module-namespace-defs]
    generate-modules           [buran.format.modules generate-modules]
    generate-feed-modules      [buran.format.modules generate-feed-modules]
    generate-item-modules      [buran.format.modules generate-item-modules]
    generate-person-modules    [buran.format.modules generate-person-modules]
    generate-foreign-markup    [buran.format.jdom generate-foreign-markup]
    check-length               [buran.format.jdom check-length]
    check-not-null-and-length  [buran.format.jdom check-not-null-and-length]
    purge-unused-namespace-declarations [buran.format.jdom purge-unused-namespace-declarations]
    buran->synd                [buran.format.model buran->synd]
    synd->buran                [buran.format.model synd->buran]
    rss-wire->synd             [buran.format.model rss-wire->synd]
    wire->buran                [buran.format.model wire->buran]
    synd->wire                 [buran.format.model synd->wire]
    buran->wire                [buran.format.model buran->wire]})

(def ^:private expected-function-arities
  '{buran.core
    {combine-feeds      [[1 true]]
     consume            [[1 false]]
     consume-http       [[1 false]]
     filter-entries     [[2 false]]
     produce            [[1 false]]
     shrink             [[1 false]]
     sort-entries-by    [[2 false] [3 false]]
     with-exception     [[1 true]]}
    buran.date
    {format-rfc822       [[2 false] [3 false]]
     format-w3c-date-time [[2 false] [3 false]]
     parse-date          [[2 false] [3 false]]
     parse-rfc822        [[2 false] [3 false]]
     parse-w3c-date-time [[2 false] [3 false]]}
    buran.format
    {detect-feed-type    [[1 false]]
     generate            [[1 false]]
     parse               [[1 false] [2 false]]}
    buran.format.atom
    {generate-atom03     [[1 false]]
     generate-atom10     [[1 false]]
     parse-atom03        [[2 false]]
     parse-atom10        [[2 false]]}
    buran.format.jdom
    {check-length                         [[5 false] [6 false]]
     check-not-null-and-length            [[5 false] [6 false]]
     distinct-namespaces                  [[1 false]]
     extract-foreign-markup               [[3 false]]
     foreign-markup->hiccup               [[1 false]]
     foreign-markup->jdom                 [[1 false]]
     foreign-markup->jdom2                [[1 false]]
     generate-foreign-markup              [[2 false]]
     generate-simple-element              [[3 false]]
     purge-unused-namespace-declarations  [[1 false]]}
    buran.format.model
    {alternate-link?      [[1 false]]
     buran->synd          [[1 false]]
     buran->wire          [[1 false]]
     clone-modules        [[1 false]]
     copy-date            [[1 false]]
     dc-first-value       [[2 false] [3 false]]
     get-dc-module        [[1 false]]
     get-in-dc-value      [[2 false]]
     get-module           [[2 false]]
     get-sy-module        [[1 false]]
     legacy-atom-link     [[1 false]]
     new-dc-module        [[0 false]]
     new-rss-category     [[0 false]]
     new-rss-channel      [[0 false] [1 false]]
     new-rss-cloud        [[0 false]]
     new-rss-content      [[0 false]]
     new-rss-description  [[0 false]]
     new-rss-enclosure    [[0 false]]
     new-rss-guid         [[0 false]]
     new-rss-image        [[0 false]]
     new-rss-item         [[0 false]]
     new-rss-source       [[0 false]]
     new-rss-text-input   [[0 false]]
     new-sy-module        [[0 false]]
     new-synd-category    [[0 false]]
     new-synd-content     [[0 false] [1 false] [2 false] [3 false]]
     new-synd-enclosure   [[0 false]]
     new-synd-entry       [[0 false]]
     new-synd-feed        [[0 false]]
     new-synd-image       [[0 false]]
     new-synd-link        [[0 false]]
     new-synd-person      [[0 false]]
     normalize-uri        [[1 false]]
     rss-description      [[1 false]]
     rss-wire->synd       [[1 false]]
     set-dc-list          [[3 false]]
     set-dc-single        [[3 false]]
     set-sy-update-period [[2 false]]
     set-synd-categories  [[2 false]]
     synd->buran          [[1 false]]
     synd->wire           [[1 false]]
     update-dc-module     [[2 false]]
     wire->buran          [[1 false]]}
    buran.format.modules
    {all-module-namespaces           [[0 false] [1 false] [2 false]]
     generate-dc-module              [[2 false]]
     generate-feed-modules           [[2 false] [3 false]]
     generate-item-modules           [[2 false] [3 false]]
     generate-module-namespace-defs  [[1 false] [2 false] [3 false]]
     generate-modules                [[2 false] [3 false] [4 false]]
     generate-person-modules         [[2 false] [3 false]]
     generate-sy-module              [[2 false]]
     get-module-generator            [[1 false] [2 false]]
     parse-dc-module                 [[2 false]]
     parse-modules                   [[3 false] [4 false]]
     parse-sy-module                 [[2 false]]}
    buran.format.rss
    {generate-rss090 [[1 false]]
     generate-rss091n [[1 false]]
     generate-rss091u [[1 false]]
     generate-rss092 [[1 false]]
     generate-rss093 [[1 false]]
     generate-rss094 [[1 false]]
     generate-rss10 [[1 false]]
     generate-rss20 [[1 false]]
     parse-rss090 [[2 false]]
     parse-rss091n [[2 false]]
     parse-rss091u [[2 false]]
     parse-rss092 [[2 false]]
     parse-rss093 [[2 false]]
     parse-rss094 [[2 false]]
     parse-rss10 [[2 false]]
     parse-rss20 [[2 false]]
     parse-rss20-wns [[2 false]]}
    buran.format.runtime
    {generator-fn [[2 false]]}
    buran.output
    {->element-walker  [[5 false]]
     ->text-walker     [[9 false]]
     output            [[1 false] [2 false]]
     prepend-style-sheet [[2 false]]}
    buran.xml
    {http-stream-reader  [[4 false]]
     input-stream-reader [[1 false] [3 false]]
     parse               [[1 false] [2 false]]
     parse-error         [[1 false] [2 false]]}
    buran.xml.config
    {configured-max-namespaces [[0 false] [1 false]]}})

(def ^:private expected-value-vars
  {'buran.format
   {'feed-type-detectors vector?
    'feed-type-generators map?}
   'buran.format.model
   {'dc-uri #(= "http://purl.org/dc/elements/1.1/" %)
    'sy-uri #(= "http://purl.org/rss/1.0/modules/syndication/" %)}
   'buran.format.runtime
   {'parser-dispatch map?
    'generator-dispatch map?}
   'buran.xml.config
   {'max-namespaces-property #(= "xml.namespaces.max" %)}})

(defn- arity-signature [args]
  [(count (take-while #(not= '& %) args))
   (boolean (some #{'&} args))])

(deftest common-public-vars-preserved
  (doseq [sym common-public-vars]
    (is (some? (ns-resolve 'buran.format.common sym))
        (str "missing public var buran.format.common/" sym))))

(deftest data-public-vars-preserved
  (doseq [sym data-public-vars]
    (is (some? (ns-resolve 'buran.data sym))
        (str "missing public var buran.data/" sym))))

(deftest public-facades-use-direct-var-aliases
  (is (identical? common/new-rss-channel model/new-rss-channel))
  (is (identical? common/buran->synd model/buran->synd))
  (is (identical? common/parse-modules modules/parse-modules))
  (is (identical? common/generate-modules modules/generate-modules))
  (is (identical? common/generate-simple-element jdom/generate-simple-element))
  (is (identical? common/extract-foreign-markup jdom/extract-foreign-markup))
  (is (identical? data/foreign-markup->hiccup jdom/foreign-markup->hiccup))
  (is (identical? data/foreign-markup->jdom2 jdom/foreign-markup->jdom2))
  (is (identical? data/legacy-atom-link model/legacy-atom-link))
  (is (identical? data/rss-description model/rss-description)))

(deftest common-facade-aliases-are-direct-var-aliases
  (is (= (set common-public-vars) (set (keys common-alias-targets))))
  (doseq [[sym [target-ns target-sym]] common-alias-targets]
    (let [common-var (ns-resolve 'buran.format.common sym)
          target-var (ns-resolve target-ns target-sym)]
      (is (some? common-var) (str "missing buran.format.common/" sym))
      (is (some? target-var) (str "missing " target-ns "/" target-sym))
      (when (and common-var target-var)
        (is (identical? @common-var @target-var)
            (str "buran.format.common/" sym " must alias "
                 target-ns "/" target-sym))))))

(deftest public-function-arities-characterized
  (doseq [[ns-sym vars] expected-function-arities
          [sym expected] vars]
    (let [v (ns-resolve ns-sym sym)]
      (is (var? v) (str "missing public var " ns-sym "/" sym))
      (when (var? v)
        (is (not (:private (meta v)))
            (str ns-sym "/" sym " must remain public"))
        (is (= expected (mapv arity-signature (:arglists (meta v))))
            (str ns-sym "/" sym " arities changed: "
                 (pr-str (:arglists (meta v)))))))))

(deftest public-value-vars-characterized
  (doseq [[ns-sym vars] expected-value-vars
          [sym pred] vars]
    (let [v (ns-resolve ns-sym sym)]
      (is (var? v) (str "missing public var " ns-sym "/" sym))
      (when (var? v)
        (is (not (:private (meta v)))
            (str ns-sym "/" sym " must remain public"))
        (is (nil? (:arglists (meta v)))
            (str ns-sym "/" sym " must remain a value var"))
        (is (pred @v)
            (str ns-sym "/" sym " value does not match public contract"))))))

(deftest runtime-dispatch-shape-characterized
  (is (= #{:rss090 :rss091n :rss091u :rss092 :rss093 :rss094
           :rss10 :rss20-wns :rss20 :atom10 :atom03}
         (set (keys runtime/parser-dispatch))))
  (is (= #{"rss_0.9" "rss_0.91N" "rss_0.91U" "rss_0.92"
           "rss_0.93" "rss_0.94" "rss_1.0" "rss_2.0"
           "atom_1.0" "atom_0.3"}
         (set (keys runtime/generator-dispatch))))
  (is (every? fn? (vals runtime/parser-dispatch)))
  (is (every? fn? (vals runtime/generator-dispatch)))
  (is (fn? (runtime/generator-fn 'buran.format.common 'buran->wire))))

(deftest jdom-foreign-markup-public-contract
  (is (nil? (jdom/foreign-markup->jdom2 nil)))
  (is (= [] (jdom/foreign-markup->jdom nil)))
  (is (= [] (jdom/foreign-markup->jdom [])))
  (let [forms [[:x/item {:xmlns/x "urn:x"} "text"]]
        elems (jdom/foreign-markup->jdom forms)]
    (is (= 1 (count elems)))
    (is (= forms (jdom/foreign-markup->hiccup elems)))))

(deftest jdom-simple-element-and-length-contracts
  (let [ns (Namespace/getNamespace "x" "urn:x")
        by-name (jdom/generate-simple-element "item" "value" ns)
        by-ns (jdom/generate-simple-element ns "item" "value")
        empty-element (jdom/generate-simple-element "item" nil ns)]
    (doseq [^Element element [by-name by-ns]]
      (is (= "item" (.getName element)))
      (is (= ns (.getNamespace element)))
      (is (= "value" (.getText element))))
    (is (= "item" (.getName ^Element empty-element)))
    (is (zero? (.getContentSize ^Element empty-element))))
  (let [parent (Element. "item")
        child (Element. "title")]
    (.setText child "ab")
    (.addContent parent child)
    (is (nil? (jdom/check-length "rss_2.0" parent "title" 1 5)))
    (is (nil? (jdom/check-length "rss_2.0" parent "missing" 1 5)))
    (is (thrown-with-msg?
         IllegalArgumentException
         #"Invalid rss_2\.0 feed, item titleshort of 3 length"
         (jdom/check-length "rss_2.0" parent "title" 3 5)))
    (is (thrown-with-msg?
         IllegalArgumentException
         #"Invalid rss_2\.0 feed, item titleexceeds 1 length"
         (jdom/check-length "rss_2.0" parent "title" 0 1)))
    (is (nil? (jdom/check-not-null-and-length "rss_2.0" parent "title" 1 5)))
    (is (thrown-with-msg?
         IllegalArgumentException
         #"Invalid rss_2\.0 feed, missing item missing"
         (jdom/check-not-null-and-length "rss_2.0" parent "missing" 0 -1)))))

(deftest jdom-namespace-helper-contracts
  (let [a (Namespace/getNamespace "a" "urn:shared")
        b (Namespace/getNamespace "b" "urn:shared")
        c (Namespace/getNamespace "c" "urn:other")]
    (is (= [a c] (jdom/distinct-namespaces [a b c a]))))
  (let [root   (Element. "root")
        used   (Namespace/getNamespace "used" "urn:used")
        unused (Namespace/getNamespace "unused" "urn:unused")]
    (.addNamespaceDeclaration root used)
    (.addNamespaceDeclaration root unused)
    (.addContent root (Element. "child" used))
    (is (identical? root (jdom/purge-unused-namespace-declarations root)))
    (is (= #{"used"}
           (set (map #(.getPrefix ^Namespace %)
                     (.getAdditionalNamespaces root)))))))

(deftest jdom-foreign-extraction-and-generation-contracts
  (let [root         (Element. "root")
        handled-ns   (Namespace/getNamespace "h" "urn:handled")
        module-ns    (Namespace/getNamespace "m" "urn:module")
        foreign-ns   (Namespace/getNamespace "f" "urn:foreign")
        handled      (Element. "h" handled-ns)
        module-child (Element. "m" module-ns)
        foreign-child (Element. "f" foreign-ns)]
    (.addContent root handled)
    (.addContent root module-child)
    (.addContent root foreign-child)
    (let [extracted (jdom/extract-foreign-markup root handled-ns
                                                 [{:uri "urn:module"}])]
      (is (= 1 (count extracted)))
      (is (= "f" (.getName ^Element (first extracted))))
      (is (not (identical? foreign-child (first extracted))))
      (let [target (Element. "target")]
        (is (identical? target
                        (jdom/generate-foreign-markup target extracted)))
        (is (= 1 (count (.getChildren target))))
        (is (identical? target (.getParent ^Element (first extracted))))))))

(deftest private-format-placeholders-removed
  (doseq [sym '[unimplemented-parser
                placeholder-rss-generator
                placeholder-atom-generator]]
    (is (not (contains? (ns-interns 'buran.format) sym))
        (str "unused private placeholder remains: buran.format/" sym))))
