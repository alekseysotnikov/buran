(ns buran.format.modules-test
  (:require [buran.format.model :as model]
            [buran.format.modules :as modules]
            [clojure.test :refer :all]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop])
  (:import [java.util Locale]
           [org.jdom2 Element Namespace]))

(deftest parse-modules-uses-explicit-parser-table-and-order
  (let [root  (Element. "root")
        one   (Namespace/getNamespace "one" "urn:one")
        two   (Namespace/getNamespace "two" "urn:two")
        _     (.addContent root (Element. "one" one))
        _     (.addContent root (Element. "two" two))
        calls (atom [])
        parsers
        {"urn:one"
         (fn [^Element r locale]
           (swap! calls conj [:one (.getName (.getChild r "one" one)) locale])
           {:uri "urn:one"})
         "urn:two"
         (fn [^Element r locale]
           (swap! calls conj [:two (.getName (.getChild r "two" two)) locale])
           {:uri "urn:two"})}]
    (is (= [{:uri "urn:two"} {:uri "urn:one"}]
           (modules/parse-modules root
                                  ["urn:two" "urn:missing" "urn:one"]
                                  Locale/US
                                  parsers)))
    (is (= [[:two "two" Locale/US] [:one "one" Locale/US]]
           @calls))))

(deftest generate-modules-uses-explicit-generator-table-and-selection
  (let [element    (Element. "root")
        calls      (atom [])
        make-gen   (fn [label]
                     {:uri        (str "urn:" label)
                      :namespaces []
                      :generate   (fn [module ^Element el]
                                    (swap! calls conj [label (:uri module)])
                                    (.addContent el (Element. (str "gen-" label)))
                                    el)})
        generators {"urn:one" (make-gen "one")
                    "urn:two" (make-gen "two")}
        modules    [{:uri "urn:one"}
                    {:uri "urn:missing"}
                    {:uri "urn:two"}
                    {:uri "urn:one"}]]
    (is (identical? element
                    (modules/generate-modules modules element
                                              ["urn:two" "urn:one"]
                                              generators)))
    (is (= [["one" "urn:one"] ["two" "urn:two"] ["one" "urn:one"]]
           @calls))
    (is (= ["gen-one" "gen-two" "gen-one"]
           (mapv #(.getName ^Element %)
                 (.getChildren element))))))

(def ^:private dispatch-uris
  ["urn:module:a" "urn:module:b" "urn:module:c" "urn:module:d"])

(def ^:private dispatch-uri-gen
  (gen/elements dispatch-uris))

(defspec parse-modules-arbitrary-table-property 100
  (prop/for-all [present     (gen/vector dispatch-uri-gen 0 8)
                 requested   (gen/vector dispatch-uri-gen 0 8)
                 parser-uris (gen/vector dispatch-uri-gen 0 4)
                 locale      (gen/elements [Locale/US Locale/ITALIAN])]
                (let [root (Element. "root")]
                  (doseq [uri present]
                    (.addContent root (Element. "item" (Namespace/getNamespace uri))))
                  (let [present-set (set present)
                        parser-set  (set parser-uris)
                        calls       (atom [])
                        parsers     (into {}
                                          (for [uri parser-set]
                                            [uri (fn [^Element r ^Locale loc]
                                                   (swap! calls conj [uri (.getName r) loc])
                                                   {:uri uri
                                                    :root-identical? (identical? r root)
                                                    :locale loc})]))
                        result      (modules/parse-modules root requested locale parsers)
                        expected-uris (filter (fn [uri]
                                                (and (contains? present-set uri)
                                                     (contains? parser-set uri)))
                                              requested)
                        expected-result (mapv (fn [uri]
                                                {:uri uri
                                                 :root-identical? true
                                                 :locale locale})
                                              expected-uris)
                        expected-calls  (mapv (fn [uri] [uri "root" locale])
                                              expected-uris)]
                    (and (= expected-result (vec result))
                         (= expected-calls @calls))))))

(defspec generate-modules-arbitrary-table-property 100
  (prop/for-all [module-uris (gen/vector dispatch-uri-gen 0 8)
                 allowed-uris (gen/vector dispatch-uri-gen 0 8)
                 generator-specs
                 (gen/vector
                  (gen/let [uri dispatch-uri-gen
                            descriptor? gen/boolean]
                    [uri descriptor?])
                  0 5)]
                (let [table-spec (into {} (map (fn [[uri descriptor?]]
                                                 [uri descriptor?]))
                                       generator-specs)
                      calls      (atom [])
                      make-fn    (fn [uri]
                                   (fn [module ^Element element]
                                     (swap! calls conj [uri (:n module)])
                                     (.addContent element (Element. (str "gen-" (subs uri (count "urn:module:")))))
                                     element))
                      generators (into {}
                                       (for [[uri descriptor?] table-spec
                                             :let [f (make-fn uri)]]
                                         [uri (if descriptor?
                                                {:uri        uri
                                                 :namespaces []
                                                 :generate   f}
                                                f)]))
                      modules    (vec (map-indexed (fn [i uri] {:uri uri :n i})
                                                   module-uris))
                      element    (Element. "root")
                      result     (modules/generate-modules modules element
                                                           allowed-uris generators)
                      allowed-set (set allowed-uris)
                      expected-calls (vec
                                      (for [module modules
                                            :when (and (contains? allowed-set (:uri module))
                                                       (contains? table-spec (:uri module)))]
                                        [(:uri module) (:n module)]))
                      expected-children (mapv (fn [[uri _]]
                                                (str "gen-" (subs uri (count "urn:module:"))))
                                              expected-calls)
                      actual-children   (mapv (fn [^Element child] (.getName child))
                                              (.getChildren element))]
                  (and (identical? element result)
                       (= expected-calls @calls)
                       (= expected-children actual-children)))))

(deftest built-in-module-policy-tables
  (testing "built-in module parser table follows the requested URI order"
    (let [root (Element. "root")
          dc   (Namespace/getNamespace "dc" "http://purl.org/dc/elements/1.1/")
          title (Element. "title" dc)]
      (.setText title "Title")
      (.addContent root title)
      (let [parsed (modules/parse-modules
                    root
                    ["http://purl.org/dc/elements/1.1/"]
                    Locale/US)]
        (is (= 1 (count parsed)))
        (is (= "http://purl.org/dc/elements/1.1/" (:uri (first parsed))))
        (is (= ["Title"] (:titles (first parsed)))))))
  (testing "built-in module generator table emits modules in input order"
    (let [element (Element. "root")
          dc      (assoc (model/new-dc-module) :titles ["Title"])]
      (is (identical? element
                      (modules/generate-modules
                       [dc]
                       element
                       ["http://purl.org/dc/elements/1.1/"])))
      (is (= "title"
             (.getName ^Element (first (.getChildren element))))))))