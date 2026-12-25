(ns buran.format.modules-test
  (:require [buran.format.model :as model]
            [buran.format.modules :as modules]
            [clojure.test :refer :all])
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