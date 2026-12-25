(ns buran.format.primitives-test
  (:require [buran.format.primitives :as primitives]
            [clojure.test :refer :all])
  (:import [org.jdom2 Document Element ProcessingInstruction]))

(deftest style-sheet-contract
  (let [document (Document. (Element. "root"))]
    (is (nil? (primitives/style-sheet document)))
    (.addContent document
                 (ProcessingInstruction. "xml-stylesheet"
                                         "type=\"text/css\" href=\"feed.css\""))
    (is (nil? (primitives/style-sheet document)))
    (.addContent document
                 (ProcessingInstruction. "xml-stylesheet"
                                         "type=\"text/xsl\" href=\"feed.xsl\""))
    (is (= "feed.xsl" (primitives/style-sheet document)))
    (.addContent document
                 (ProcessingInstruction. "xml-stylesheet"
                                         "type=\"text/xsl\" href=\"other.xsl\""))
    (is (= "feed.xsl" (primitives/style-sheet document)))))

(deftest parse-int-contract
  (is (nil? (primitives/parse-int nil)))
  (is (= 42 (primitives/parse-int " 42 ")))
  (is (instance? Integer (primitives/parse-int "42")))
  (is (nil? (primitives/parse-int "")))
  (is (nil? (primitives/parse-int "not-a-number")))
  (is (nil? (primitives/parse-int "2147483648"))))

(deftest parse-long-or-contract
  (is (identical? :fallback (primitives/parse-long-or nil :fallback)))
  (is (identical? :fallback (primitives/parse-long-or "not-a-number" :fallback)))
  (is (identical? :fallback (primitives/parse-long-or "999999999999999999999" :fallback)))
  (is (= 42 (primitives/parse-long-or " 42 " 0)))
  (is (instance? Long (primitives/parse-long-or "42" 0)))
  (is (nil? (primitives/parse-long-or "not-a-number" nil))))
