(ns buran.format.dispatch-test
  (:require [buran.data :as data]
            [buran.format :as format]
            [buran.xml :as xml]
            [clojure.test :refer :all])
  (:import [java.util Locale]
           [org.jdom2 Document]))

(def ^:private rss-feed-types
  ["rss_0.9" "rss_0.91N" "rss_0.91U" "rss_0.92"
   "rss_0.93" "rss_0.94" "rss_1.0" "rss_2.0"])

(def ^:private all-feed-types
  (set (concat rss-feed-types ["atom_0.3" "atom_1.0"])))

(defn- document
  ([s] (document s {}))
  ([s opts]
   (xml/parse s opts)))

(deftest static-detection-vector-and-generator-map
  (is (vector? format/feed-type-detectors))
  (is (= ["rss_0.9" "rss_0.91N" "rss_0.91U" "rss_0.92"
          "rss_0.93" "rss_0.94" "rss_1.0" "rss_2.0" "rss_2.0"
          "atom_1.0" "atom_0.3"]
         (mapv #(nth % 1) format/feed-type-detectors)))
  (is (map? format/feed-type-generators))
  (is (= all-feed-types (set (keys format/feed-type-generators))))
  (is (every? fn? (vals format/feed-type-generators))))

(deftest rss-document-detection-order
  (testing "RSS 0.90 and RSS 1.0 use distinct RDF namespaces"
    (is (= "rss_0.9"
           (format/detect-feed-type
            (document
             (str "<rdf:RDF xmlns:rdf=\"http://www.w3.org/1999/02/22-rdf-syntax-ns#\" "
                  "xmlns=\"http://my.netscape.com/rdf/simple/0.9/\"><channel/></rdf:RDF>")))))
    (is (= "rss_1.0"
           (format/detect-feed-type
            (document
             (str "<rdf:RDF xmlns:rdf=\"http://www.w3.org/1999/02/22-rdf-syntax-ns#\" "
                  "xmlns=\"http://purl.org/rss/1.0/\"><channel/></rdf:RDF>"))))))

  (testing "RSS 0.91 Netscape DTD takes precedence over userland"
    (is (= "rss_0.91N"
           (format/detect-feed-type
            (document
             (str "<?xml version=\"1.0\"?>"
                  "<!DOCTYPE rss PUBLIC \"-//Netscape Communications//DTD RSS 0.91//EN\" "
                  "\"http://my.netscape.com/publish/formats/rss-0.91.dtd\">"
                  "<rss version=\"0.91\"><channel/></rss>")
             {:allow-doctypes true}))))
    (is (= "rss_0.91U"
           (format/detect-feed-type
            (document "<rss version=\"0.91\"><channel/></rss>")))))

  (testing "RSS 0.92 through 2.0 versions"
    (doseq [[version expected] [["0.92" "rss_0.92"]
                                ["0.93" "rss_0.93"]
                                ["0.94" "rss_0.94"]
                                ["2.0" "rss_2.0"]
                                [" 2.0.1 " "rss_2.0"]
                                [nil "rss_2.0"]]]
      (let [open (if version
                   (str "<rss version=\"" version "\">")
                   "<rss>")]
        (is (= expected
               (format/detect-feed-type
                (document (str open "<channel/></rss>"))))
            (str "version " (pr-str version))))))

  (testing "RSS 2.0 backend namespace is detected as rss_2.0"
    (is (= "rss_2.0"
           (format/detect-feed-type
            (document
             (str "<rss version=\"2.0\" xmlns=\"http://backend.userland.com/rss2\">"
                  "<channel/></rss>"))))))

  (testing "Atom namespaces"
    (is (= "atom_1.0"
           (format/detect-feed-type
            (document "<feed xmlns=\"http://www.w3.org/2005/Atom\"/>"))))
    (is (= "atom_0.3"
           (format/detect-feed-type
            (document "<feed xmlns=\"http://purl.org/atom/ns#\"/>"))))))

(deftest unknown-document-detection
  (is (nil? (format/detect-feed-type (document "<unknown/>")))))

(deftest parse-invalid-document-error
  (let [e (try
            (format/parse (document "<unknown/>") Locale/US)
            (catch Throwable t t))]
    (is (instance? clojure.lang.ExceptionInfo e))
    (is (= :buran/parse-error (:type (ex-data e))))
    (is (= "Invalid document" (.getMessage e)))))

(deftest generate-feed-type-errors
  (doseq [[feed expected]
          [[{} "Feed type cannot be null"]
           [{:info {:feed-type nil}} "Feed type cannot be null"]
           [{:info {:feed-type "rss_9.9"}} "Invalid feed type [rss_9.9]"]]]
    (let [e (try
              (format/generate feed)
              (catch Throwable t t))]
      (is (instance? clojure.lang.ExceptionInfo e))
      (is (= :buran/generate-error (:type (ex-data e))))
      (is (= expected (.getMessage e))))))

(deftest generate-preserves-invalid-hiccup
  (let [e (try
            (format/generate {:info {:feed-type "rss_2.0"}
                              :foreign-markup [:not-a-form]})
            (catch Throwable t t))]
    (is (instance? clojure.lang.ExceptionInfo e))
    (is (= ::data/invalid-hiccup (:type (ex-data e))))
    (is (= "Hiccup form must be a vector" (.getMessage e)))))
