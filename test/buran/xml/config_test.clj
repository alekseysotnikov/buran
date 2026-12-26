(ns buran.xml.config-test
  (:require [buran.xml.config :as config]
            [clojure.test :refer :all])
  (:import [java.io File]
           [java.net URL URLClassLoader]))

(defn- temporary-properties-dir [content]
  (let [dir (doto (File/createTempFile "buran-rome-properties" "")
              (.delete))]
    (.mkdir dir)
    (.deleteOnExit dir)
    (let [file (File. dir "rome.properties")]
      (.deleteOnExit file)
      (spit file content :encoding "ISO-8859-1"))
    dir))

(defn- url-loader [dirs]
  (URLClassLoader. (into-array URL (map #(.toURL (.toURI ^File %)) dirs))
                   nil))

(defn- counting-loader [dirs]
  (let [calls  (atom 0)
        loader (proxy [URLClassLoader]
                      [(into-array URL (map #(.toURL (.toURI ^File %)) dirs)) nil]
                 (getResources [name]
                   (swap! calls inc)
                   (proxy-super getResources name)))]
    [loader calls]))

(deftest configured-values-and-errors
  (testing "default when no rome.properties resource exists"
    (let [loader (url-loader [])]
      (try
        (is (= 100 (config/configured-max-namespaces loader)))
        (finally (.close loader)))))
  (testing "configured value is trimmed and parsed"
    (let [loader (url-loader [(temporary-properties-dir "xml.namespaces.max = 105 ")])]
      (try
        (is (= 105 (config/configured-max-namespaces loader)))
        (finally (.close loader)))))
  (testing "negative configured value is returned"
    (let [loader (url-loader [(temporary-properties-dir "xml.namespaces.max=-1")])]
      (try
        (is (= -1 (config/configured-max-namespaces loader)))
        (finally (.close loader)))))
  (testing "missing key keeps default"
    (let [loader (url-loader [(temporary-properties-dir "other.property=true")])]
      (try
        (is (= 100 (config/configured-max-namespaces loader)))
        (finally (.close loader)))))
  (testing "malformed value throws IllegalStateException with ROME message"
    (let [loader (url-loader [(temporary-properties-dir "xml.namespaces.max=not-a-number")])]
      (try
        (let [e (try
                  (config/configured-max-namespaces loader)
                  nil
                  (catch Throwable e e))]
          (is (instance? IllegalStateException e))
          (is (instance? NumberFormatException (.getCause e)))
          (is (= (str "Invalid value 'not-a-number' for xml.namespaces.max "
                      "in rome.properties, an integer is required")
                 (.getMessage e))))
        (finally (.close loader)))))
  (testing "last resource wins"
    (let [loader (url-loader [(temporary-properties-dir "xml.namespaces.max=1")
                              (temporary-properties-dir "xml.namespaces.max=120")])]
      (try
        (is (= 120 (config/configured-max-namespaces loader)))
        (finally (.close loader))))))

(deftest cache-keyed-by-classloader
  (testing "result is cached for a classloader without rescanning"
    (let [dir (temporary-properties-dir "xml.namespaces.max=3")
          [loader calls] (counting-loader [dir])]
      (try
        (is (= 3 (config/configured-max-namespaces loader)))
        (is (= 3 (config/configured-max-namespaces loader)))
        (is (= 1 @calls))
        (finally (.close loader)))))
  (testing "different classloader resolves its own resources"
    (let [dir   (temporary-properties-dir "xml.namespaces.max=7")
          file  (File. dir "rome.properties")
          first-loader (url-loader [dir])]
      (try
        (is (= 7 (config/configured-max-namespaces first-loader)))
        (spit file "xml.namespaces.max=8" :encoding "ISO-8859-1")
        (is (= 7 (config/configured-max-namespaces first-loader)))
        (let [second-loader (url-loader [dir])]
          (try
            (is (= 8 (config/configured-max-namespaces second-loader)))
            (finally (.close second-loader))))
        (finally (.close first-loader))))))

(deftest context-classloader-is-used-by-default
  (let [loader (url-loader [(temporary-properties-dir "xml.namespaces.max=11")])
        thread (Thread/currentThread)
        old    (.getContextClassLoader thread)]
    (try
      (.setContextClassLoader thread loader)
      (is (= 11 (config/configured-max-namespaces)))
      (finally
        (.setContextClassLoader thread old)
        (.close loader)))))
