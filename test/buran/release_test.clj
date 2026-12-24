(ns buran.release-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer :all]))

(defn- project-map []
  (let [[_ _ _ & kvs] (read-string (slurp "project.clj"))]
    (apply hash-map kvs)))

(defn- dependency-pairs [dependencies]
  (set (map (fn [[artifact version]]
              [(str artifact) version])
            dependencies)))

(deftest final-runtime-dependencies-only
  (let [project (project-map)]
    (is (= #{["org.clojure/clojure" "1.8.0"]
             ["org.jdom/jdom2" "2.0.6.1"]}
           (dependency-pairs (:dependencies project))))))

(deftest no-rome-or-slf4j-profiles
  (let [profiles (:profiles (project-map))]
    (is (not (contains? profiles :dev)))
    (doseq [[profile config] profiles]
      (is (not-any? #(re-find #"(?i)rome|rometools|slf4j" (str %))
                    (:dependencies config))
          (str "removed dependency in profile " profile))
      (is (not-any? #{"dev"} (:source-paths config))
          (str "dev source path in profile " profile)))))

(deftest oracle-and-differential-test-removed
  (is (not (.exists (io/file "dev/buran/oracle/core.clj"))))
  (is (not (.exists (io/file "dev/buran/oracle/data.clj"))))
  (is (not (.exists (io/file "test/buran/differential_test.clj")))))

(deftest removed-dependencies-absent-from-classpath
  (let [classpath (System/getProperty "java.class.path")]
    (is (not (re-find #"(?i)rometools|rome-[0-9]|slf4j" classpath)))
    (is (thrown? ClassNotFoundException
                 (Class/forName "com.rometools.rome.feed.synd.SyndFeed")))
    (is (thrown? ClassNotFoundException
                 (Class/forName "org.slf4j.Logger")))))

(deftest native-metadata-pruned
  (let [metadata (slurp (io/file "resources/META-INF/native-image/buran/buran/reachability-metadata.json"))]
    (is (not (re-find #"(?i)rometools|rome\.properties|slf4j" metadata)))
    (is (re-find #"org\.jdom2\.output\.XMLOutputter" metadata))
    (is (re-find #"clojure\.lang\.RT" metadata))
    (is (re-find #"clojure/core\.clj" metadata))))

(deftest pom-matches-final-dependencies
  (let [pom (slurp (io/file "pom.xml"))]
    (is (not (re-find #"(?i)rometools|rome\.properties|slf4j" pom)))
    (is (re-find #"(?s)<artifactId>clojure</artifactId>\s*<version>1\.8\.0</version>" pom))
    (is (re-find #"(?s)<artifactId>jdom2</artifactId>\s*<version>2\.0\.6\.1</version>" pom))))

(deftest golden-generator-does-not-use-removed-oracle
  (let [source (slurp (io/file "script/gen-golden.clj"))]
    (is (not (re-find #"buran\.oracle" source)))
    (is (re-find #"\[buran\.core :as" source))))
