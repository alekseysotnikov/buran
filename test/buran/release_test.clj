(ns buran.release-test
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [clojure.string :as str]
            [clojure.test :refer :all]))

(defn- project-map []
  (let [[_ _ version & kvs] (read-string (slurp "project.clj"))]
    (assoc (apply hash-map kvs) :version version)))

(defn- dependency-pairs [dependencies]
  (set (map (fn [[artifact version]]
              [(str artifact) version])
            dependencies)))

(defn- delete-tree [file]
  (doseq [entry (reverse (file-seq file))]
    (.delete entry)))

(defn- generate-pom []
  (let [dir (java.io.File/createTempFile "buran-pom-" "")]
    (.delete dir)
    (.mkdirs dir)
    (try
      (io/copy (io/file "project.clj") (io/file dir "project.clj"))
      (let [{:keys [exit out err]} (sh/sh "lein" "pom" :dir (.getPath dir))]
        (when-not (zero? exit)
          (throw (ex-info "lein pom failed" {:exit exit :out out :err err})))
        (slurp (io/file dir "pom.xml")))
      (finally
        (delete-tree dir)))))

(def ^:private pom-content (delay (generate-pom)))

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
  (let [pom @pom-content]
    (is (not (re-find #"(?i)rometools|rome\.properties|slf4j" pom)))
    (is (re-find #"(?s)<artifactId>clojure</artifactId>\s*<version>1\.8\.0</version>" pom))
    (is (re-find #"(?s)<artifactId>jdom2</artifactId>\s*<version>2\.0\.6\.1</version>" pom))))

(deftest golden-generator-does-not-use-removed-oracle
  (let [source (slurp (io/file "script/gen-golden.clj"))]
    (is (not (re-find #"buran\.oracle" source)))
    (is (re-find #"\[buran\.core :as" source))))

(deftest version-is-0-3-0-everywhere
  (let [project (project-map)
        pom     @pom-content
        readme  (slurp (io/file "README.md"))]
    (is (= "0.3.0" (:version project)))
    (is (re-find #"(?s)<version>0\.3\.0</version>" pom))
    (is (not (str/includes? pom "0.2.2")))
    (is (str/includes? readme "buran/buran {:mvn/version \"0.3.0\"}"))
    (is (str/includes? readme "[buran \"0.3.0\"]"))
    (is (str/includes? readme "buran-0.3.0-macos-arm64.tar.gz"))
    (is (not (str/includes? readme "0.2.2")))))

(deftest readme-describes-native-engine-and-supported-api
  (let [readme (slurp (io/file "README.md"))]
    (is (str/includes? readme "JDOM2"))
    (is (str/includes? readme "## Feed behavior notes"))
    (is (not (str/includes? readme "## ROME compatibility notes")))
    (is (not (str/includes? readme "Built on [ROME Tools]")))
    (is (not (str/includes? readme "ROME defaults")))
    (is (not (str/includes? readme "ROME's `XmlReader`")))
    (is (not (str/includes? readme "ROME/JDOM reflection")))
    (is (not (re-find #"(?i)slf4j" readme)))
    (is (str/includes? readme "The supported public API is `buran.core`, the `buran.cli` entrypoint, and the retained `buran.data` helpers"))
    (is (not (str/includes? readme "buran.xml")))
    (is (not (str/includes? readme "buran.date")))
    (is (not (str/includes? readme "buran.format")))
    (is (not (str/includes? readme "buran.output")))
    (is (str/includes? readme "User-Agent: buran"))
    (is (str/includes? readme "xml.namespaces.max"))
    (is (str/includes? readme "rome.properties"))
    (is (str/includes? readme "exception classes"))
    (is (str/includes? readme "buran.data"))
    (is (str/includes? readme "ROME/Synd* interop"))))

(deftest readme-documents-native-deserialization-risk
  (let [readme (slurp (io/file "README.md"))]
    (is (str/includes? readme "### Native security note"))
    (is (str/includes? readme "Binary includes Java deserialization"))
    (is (str/includes? readme "JceKeyStore.engineLoad"))
    (is (str/includes? readme "no CLI-controlled input path"))))

(deftest readme-documents-native-heap-decision
  (let [readme (slurp (io/file "README.md"))]
    (is (str/includes? readme "### Native heap configuration"))
    (is (str/includes? readme "80% of physical RAM"))
    (is (str/includes? readme "225.6-257.0 MiB"))
    (is (str/includes? readme "297 MiB"))
    (is (str/includes? readme "default is retained"))))

(deftest readme-documents-native-pgo-decision
  (let [readme (slurp (io/file "README.md"))]
    (is (str/includes? readme "### Native profile-guided optimization"))
    (is (str/includes? readme "--pgo-instrument"))
    (is (str/includes? readme "--pgo="))
    (is (str/includes? readme "default.iprof"))
    (is (str/includes? readme "42/42"))
    (is (str/includes? readme "Oracle GraalVM"))
    (is (str/includes? readme "not available in GraalVM Community Edition"))
    (is (str/includes? readme "container-registry.oracle.com/graalvm/native-image:25.0.1"))))

(deftest native-ci-uses-pgo-capable-oracle-graalvm
  (let [circleci (slurp (io/file ".circleci/config.yml"))
        release (slurp (io/file ".github/workflows/release.yml"))]
    (is (str/includes? circleci "container-registry.oracle.com/graalvm/native-image:25.0.1"))
    (is (not (str/includes? circleci "native-image-community")))
    (is (str/includes? release "container-registry.oracle.com/graalvm/native-image:25.0.1"))
    (is (str/includes? release "distribution: 'graalvm'"))
    (is (not (str/includes? release "native-image-community")))
    (is (not (str/includes? release "graalvm-community")))))

(deftest release-notes-published-from-versioned-file
  (let [version (:version (project-map))
        notes-file (io/file "release-notes" (str version ".md"))
        workflow (slurp (io/file ".github/workflows/release.yml"))]
    (is (.exists notes-file))
    (is (str/includes? workflow "--notes-file"))
    (is (str/includes? workflow "release-notes/${VERSION}.md"))
    (when (.exists notes-file)
      (let [notes (slurp notes-file)]
        (is (str/includes? notes (str "Buran " version)))
        (is (str/includes? notes "ROME"))
        (is (str/includes? notes "JDOM2"))
        (is (str/includes? notes "PGO"))
        (is (str/includes? notes "Feed behavior notes"))
        (is (str/includes? notes "buran.data"))))))

(deftest third-party-attribution-present
  (let [notices (slurp (io/file "THIRD_PARTY_NOTICES.md"))]
    (is (str/includes? notices "ROME 2.2.0"))
    (is (str/includes? notices "Apache License"))
    (is (str/includes? notices "Version 2.0"))
    (is (str/includes? notices "TERMS AND CONDITIONS FOR USE, REPRODUCTION, AND DISTRIBUTION")))
  (doseq [file ["src/buran/xml.clj"
                "src/buran/date.clj"
                "src/buran/format.clj"
                "src/buran/format/atom.clj"
                "src/buran/format/common.clj"
                "src/buran/format/rss.clj"]]
    (let [source (slurp (io/file file))]
      (is (str/includes? source "ROME 2.2.0") file)
      (is (str/includes? source "Apache License, Version 2.0") file)
      (is (str/includes? source "THIRD_PARTY_NOTICES.md") file))))

(deftest ci-cloverage-activates-test-profile
  (let [circleci (slurp (io/file ".circleci/config.yml"))]
    (is (str/includes? circleci "lein with-profile +test cloverage --codecov"))))
