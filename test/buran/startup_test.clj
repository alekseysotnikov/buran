(ns buran.startup-test
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer :all])
  (:import [java.io File]))

(def ^:private format-implementation-namespaces
  '[buran.format.rss buran.format.atom buran.format.common buran.date
    buran.format.jdom buran.format.model buran.format.modules])

(def ^:private jvm-source-dir "src-jvm")
(def ^:private native-source-dir "src-native")

(defn- project-map
  []
  (let [[_ _ version & kvs] (read-string (slurp "project.clj"))]
    (assoc (apply hash-map kvs) :version version)))

(defn- canonical-path
  [entry]
  (.getCanonicalPath (File. ^String entry)))

(defn- classpath-entries
  []
  (str/split (System/getProperty "java.class.path")
             (re-pattern (java.util.regex.Pattern/quote
                          (System/getProperty "path.separator")))))

(defn- source-classpath
  []
  (let [root (System/getProperty "user.dir")
        sep (System/getProperty "path.separator")
        excluded #{(canonical-path (str root File/separator "target" File/separator "classes"))
                   (canonical-path (str root File/separator "target" File/separator "native-build" File/separator "classes"))}]
    (->> (classpath-entries)
         (remove #(contains? excluded (canonical-path %)))
         (str/join sep))))

(defn- profile-source-classpath
  [runtime-dir]
  (let [root (System/getProperty "user.dir")
        sep (System/getProperty "path.separator")
        excluded #{(canonical-path (str root File/separator "target" File/separator "classes"))
                   (canonical-path (str root File/separator "target" File/separator "native-build" File/separator "classes"))
                   (canonical-path (str root File/separator jvm-source-dir))
                   (canonical-path (str root File/separator native-source-dir))}]
    (->> (classpath-entries)
         (remove #(contains? excluded (canonical-path %)))
         (cons (canonical-path (str root File/separator runtime-dir)))
         (str/join sep))))

(defn- run-clojure
  ([expression] (run-clojure [] (source-classpath) {} expression))
  ([java-opts expression] (run-clojure java-opts (source-classpath) {} expression))
  ([java-opts classpath expression] (run-clojure java-opts classpath {} expression))
  ([java-opts classpath env expression]
   (let [java-bin (str (System/getProperty "java.home") File/separator "bin"
                       File/separator "java")
         pb (ProcessBuilder.
             (vec (concat [java-bin] java-opts
                          ["-cp" classpath
                           "clojure.main" "-e" expression])))
         process-env (.environment pb)]
     (.putAll ^java.util.Map process-env ^java.util.Map env)
     (when-not (contains? env "BURAN_NATIVE_BUILD")
       (.remove ^java.util.Map process-env "BURAN_NATIVE_BUILD"))
     (.redirectErrorStream pb true)
     (let [process (.start pb)
           output (slurp (.getInputStream process))
           exit (.waitFor process)]
       (is (zero? exit) (str "subprocess failed:\n" output))
       (edn/read-string (str/trim output))))))

(defn- loaded-namespaces-expression
  []
  (str "(mapv #(boolean (find-ns %)) '"
       format-implementation-namespaces ")"))

(deftest requiring-format-does-not-load-format-implementations
  (let [expression (str "(require 'buran.format) "
                        "(let [snapshot (fn [] " (loaded-namespaces-expression) ") "
                        "      before (snapshot) "
                        "      _ (do (count buran.format/feed-type-detectors) "
                        "      (count buran.format/feed-type-generators) "
                        "      (every? fn? (vals buran.format/feed-type-generators))) "
                        "      after (snapshot)] "
                        "(prn {:before before :after after}))")
        result (run-clojure [] (profile-source-classpath jvm-source-dir) expression)]
    (is (= {:before [false false false false false false false]
            :after  [false false false false false false false]}
           result))))

(deftest cli-requiring-does-not-load-format-implementations
  (let [expression (str "(require 'buran.cli) "
                        "(prn " (loaded-namespaces-expression) ")")
        result (run-clojure [] (profile-source-classpath jvm-source-dir) expression)]
    (is (= [false false false false false false false] result))))

(deftest ambient-native-selection-flags-do-not-affect-jvm-profile
  (let [expression (str "(require 'buran.format) "
                        "(prn " (loaded-namespaces-expression) ")")]
    (is (= [false false false false false false false]
           (run-clojure ["-Dorg.graalvm.nativeimage.imagecode=buildtime"]
                        (profile-source-classpath jvm-source-dir)
                        expression)))
    (is (= [false false false false false false false]
           (run-clojure [] (profile-source-classpath jvm-source-dir)
                        {"BURAN_NATIVE_BUILD" "true"} expression)))))

(deftest profile-source-path-separation
  (let [project (project-map)
        profiles (:profiles project)
        root-paths (set (:source-paths project))
        jvm-paths (set (get-in profiles [:jvm :source-paths]))
        native-paths (set (get-in profiles [:native :source-paths]))]
    (is (contains? root-paths "src"))
    (is (contains? root-paths jvm-source-dir))
    (is (not (contains? root-paths native-source-dir)))
    (is (contains? jvm-paths "src"))
    (is (contains? jvm-paths jvm-source-dir))
    (is (not (contains? jvm-paths native-source-dir)))
    (is (contains? native-paths "src"))
    (is (contains? native-paths native-source-dir))
    (is (not (contains? native-paths jvm-source-dir)))
    (is (= "target/native-build" (get-in profiles [:native :target-path])))))

(deftest jvm-profile-dispatches-through-lazy-wrappers
  (let [expression (str "(require 'buran.format 'buran.format.rss 'buran.format.atom) "
                        "(let [parser-dispatch @(ns-resolve 'buran.format 'parser-dispatch) "
                        "      generators buran.format/feed-type-generators] "
                        "  (prn {:rss-parser (identical? (get parser-dispatch :rss20) "
                        "                               buran.format.rss/parse-rss20) "
                        "        :rss-generator (identical? (get generators \"rss_2.0\") "
                        "                                   buran.format.rss/generate-rss20) "
                        "        :atom-generator (identical? (get generators \"atom_1.0\") "
                        "                                    buran.format.atom/generate-atom10)}))")
        result (run-clojure [] (profile-source-classpath jvm-source-dir) expression)]
    (is (= {:rss-parser false
            :rss-generator false
            :atom-generator false}
           result))))

(deftest native-profile-preloads-format-implementations-without-ambient-flags
  (let [expression (str "(require 'buran.format) "
                        "(prn " (loaded-namespaces-expression) ")")
        result (run-clojure [] (profile-source-classpath native-source-dir) expression)]
    (is (= [true true true true true true true] result))))

(deftest native-profile-dispatches-through-direct-vars
  (let [expression (str "(require 'buran.format 'buran.format.rss 'buran.format.atom) "
                        "(let [parser-dispatch @(ns-resolve 'buran.format 'parser-dispatch) "
                        "      generators buran.format/feed-type-generators] "
                        "  (prn {:rss-parser (identical? (get parser-dispatch :rss20) "
                        "                               buran.format.rss/parse-rss20) "
                        "        :rss-generator (identical? (get generators \"rss_2.0\") "
                        "                                   buran.format.rss/generate-rss20) "
                        "        :atom-generator (identical? (get generators \"atom_1.0\") "
                        "                                    buran.format.atom/generate-atom10)}))")
        result (run-clojure [] (profile-source-classpath native-source-dir) expression)]
    (is (= {:rss-parser true
            :rss-generator true
            :atom-generator true}
           result))))

(deftest native-profile-aot-covers-format-namespaces
  (let [[_ _ _ & kvs] (read-string (slurp "project.clj"))
        native-aot (get-in (apply hash-map kvs) [:profiles :native :aot])]
    (is (or (= :all native-aot)
            (every? (set native-aot)
                    ['buran.cli 'buran.core 'buran.data 'buran.date 'buran.format
                     'buran.format.atom 'buran.format.common 'buran.format.rss
                     'buran.output 'buran.xml])))))

(deftest native-build-scripts-use-separated-profile-target
  (let [build-native (slurp (io/file "script/build-native.sh"))
        metadata (slurp (io/file "script/gen-native-metadata.sh"))]
    (is (not (str/includes? build-native "BURAN_NATIVE_BUILD")))
    (is (not (str/includes? build-native "rm -rf target/classes")))
    (is (not (str/includes? build-native "Restore JVM-mode AOT classes")))
    (is (str/includes? build-native "lein with-profile +native compile"))
    (is (str/includes? build-native "target/native-build/classes"))
    (is (str/includes? metadata "target/native-build/classes"))
    (is (not (str/includes? metadata "mkdir -p target/classes")))))

(deftest native-build-script-uses-profile-guided-optimization
  (let [build-native (slurp (io/file "script/build-native.sh"))]
    (is (str/includes? build-native "--pgo-instrument"))
    (is (str/includes? build-native "--pgo="))
    (is (str/includes? build-native "default.iprof"))
    (is (str/includes? build-native "mktemp -d"))
    (is (str/includes? build-native "trap"))
    (is (str/includes? build-native "test/buran/fixtures"))
    (is (not (str/includes? build-native "bench/")))
    (is (str/includes? build-native "fixture-edn"))
    (is (str/includes? build-native "BURAN_FIXTURE_DIR"))
    (is (str/includes? build-native "BURAN_EDN_DIR"))
    (is (str/includes? build-native "buran/consume"))
    (is (str/includes? build-native "native-image --help 2>&1"))
    (is (str/includes? build-native "Oracle GraalVM with PGO support"))
    (is (not (str/includes? build-native "git add")))))

(deftest native-quick-build-script-is-dev-only
  (let [quick-file (io/file "script/build-native-quick.sh")]
    (is (.isFile quick-file))
    (when (.isFile quick-file)
      (let [build-quick (slurp quick-file)]
        (is (str/includes? build-quick "lein with-profile +native compile"))
        (is (str/includes? build-quick "-Ob"))
        (is (str/includes? build-quick "-march=compatibility"))
        (is (str/includes? build-quick "-H:+AddAllCharsets"))
        (is (re-find #"-o\s+\"?target/native/buran-quick\"?(?:\s|$)" build-quick))
        (is (not (re-find #"-o\s+\"?target/native/buran\"?(?:\s|$)" build-quick)))
        (is (not (str/includes? build-quick "--pgo")))
        (is (not (str/includes? build-quick "BURAN_NATIVE_BUILD")))
        (is (str/includes? build-quick "buran-quick"))))))

(def ^:private reflection-warning-files
  ["src/buran/date.clj"
   "src/buran/xml.clj"
   "src/buran/xml/config.clj"
   "src/buran/format/jdom.clj"
   "src/buran/format/model.clj"
   "src/buran/format/modules.clj"
   "src/buran/format/atom.clj"
   "src/buran/format/common.clj"
   "src/buran/format/rss.clj"
   "src/buran/format/primitives.clj"])

(defn- reflection-warning-probe-expression
  []
  (str "(require '[clojure.edn :as edn] '[clojure.string :as str]) "
       "(mapv (fn [path] "
       "        (let [f (java.io.File/createTempFile \"buran-warn\" \".clj\")] "
       "          (try "
       "            (spit f (str (slurp path) \"\\n(prn *warn-on-reflection*)\\n\")) "
       "            (let [out (with-out-str (load-file (.getAbsolutePath f)))] "
       "              (edn/read-string (str/trim out))) "
       "            (finally (.delete f))))) "
       (pr-str reflection-warning-files) ")"))

(deftest reflection-warning-policy-is-centralized-build-configuration
  (let [project (project-map)]
    (is (true? (get-in project [:global-vars '*warn-on-reflection*])))
    (doseq [path reflection-warning-files]
      (let [source (slurp (io/file path))]
        (is (not (str/includes? source "org.graalvm.nativeimage.imagecode"))
            (str path " must not contain a per-namespace native-image check"))
        (is (not (str/includes? source "*warn-on-reflection*"))
            (str path " must not toggle reflection warnings at runtime"))))))

(deftest namespace-loading-does-not-toggle-reflection-warnings
  (let [expected (vec (repeat (count reflection-warning-files) false))]
    (is (= expected
           (run-clojure (reflection-warning-probe-expression))))
    (is (= expected
           (run-clojure ["-Dorg.graalvm.nativeimage.imagecode=buildtime"]
                        (reflection-warning-probe-expression))))))

(deftest format-loads-implementations-on-demand
  (let [expression (str "(require 'buran.format 'buran.xml) "
                        "(let [d (buran.xml/parse \"<rss version=\\\"2.0\\\"><channel><title>t</title><link>http://example.com/</link><description>d</description></channel></rss>\" {}) "
                        "      feed (buran.format/parse d) "
                        "      _ (buran.format/generate feed) "
                        "      after-rss (mapv #(boolean (find-ns %)) '"
                        format-implementation-namespaces ") "
                        "      _ (buran.format/generate (assoc-in feed [:info :feed-type] \"atom_1.0\")) "
                        "      after-atom (mapv #(boolean (find-ns %)) '"
                        format-implementation-namespaces ")] "
                        "(prn {:after-rss after-rss :after-atom after-atom}))")
        result (run-clojure [] (profile-source-classpath jvm-source-dir) expression)]
    (is (= {:after-rss  [true false true true true true true]
            :after-atom [true true true true true true true]}
           result))))
