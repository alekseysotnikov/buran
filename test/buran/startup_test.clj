(ns buran.startup-test
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test :refer :all])
  (:import [java.io File]))

(def ^:private format-implementation-namespaces
  ['buran.format.rss 'buran.format.atom 'buran.format.common 'buran.date])

(defn- run-clojure
  ([expression] (run-clojure [] expression))
  ([java-opts expression]
   (let [java-bin (str (System/getProperty "java.home") File/separator "bin"
                       File/separator "java")
         pb (doto (ProcessBuilder.
                   (vec (concat [java-bin] java-opts
                                ["-cp" (System/getProperty "java.class.path")
                                 "clojure.main" "-e" expression])))
              (.redirectErrorStream true))
         process (.start pb)
         output (slurp (.getInputStream process))
         exit (.waitFor process)]
     (is (zero? exit) (str "subprocess failed:\n" output))
     (edn/read-string (str/trim output)))))

(defn- loaded-namespaces-expression
  []
  (str "(mapv #(boolean (find-ns %)) '"
       format-implementation-namespaces ")"))

(deftest requiring-format-does-not-load-format-implementations
  (let [expression (str "(require 'buran.format) "
                        "(let [snapshot (fn [] (mapv #(boolean (find-ns %)) '"
                        format-implementation-namespaces ")) "
                        "before (snapshot) "
                        "_ (do (count buran.format/feed-type-detectors) "
                        "      (count buran.format/feed-type-generators) "
                        "      (every? fn? (vals buran.format/feed-type-generators))) "
                        "after (snapshot)] "
                        "(prn {:before before :after after}))")
        result (run-clojure expression)]
    (is (= {:before [false false false false]
            :after  [false false false false]}
           result))))

(deftest cli-requiring-does-not-load-format-implementations
  (let [expression (str "(require 'buran.cli) "
                        "(prn " (loaded-namespaces-expression) ")")
        result (run-clojure expression)]
    (is (= [false false false false] result))))

(deftest buildtime-native-image-preloads-format-implementations
  (let [expression (str "(require 'buran.format) "
                        "(prn " (loaded-namespaces-expression) ")")]
    (is (= [true true true true]
           (run-clojure ["-Dorg.graalvm.nativeimage.imagecode=buildtime"]
                        expression)))
    (is (= [false false false false]
           (run-clojure ["-Dorg.graalvm.nativeimage.imagecode=runtime"]
                        expression)))))

(deftest native-profile-aot-covers-lazy-format-namespaces
  (let [[_ _ _ & kvs] (read-string (slurp "project.clj"))
        native-aot (get-in (apply hash-map kvs) [:profiles :native :aot])]
    (is (or (= :all native-aot)
            (every? (set native-aot)
                    ['buran.cli 'buran.core 'buran.data 'buran.date 'buran.format
                     'buran.format.atom 'buran.format.common 'buran.format.rss
                     'buran.output 'buran.xml])))))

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
        result (run-clojure expression)]
    (is (= {:after-rss  [true false true true]
            :after-atom [true true true true]}
           result))))
