(ns buran.reflection-test
  (:require [clojure.string :as str]
            [clojure.test :refer :all])
  (:import [java.io StringWriter]))

(def ^:private source-namespaces
  '[buran.data
    buran.date
    buran.xml
    buran.output
    buran.format.jdom
    buran.format.model
    buran.format.modules
    buran.format.common
    buran.format.rss
    buran.format.atom
    buran.format
    buran.core
    buran.cli])

(deftest source-namespaces-compile-without-reflection
  (let [compiler-output (StringWriter.)]
    (binding [*warn-on-reflection* true
              *err* compiler-output]
      (doseq [ns-sym source-namespaces]
        (require ns-sym :reload)))
    (let [reflection-warnings (->> (str/split-lines (str compiler-output))
                                   (filter #(str/includes? % "Reflection warning")))]
      (is (empty? reflection-warnings)
          (str "Reflection warnings while reloading source namespaces:\n"
               (str/join "\n" reflection-warnings))))))
