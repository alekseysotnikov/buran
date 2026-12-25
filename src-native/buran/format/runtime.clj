(ns buran.format.runtime
  "Native-profile format dispatch. Preloads format implementations and references
  their vars directly so the native image needs no runtime namespace lookup."
  (:require [buran.format.atom :as atom]
            [buran.format.common :as common]
            [buran.format.rss :as rss]))

(defn- unsupported-generator
  [ns-sym var-sym]
  (throw (IllegalStateException.
          (str "Unable to resolve " ns-sym "/" var-sym))))

(def ^:private conversion-generators
  {'buran.format.common/buran->wire common/buran->wire
   'buran.format.common/buran->synd common/buran->synd})

(defn generator-fn
  "Return a preloaded feed-conversion function without runtime var lookup."
  [ns-sym var-sym]
  (let [k (symbol (name ns-sym) (name var-sym))]
    (or (get conversion-generators k)
        (unsupported-generator ns-sym var-sym))))

(def parser-dispatch
  {:rss090    rss/parse-rss090
   :rss091n   rss/parse-rss091n
   :rss091u   rss/parse-rss091u
   :rss092    rss/parse-rss092
   :rss093    rss/parse-rss093
   :rss094    rss/parse-rss094
   :rss10     rss/parse-rss10
   :rss20-wns rss/parse-rss20-wns
   :rss20     rss/parse-rss20
   :atom10    atom/parse-atom10
   :atom03    atom/parse-atom03})

(def generator-dispatch
  {"rss_0.9"   rss/generate-rss090
   "rss_0.91N" rss/generate-rss091n
   "rss_0.91U" rss/generate-rss091u
   "rss_0.92"  rss/generate-rss092
   "rss_0.93"  rss/generate-rss093
   "rss_0.94"  rss/generate-rss094
   "rss_1.0"   rss/generate-rss10
   "rss_2.0"   rss/generate-rss20
   "atom_1.0"  atom/generate-atom10
   "atom_0.3"  atom/generate-atom03})
