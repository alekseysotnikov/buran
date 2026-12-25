(ns buran.format.runtime
  "JVM-profile format dispatch. Resolves format implementations lazily on first use.")

(defn- resolve-format-fn
  [ns-sym var-sym]
  (delay
    (when-not (find-ns ns-sym)
      (require ns-sym))
    (let [v (ns-resolve ns-sym var-sym)]
      (when-not v
        (throw (IllegalStateException.
                (str "Unable to resolve " ns-sym "/" var-sym))))
      @v)))

(defn- lazy-parser
  [ns-sym var-sym]
  (let [parser (resolve-format-fn ns-sym var-sym)]
    (fn [document locale]
      (@parser document locale))))

(defn- lazy-generator
  [ns-sym var-sym]
  (let [generator (resolve-format-fn ns-sym var-sym)]
    (fn [feed]
      (@generator feed))))

(defn generator-fn
  "Return a feed-conversion function, resolving the implementation lazily."
  [ns-sym var-sym]
  (lazy-generator ns-sym var-sym))

(def parser-dispatch
  {:rss090    (lazy-parser 'buran.format.rss 'parse-rss090)
   :rss091n   (lazy-parser 'buran.format.rss 'parse-rss091n)
   :rss091u   (lazy-parser 'buran.format.rss 'parse-rss091u)
   :rss092    (lazy-parser 'buran.format.rss 'parse-rss092)
   :rss093    (lazy-parser 'buran.format.rss 'parse-rss093)
   :rss094    (lazy-parser 'buran.format.rss 'parse-rss094)
   :rss10     (lazy-parser 'buran.format.rss 'parse-rss10)
   :rss20-wns (lazy-parser 'buran.format.rss 'parse-rss20-wns)
   :rss20     (lazy-parser 'buran.format.rss 'parse-rss20)
   :atom10    (lazy-parser 'buran.format.atom 'parse-atom10)
   :atom03    (lazy-parser 'buran.format.atom 'parse-atom03)})

(def generator-dispatch
  {"rss_0.9"   (lazy-generator 'buran.format.rss 'generate-rss090)
   "rss_0.91N" (lazy-generator 'buran.format.rss 'generate-rss091n)
   "rss_0.91U" (lazy-generator 'buran.format.rss 'generate-rss091u)
   "rss_0.92"  (lazy-generator 'buran.format.rss 'generate-rss092)
   "rss_0.93"  (lazy-generator 'buran.format.rss 'generate-rss093)
   "rss_0.94"  (lazy-generator 'buran.format.rss 'generate-rss094)
   "rss_1.0"   (lazy-generator 'buran.format.rss 'generate-rss10)
   "rss_2.0"   (lazy-generator 'buran.format.rss 'generate-rss20)
   "atom_1.0"  (lazy-generator 'buran.format.atom 'generate-atom10)
   "atom_0.3"  (lazy-generator 'buran.format.atom 'generate-atom03)})
