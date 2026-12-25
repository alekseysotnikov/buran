(ns buran.xml.config
  "ROME-compatible XML configuration loaded from classpath rome.properties.
  This is a policy boundary: the XML parser receives an explicit namespace
  limit and does not scan the classpath itself."
  (:import [java.net URL]
           [java.util Properties WeakHashMap]))

(when-not (System/getProperty "org.graalvm.nativeimage.imagecode")
  (set! *warn-on-reflection* true))

(def max-namespaces-property "xml.namespaces.max")
(def ^:private default-max-namespaces 100)
(def ^:private max-namespaces-resource "rome.properties")
(def ^:private ^WeakHashMap cache (WeakHashMap.))

(defn- resolve-max-namespaces [^ClassLoader loader]
  (let [resources (enumeration-seq (.getResources loader max-namespaces-resource))]
    (loop [urls  resources
           value nil]
      (if-let [url (first urls)]
        (let [properties (Properties.)]
          (with-open [stream (.openStream ^URL url)]
            (.load properties stream))
          (let [property (.getProperty properties max-namespaces-property)]
            (recur (next urls) (if property property value))))
        (if (nil? value)
          default-max-namespaces
          (let [trimmed (.trim ^String value)]
            (try
              (Integer/parseInt trimmed)
              (catch NumberFormatException e
                (throw (IllegalStateException.
                        (str "Invalid value '" trimmed "' for " max-namespaces-property
                             " in rome.properties, an integer is required")
                        e))))))))))

(defn configured-max-namespaces
  "Return the ROME-compatible configured namespace limit for the context
  classloader, caching the resolved value per classloader."
  ([]
   (configured-max-namespaces
    (or (.getContextClassLoader (Thread/currentThread))
        (.getClassLoader clojure.lang.RT))))
  ([^ClassLoader loader]
   (locking cache
     (if (.containsKey cache loader)
       (.get cache loader)
       (let [value (resolve-max-namespaces loader)]
         (.put cache loader value)
         value)))))