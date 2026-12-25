;; Portions of this namespace are ported from ROME 2.2.0
;; (https://github.com/rometools/rome), licensed under the Apache License, Version 2.0.
;; See THIRD_PARTY_NOTICES.md for the notice and license text.
(ns buran.date
  "Internal date parsing and formatting seam ported from ROME 2.2.0 DateParser."
  (:require [clojure.string :as str])
  (:import [java.text ParsePosition SimpleDateFormat]
           [java.util Date Locale TimeZone]))

(set! *warn-on-reflection* true)

(def ^:private rfc822-format-pattern "EEE, dd MMM yyyy HH:mm:ss 'GMT'")
(def ^:private w3c-format-pattern "yyyy-MM-dd'T'HH:mm:ss'Z'")
(def ^:private ^TimeZone gmt-time-zone (TimeZone/getTimeZone "GMT"))
(def ^:private ^ThreadLocal formatter-cache (ThreadLocal.))
(def ^:private ^ThreadLocal parse-position-cache (ThreadLocal.))

(def ^:private rfc822-masks
  ["EEE, dd MMM yy HH:mm:ss z"
   "EEE, dd MMM yy HH:mm z"
   "dd MMM yy HH:mm:ss z"
   "dd MMM yy HH:mm z"])

(def ^:private w3c-date-time-masks
  ["yyyy-MM-dd'T'HH:mm:ss.SSSz"
   "yyyy-MM-dd't'HH:mm:ss.SSSz"
   "yyyy-MM-dd'T'HH:mm:ss.SSS'Z'"
   "yyyy-MM-dd't'HH:mm:ss.SSS'z'"
   "yyyy-MM-dd'T'HH:mm:ssz"
   "yyyy-MM-dd't'HH:mm:ssz"
   "yyyy-MM-dd'T'HH:mm:ssZ"
   "yyyy-MM-dd't'HH:mm:ssZ"
   "yyyy-MM-dd'T'HH:mm:ss'Z'"
   "yyyy-MM-dd't'HH:mm:ss'z'"
   "yyyy-MM-dd'T'HH:mmz"
   "yyyy-MM'T'HH:mmz"
   "yyyy'T'HH:mmz"
   "yyyy-MM-dd't'HH:mmz"
   "yyyy-MM-dd'T'HH:mm'Z'"
   "yyyy-MM-dd't'HH:mm'z'"
   "yyyy-MM-dd"
   "yyyy-MM"
   "yyyy"])

(defn- ^SimpleDateFormat cached-formatter [^String pattern ^Locale locale]
  (let [cache     (or (.get formatter-cache) {})
        by-locale (get cache pattern)
        cached    (get by-locale locale)]
    (if cached
      cached
      (let [formatter (SimpleDateFormat. pattern locale)]
        (.set formatter-cache (assoc-in cache [pattern locale] formatter))
        formatter))))

(defn- ^ParsePosition cached-parse-position []
  (or (.get parse-position-cache)
      (let [pp (ParsePosition. 0)]
        (.set parse-position-cache pp)
        pp)))

(defn- parse-using-mask
  [masks ^String sdate ^Locale locale ^TimeZone time-zone lenient?]
  (when sdate
    (let [sdate (.trim sdate)]
      (loop [i 0
             d nil]
        (if (or d (>= i (count masks)))
          d
          (let [^SimpleDateFormat df (cached-formatter (.trim ^String (nth masks i))
                                                       locale)]
            (.setLenient df (boolean lenient?))
            (.setTimeZone df time-zone)
            (let [result (try
                           (let [^ParsePosition pp (cached-parse-position)]
                             (.setIndex pp 0)
                             (.setErrorIndex pp -1)
                             (let [parsed (.parse df sdate pp)]
                               (if (and parsed (= (.getIndex pp) (.length sdate)))
                                 parsed
                                 ::invalid)))
                           (catch Exception _
                             ::invalid))]
              (if (= ::invalid result)
                (recur (inc i) nil)
                result))))))))

(defn- convert-unsupported-time-zones
  [^String sdate]
  (let [tokens (str/split sdate #" ")]
    (loop [[zone & more] ["UT" "Z"]]
      (if zone
        (if (some #(= zone %) tokens)
          (let [idx (.lastIndexOf sdate ^String zone)]
            (if (neg? idx)
              sdate
              (str (subs sdate 0 idx)
                   "UTC"
                   (subs sdate (+ idx (count zone))))))
          (recur more))
        sdate))))

(defn- normalize-w3c-date-time
  [^String sdate]
  (if (.contains sdate "T")
    (let [t-index (.indexOf sdate "T")
          sdate   (if (.endsWith sdate "Z")
                    (str (subs sdate 0 (dec (.length sdate))) "+00:00")
                    sdate)
          tzd     (let [plus (.indexOf sdate "+" t-index)]
                    (if (= plus -1)
                      (.indexOf sdate "-" t-index)
                      plus))]
      (if (> tzd -1)
        (let [pre          (subs sdate 0 tzd)
              sec-fraction (.indexOf ^String pre ",")
              pre          (if (> sec-fraction -1)
                             (subs pre 0 sec-fraction)
                             pre)
              post         (subs sdate tzd)]
          (str pre
               (if (.contains post ":") "GMT" "")
               post))
        sdate))
    (str sdate "T00:00GMT")))

(defn- parse-rfc822-explicit
  [^String sdate ^Locale locale ^TimeZone time-zone lenient? fallback-locale]
  (let [sdate (convert-unsupported-time-zones sdate)]
    (if-let [date (parse-using-mask rfc822-masks sdate locale time-zone lenient?)]
      date
      (when (and fallback-locale (not= fallback-locale locale))
        (parse-using-mask rfc822-masks sdate fallback-locale time-zone lenient?)))))

(defn- parse-w3c-date-time-explicit
  [^String sdate ^Locale locale ^TimeZone time-zone lenient?]
  (parse-using-mask w3c-date-time-masks
                    (normalize-w3c-date-time sdate)
                    locale time-zone lenient?))

(defn- parse-date-explicit
  [sdate locale time-zone lenient? fallback-locale]
  (or (parse-w3c-date-time-explicit sdate locale time-zone lenient?)
      (parse-rfc822-explicit sdate locale time-zone lenient? fallback-locale)))

(defn- option [opts k default]
  (if (and opts (contains? opts k))
    (get opts k)
    default))

(defn parse-rfc822
  "Parse an RFC822 date string with locale, falling back to US English names.
  Optional opts: :time-zone (default system time zone), :lenient? (default true),
  and :fallback-locale (default Locale/US; nil disables fallback)."
  ([^String sdate ^Locale locale]
   (parse-rfc822-explicit sdate locale (TimeZone/getDefault) true Locale/US))
  ([^String sdate ^Locale locale opts]
   (let [time-zone (if (and opts (contains? opts :time-zone))
                     (:time-zone opts)
                     (TimeZone/getDefault))]
     (parse-rfc822-explicit sdate locale time-zone
                            (option opts :lenient? true)
                            (option opts :fallback-locale Locale/US)))))

(defn parse-w3c-date-time
  "Parse a W3C/Atom date-time string.
  Optional opts: :time-zone (default system time zone) and :lenient? (default true)."
  ([^String sdate ^Locale locale]
   (parse-w3c-date-time-explicit sdate locale (TimeZone/getDefault) true))
  ([^String sdate ^Locale locale opts]
   (let [time-zone (if (and opts (contains? opts :time-zone))
                     (:time-zone opts)
                     (TimeZone/getDefault))]
     (parse-w3c-date-time-explicit sdate locale time-zone
                                   (option opts :lenient? true)))))

(defn parse-date
  "Parse a W3C date-time or RFC822 date string; returns nil when unparseable.
  Optional opts: :time-zone (default system time zone), :lenient? (default true),
  and :fallback-locale (default Locale/US; nil disables fallback)."
  ([^String sdate ^Locale locale]
   (parse-date-explicit sdate locale (TimeZone/getDefault) true Locale/US))
  ([^String sdate ^Locale locale opts]
   (let [time-zone (if (and opts (contains? opts :time-zone))
                     (:time-zone opts)
                     (TimeZone/getDefault))]
     (parse-date-explicit sdate locale time-zone
                          (option opts :lenient? true)
                          (option opts :fallback-locale Locale/US)))))

(defn- format-date-with
  [^String pattern ^Date date ^Locale locale ^TimeZone time-zone]
  (let [^SimpleDateFormat formatter (cached-formatter pattern locale)]
    (.setTimeZone formatter time-zone)
    (.format formatter date)))

(defn format-rfc822
  "Format Date as an English RFC822 GMT date string using locale.
  Optional opts: :time-zone (default GMT)."
  ([^Date date ^Locale locale]
   (format-date-with rfc822-format-pattern date locale gmt-time-zone))
  ([^Date date ^Locale locale opts]
   (format-date-with rfc822-format-pattern date locale
                     (option opts :time-zone gmt-time-zone))))

(defn format-w3c-date-time
  "Format Date as a W3C GMT date-time string using locale.
  Optional opts: :time-zone (default GMT)."
  ([^Date date ^Locale locale]
   (format-date-with w3c-format-pattern date locale gmt-time-zone))
  ([^Date date ^Locale locale opts]
   (format-date-with w3c-format-pattern date locale
                     (option opts :time-zone gmt-time-zone))))
