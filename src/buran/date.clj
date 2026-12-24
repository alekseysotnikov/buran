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
  [masks ^String sdate ^Locale locale]
  (when sdate
    (let [sdate (.trim sdate)
          default-time-zone (TimeZone/getDefault)]
      (loop [i 0
             d nil]
        (if (or d (>= i (count masks)))
          d
          (let [^SimpleDateFormat df (cached-formatter (.trim ^String (nth masks i))
                                                       locale)]
            (.setLenient df true)
            (.setTimeZone df default-time-zone)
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

(defn parse-rfc822
  "Parse an RFC822 date string with locale, falling back to US English names."
  [^String sdate ^Locale locale]
  (let [sdate (convert-unsupported-time-zones sdate)
        date  (parse-using-mask rfc822-masks sdate locale)]
    (if (and (nil? date) (not= Locale/US locale))
      (parse-using-mask rfc822-masks sdate Locale/US)
      date)))

(defn parse-w3c-date-time
  "Parse a W3C/Atom date-time string."
  [^String sdate ^Locale locale]
  (let [sdate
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
              (let [pre         (subs sdate 0 tzd)
                    sec-fraction (.indexOf ^String pre ",")
                    pre         (if (> sec-fraction -1)
                                  (subs pre 0 sec-fraction)
                                  pre)
                    post        (subs sdate tzd)]
                (str pre
                     (if (.contains post ":") "GMT" "")
                     post))
              sdate))
          (str sdate "T00:00GMT"))]
    (parse-using-mask w3c-date-time-masks sdate locale)))

(defn parse-date
  "Parse a W3C date-time or RFC822 date string; returns nil when unparseable."
  [^String sdate ^Locale locale]
  (or (parse-w3c-date-time sdate locale)
      (parse-rfc822 sdate locale)))

(defn format-rfc822
  "Format Date as an English RFC822 GMT date string using locale."
  [^Date date ^Locale locale]
  (let [^SimpleDateFormat formatter (cached-formatter rfc822-format-pattern locale)]
    (.setTimeZone formatter gmt-time-zone)
    (.format formatter date)))

(defn format-w3c-date-time
  "Format Date as a W3C GMT date-time string using locale."
  [^Date date ^Locale locale]
  (let [^SimpleDateFormat formatter (cached-formatter w3c-format-pattern locale)]
    (.setTimeZone formatter gmt-time-zone)
    (.format formatter date)))
