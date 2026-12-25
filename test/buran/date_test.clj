(ns buran.date-test
  (:require [buran.date :as date]
            [clojure.test :refer :all]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop])
  (:import [java.util Date Locale TimeZone]))

(defn- with-utc [f]
  (let [previous (TimeZone/getDefault)]
    (try
      (TimeZone/setDefault (TimeZone/getTimeZone "UTC"))
      (f)
      (finally
        (TimeZone/setDefault previous)))))

(defn- with-time-zone [zone-id f]
  (let [previous (TimeZone/getDefault)]
    (try
      (TimeZone/setDefault (TimeZone/getTimeZone zone-id))
      (f)
      (finally
        (TimeZone/setDefault previous)))))

(use-fixtures :each with-utc)

(deftest w3c-date-time-parsing
  (testing "compact numeric timezone offset"
    (is (= #inst "2005-07-19T14:30:42.000-00:00"
           (date/parse-date "2005-07-19T17:00:42+0230" Locale/US))))
  (testing "colon-separated timezone offset"
    (is (= #inst "2005-07-19T14:30:42.000-00:00"
           (date/parse-date "2005-07-19T17:00:42+02:30" Locale/US))))
  (testing "Z timezone and fractional seconds"
    (is (= #inst "2005-07-19T17:00:42.123-00:00"
           (date/parse-date "2005-07-19T17:00:42.123Z" Locale/US))))
  (testing "date-only forms"
    (is (= #inst "2005-07-19T00:00:00.000-00:00"
           (date/parse-date "2005-07-19" Locale/US)))
    (is (= #inst "2005-07-01T00:00:00.000-00:00"
           (date/parse-date "2005-07" Locale/US)))
    (is (= #inst "2005-01-01T00:00:00.000-00:00"
           (date/parse-date "2005" Locale/US)))))

(deftest rfc822-parsing
  (testing "English RFC822 names with US locale"
    (is (= #inst "1970-01-01T00:00:02.000-00:00"
           (date/parse-date "Thu, 01 Jan 1970 00:00:02 GMT" Locale/US))))
  (testing "English RFC822 names fall back to US under non-US locale"
    (is (= #inst "1970-01-01T00:00:02.000-00:00"
           (date/parse-date "Thu, 01 Jan 1970 00:00:02 GMT"
                            Locale/ITALIAN))))
  (testing "localized RFC822 names use the requested locale"
    (is (= #inst "1970-01-01T00:00:02.000-00:00"
           (date/parse-date "gio, 01 gen 1970 00:00:02 GMT"
                            Locale/ITALIAN))))
  (testing "UT and Z timezone tokens are normalized"
    (doseq [zone ["UT" "Z"]]
      (is (= #inst "1970-01-01T00:00:02.000-00:00"
             (date/parse-date (str "Thu, 01 Jan 1970 00:00:02 " zone)
                              Locale/US))))))

(deftest parse-failures
  (testing "trailing text is rejected by full-string check"
    (is (nil? (date/parse-date "2005-07-19 trailing" Locale/US)))
    (is (nil? (date/parse-date "Thu, 01 Jan 1970 00:00:02 GMT trailing"
                               Locale/US))))
  (testing "unparseable strings return nil"
    (is (nil? (date/parse-date "not a date" Locale/US)))
    (is (nil? (date/parse-date "" Locale/US)))))

(deftest parse-edge-cases
  (testing "fractional seconds with comma are accepted and truncated"
    (is (= #inst "2005-07-19T17:00:42.000-00:00"
           (date/parse-date "2005-07-19T17:00:42,123Z" Locale/US)))))

(deftest cached-parser-honors-default-timezone-changes
  (try
    (TimeZone/setDefault (TimeZone/getTimeZone "UTC"))
    (let [utc-date (date/parse-date "2005-07-19" Locale/US)]
      (TimeZone/setDefault (TimeZone/getTimeZone "GMT+02:00"))
      (is (= #inst "2005-07-19T00:00:00.000-00:00"
             (date/parse-date "2005-07-19" Locale/US)))
      (TimeZone/setDefault (TimeZone/getTimeZone "UTC"))
      (is (= utc-date (date/parse-date "2005-07-19" Locale/US))))
    (finally
      (TimeZone/setDefault (TimeZone/getTimeZone "UTC")))))

(deftest formatter-cache-reuse
  (let [us      (#'date/cached-formatter "yyyy-MM-dd" Locale/US)
        us-again (#'date/cached-formatter "yyyy-MM-dd" Locale/US)
        italian (#'date/cached-formatter "yyyy-MM-dd" Locale/ITALIAN)]
    (is (identical? us us-again))
    (is (not (identical? us italian)))))

(deftest formatter-cache-thread-isolation
  (let [main-thread (#'date/cached-formatter "yyyy-MM-dd" Locale/US)
        other-thread @(future (#'date/cached-formatter "yyyy-MM-dd" Locale/US))]
    (is (not (identical? main-thread other-thread)))))

(deftest parse-position-cache-reuse-and-isolation
  (let [first-call  (#'date/cached-parse-position)
        second-call (#'date/cached-parse-position)
        other-thread @(future (#'date/cached-parse-position))]
    (is (identical? first-call second-call))
    (is (not (identical? first-call other-thread)))))

(deftest concurrent-parse-and-format
  (let [rfc822 "Thu, 01 Jan 1970 00:00:02 GMT"
        w3c "2005-07-19T17:00:42.123Z"
        d #inst "2005-07-19T17:00:42.000-00:00"
        tasks (doall
               (for [i (range 8)]
                 (future
                   (dotimes [_ 100]
                     (is (= #inst "1970-01-01T00:00:02.000-00:00"
                            (date/parse-date rfc822 Locale/US)))
                     (is (= #inst "2005-07-19T17:00:42.123-00:00"
                            (date/parse-date w3c Locale/US)))
                     (is (= "Tue, 19 Jul 2005 17:00:42 GMT"
                            (date/format-rfc822 d Locale/US)))
                     (is (= "2005-07-19T17:00:42Z"
                            (date/format-w3c-date-time d Locale/US))))
                   i)))]
    (is (= (range 8) (map deref tasks)))))

(deftest date-formatting
  (let [d #inst "2005-07-19T17:00:42.000-00:00"]
    (testing "RFC822 formatting is GMT and English in US locale"
      (is (= "Tue, 19 Jul 2005 17:00:42 GMT"
             (date/format-rfc822 d Locale/US))))
    (testing "W3C formatting is GMT with trailing Z"
      (is (= "2005-07-19T17:00:42Z"
             (date/format-w3c-date-time d Locale/US))))
    (testing "repeated formatting is stable"
      (dotimes [_ 100]
        (is (= "Tue, 19 Jul 2005 17:00:42 GMT"
               (date/format-rfc822 d Locale/US)))
        (is (= "2005-07-19T17:00:42Z"
               (date/format-w3c-date-time d Locale/US)))))))

(deftest explicit-time-zone-parse-ignores-jvm-default
  (let [explicit-zone (TimeZone/getTimeZone "GMT+02:00")
        opts          {:time-zone explicit-zone}
        w3c-date      #inst "2005-07-19T00:00:00.000-00:00"
        rfc822-date   #inst "1970-01-01T00:00:02.000-00:00"]
    (doseq [default-zone ["UTC" "America/Los_Angeles" "Asia/Tokyo"]]
      (with-time-zone
        default-zone
        (fn []
          (is (= w3c-date
                 (date/parse-date "2005-07-19" Locale/US opts)))
          (is (= w3c-date
                 (date/parse-w3c-date-time "2005-07-19" Locale/US opts)))
          (is (= rfc822-date
                 (date/parse-rfc822 "Thu, 01 Jan 1970 00:00:02 GMT"
                                    Locale/US opts))))))))

(deftest explicit-time-zone-format-ignores-jvm-default
  (let [d     #inst "2005-07-19T17:00:42.000-00:00"
        gmt   (TimeZone/getTimeZone "GMT")
        plus2 (TimeZone/getTimeZone "GMT+02:00")]
    (doseq [default-zone ["UTC" "America/Los_Angeles" "Asia/Tokyo"]]
      (with-time-zone
        default-zone
        (fn []
          (is (= "2005-07-19T17:00:42Z"
                 (date/format-w3c-date-time d Locale/US {:time-zone gmt})))
          (is (= "2005-07-19T19:00:42Z"
                 (date/format-w3c-date-time d Locale/US {:time-zone plus2})))
          (is (= "Tue, 19 Jul 2005 19:00:42 GMT"
                 (date/format-rfc822 d Locale/US {:time-zone plus2})))
          (testing "default wrappers keep GMT policy"
            (is (= "2005-07-19T17:00:42Z"
                   (date/format-w3c-date-time d Locale/US)))
            (is (= "Tue, 19 Jul 2005 17:00:42 GMT"
                   (date/format-rfc822 d Locale/US)))))))))

(deftest explicit-parse-options-control-leniency-and-fallback
  (let [zone    (TimeZone/getTimeZone "UTC")
        lenient {:time-zone zone :lenient? true}
        strict  {:time-zone zone :lenient? false}]
    (testing "leniency is explicit"
      (is (= #inst "2005-03-02T00:00:00.000-00:00"
             (date/parse-date "2005-02-30" Locale/US lenient)))
      (is (nil? (date/parse-date "2005-02-30" Locale/US strict)))
      (is (nil? (date/parse-w3c-date-time "2005-02-30" Locale/US strict)))
      (is (= #inst "2005-03-02T00:00:00.000-00:00"
             (date/parse-date "2005-02-30" Locale/US))))
    (testing "RFC822 fallback locale is explicit"
      (is (= #inst "1970-01-01T00:00:02.000-00:00"
             (date/parse-rfc822 "Thu, 01 Jan 1970 00:00:02 GMT"
                                Locale/ITALIAN
                                {:time-zone zone :fallback-locale Locale/US})))
      (is (nil? (date/parse-rfc822 "Thu, 01 Jan 1970 00:00:02 GMT"
                                   Locale/ITALIAN
                                   {:time-zone zone :fallback-locale nil})))
      (is (= #inst "1970-01-01T00:00:02.000-00:00"
             (date/parse-rfc822 "Thu, 01 Jan 1970 00:00:02 GMT"
                                Locale/ITALIAN
                                {:time-zone zone}))))))

(deftest format-parse-round-trip-in-fixed-time-zone
  (let [zone     (TimeZone/getTimeZone "UTC")
        opts     {:time-zone zone}
        base     946684800
        span     (* 20 365 24 60 60)
        instants (doall
                  (for [i (range 200)]
                    (Date. (* 1000
                              (+ base
                                 (mod (* (inc i) 104729) span))))))]
    (doseq [d instants]
      (is (= d
             (date/parse-date (date/format-w3c-date-time d Locale/US opts)
                              Locale/US opts)))
      (is (= d
             (date/parse-date (date/format-rfc822 d Locale/US opts)
                              Locale/US opts))))))

(deftest explicit-options-reuse-thread-local-formatter
  (let [pattern "yyyy-MM-dd'T'HH:mmz"
        cached  (#'date/cached-formatter pattern Locale/US)]
    (date/parse-date "2005-07-19" Locale/US
                     {:time-zone (TimeZone/getTimeZone "GMT+02:00")
                      :lenient? false})
    (is (identical? cached (#'date/cached-formatter pattern Locale/US)))))

(def ^:private round-trip-locales
  [Locale/US Locale/ITALIAN Locale/GERMANY Locale/FRANCE])

(def ^:private round-trip-opts
  {:time-zone (TimeZone/getTimeZone "UTC")})

(defspec date-format-parse-round-trip-property 100
  (prop/for-all [seconds (gen/choose 946684800 1577836800)
                 locale  (gen/elements round-trip-locales)]
                (let [d   (Date. (long (* 1000 (long seconds))))
                      w3c (date/format-w3c-date-time d locale round-trip-opts)
                      rfc (date/format-rfc822 d locale round-trip-opts)]
                  (and (= d (date/parse-w3c-date-time w3c locale round-trip-opts))
                       (= d (date/parse-date w3c locale round-trip-opts))
                       (= d (date/parse-rfc822 rfc locale round-trip-opts))
                       (= d (date/parse-date rfc locale round-trip-opts))))))

(deftest nil-and-error-semantics-preserved
  (let [zone (TimeZone/getTimeZone "UTC")
        opts {:time-zone zone}]
    (is (thrown? NullPointerException (date/parse-date nil Locale/US)))
    (is (thrown? NullPointerException (date/parse-date nil Locale/US opts)))
    (is (thrown? NullPointerException (date/parse-rfc822 nil Locale/US)))
    (is (thrown? NullPointerException (date/parse-rfc822 nil Locale/US opts)))
    (is (thrown? NullPointerException (date/parse-w3c-date-time nil Locale/US)))
    (is (thrown? NullPointerException (date/parse-w3c-date-time nil Locale/US opts)))
    (is (thrown? NullPointerException (date/format-rfc822 nil Locale/US)))
    (is (thrown? NullPointerException (date/format-rfc822 nil Locale/US opts)))
    (is (thrown? NullPointerException (date/format-w3c-date-time nil Locale/US)))
    (is (thrown? NullPointerException (date/format-w3c-date-time nil Locale/US opts)))
    (is (nil? (date/parse-date "not a date" Locale/US opts)))
    (is (nil? (date/parse-rfc822 "not a date" Locale/US opts)))
    (is (nil? (date/parse-w3c-date-time "not a date" Locale/US opts)))
    (is (= (date/parse-date "2005-07-19" Locale/US)
           (date/parse-date "2005-07-19" Locale/US {})))))
