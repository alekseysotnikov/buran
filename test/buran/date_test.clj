(ns buran.date-test
  (:require [buran.date :as date]
            [clojure.test :refer :all])
  (:import [java.util Date Locale TimeZone]))

(defn- with-utc [f]
  (let [previous (TimeZone/getDefault)]
    (try
      (TimeZone/setDefault (TimeZone/getTimeZone "UTC"))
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
