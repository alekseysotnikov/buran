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

(deftest date-formatting
  (let [d #inst "2005-07-19T17:00:42.000-00:00"]
    (testing "RFC822 formatting is GMT and English in US locale"
      (is (= "Tue, 19 Jul 2005 17:00:42 GMT"
             (date/format-rfc822 d Locale/US))))
    (testing "W3C formatting is GMT with trailing Z"
      (is (= "2005-07-19T17:00:42Z"
             (date/format-w3c-date-time d Locale/US))))))
