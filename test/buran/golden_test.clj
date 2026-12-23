(ns buran.golden-test
  (:require [buran.core :as buran]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.test :refer :all])
  (:import [java.io File]
           [java.util Date Locale TimeZone]))

(defn- with-pinned-defaults [f]
  (let [original-time-zone (TimeZone/getDefault)
        original-locale    (Locale/getDefault)]
    (try
      (TimeZone/setDefault (TimeZone/getTimeZone "UTC"))
      (Locale/setDefault (Locale/US))
      (f)
      (finally
        (TimeZone/setDefault original-time-zone)
        (Locale/setDefault original-locale)))))

(use-fixtures :each with-pinned-defaults)

(defn- fixture-golden-files []
  (->> (.listFiles (io/file "test/buran/golden"))
       (filter #(and (.isFile ^File %)
                     (.endsWith (.getName ^File %) ".edn")
                     (not= "edge-cases.edn" (.getName ^File %))))
       (sort-by #(.getName ^File %))))

(defn- read-edn-file [^File file]
  (edn/read-string (slurp file)))

(defn- value-kind [x]
  (cond
    (nil? x)                  :nil
    (map? x)                  :map
    (vector? x)               :vector
    (sequential? x)           :seq
    (instance? Date x)        :date
    (string? x)               :string
    (keyword? x)              :keyword
    (symbol? x)               :symbol
    (number? x)               :number
    (or (true? x) (false? x)) :boolean
    :else                     :other))

(defn- shape-mismatches [expected actual path]
  (let [expected-kind (value-kind expected)
        actual-kind   (value-kind actual)]
    (cond
      (not= expected-kind actual-kind)
      [[path expected-kind actual-kind]]

      (= :map expected-kind)
      (let [expected-keys (set (keys expected))
            actual-keys   (set (keys actual))]
        (if (not= expected-keys actual-keys)
          [[path :keys (sort (map str expected-keys)) (sort (map str actual-keys))]]
          (mapcat (fn [k]
                    (shape-mismatches (get expected k) (get actual k) (conj path k)))
                  (sort-by str expected-keys))))

      (or (= :vector expected-kind) (= :seq expected-kind))
      (if (not= (count expected) (count actual))
        [[path :count (count expected) (count actual)]]
        (mapcat (fn [i]
                  (shape-mismatches (nth expected i) (nth actual i) (conj path i)))
                (range (count expected))))

      :else [])))

(defn- produce-outcome [feed pretty?]
  (let [result (buran/produce {:feed         feed
                               :pretty-print pretty?})]
    (if (map? result)
      (if (instance? Throwable (:error result))
        {:error-message (:message result)}
        {:unexpected-result result})
      result)))

(deftest fixture-goldens-match-current-engine
  (let [files (fixture-golden-files)]
    (is (= 8 (count files)))
    (doseq [^File file files]
      (let [golden      (read-edn-file file)
            fixture     (io/file "test/buran/fixtures" (:fixture golden))
            xml         (slurp fixture)
            parsed      (buran/consume {:from            xml
                                        :throw-exception true})
            mismatches  (shape-mismatches (:parsed golden) parsed [])
            output-keys (keys (:outputs golden))]
        (testing (.getName file)
          (is (= (:fixture golden)
                 (.getName ^File fixture)))
          (is (= (:parsed golden) parsed))
          (is (empty? mismatches)
              (str "collection shape mismatch at " (pr-str mismatches)))
          (is (= 20 (count output-keys)))
          (doseq [feed-type ["atom_0.3" "atom_1.0"
                             "rss_0.9" "rss_0.91N" "rss_0.91U"
                             "rss_0.92" "rss_0.93" "rss_0.94"
                             "rss_1.0" "rss_2.0"]
                  pretty?   [false true]]
            (let [key      [feed-type pretty?]
                  feed     (assoc-in parsed [:info :feed-type] feed-type)
                  actual   (produce-outcome feed pretty?)
                  expected (get (:outputs golden) key)]
              (is (contains? (:outputs golden) key)
                  (str "missing golden output " (pr-str key)))
              (is (= expected actual)
                  (str "output mismatch for " (pr-str key))))))))))

(defn- execute-edge-case [{:keys [kind input options feed]}]
  (case kind
    :consume
    {:value (buran/consume (merge {:from            input
                                   :throw-exception true}
                                  options))}

    :consume-error
    (buran/consume (merge {:from input} options))

    :consume-http-error
    (buran/consume-http input)

    :produce-error
    (buran/produce {:feed feed})))

(deftest edge-case-goldens-match-current-engine
  (let [cases (read-edn-file (io/file "test/buran/golden/edge-cases.edn"))]
    (is (seq cases))
    (doseq [{:keys [id kind parsed message] :as golden} cases]
      (let [actual (execute-edge-case golden)]
        (testing (str id " " kind)
          (case kind
            :consume
            (do
              (is (= parsed (:value actual)))
              (is (empty? (shape-mismatches parsed (:value actual) []))))

            (:consume-error :consume-http-error :produce-error)
            (do
              (is (= message (:message actual)))
              (is (instance? Throwable (:error actual)))
              (is (string? (:message actual))))))))))
