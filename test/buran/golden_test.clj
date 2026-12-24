(ns buran.golden-test
  (:require [buran.cli :as cli]
            [buran.core :as buran]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer :all])
  (:import [java.io File StringReader StringWriter]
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

(def ^:private github-golden
  (delay (read-edn-file (io/file "test/buran/golden/github-releases.edn"))))

(def ^:private edge-case-goldens
  (delay (read-edn-file (io/file "test/buran/golden/edge-cases.edn"))))

(defn- edge-case-golden [id]
  (some #(when (= id (:id %)) %) @edge-case-goldens))

(defn- cli-run
  ([args] (cli-run args nil))
  ([args stdin]
   (let [out (StringWriter.)
         err (StringWriter.)]
     (binding [*in*  (StringReader. (or stdin ""))
               *out* out
               *err* err]
       {:exit (cli/run-cli args)
        :out  (str out)
        :err  (str err)}))))

(defn- assert-cli-emit-result [outcome result]
  (let [{:keys [exit out err]} result]
    (if (map? outcome)
      (do
        (is (= 1 exit))
        (is (= "" out))
        (is (= (str "buran: " (:error-message outcome) "\n") err)))
      (do
        (is (= 0 exit))
        (is (= "" err))
        (is (= (str outcome "\n") out))))))

(defn- temp-output-path []
  (let [file (File/createTempFile "buran-cli-golden" ".xml")]
    (.delete file)
    (.deleteOnExit file)
    (.getPath file)))

(deftest cli-consume-fixture-goldens
  (doseq [^File file (fixture-golden-files)]
    (let [golden  (read-edn-file file)
          fixture (io/file "test/buran/fixtures" (:fixture golden))
          parsed  (:parsed golden)]
      (testing (.getName file)
        (let [{:keys [exit out err]} (cli-run ["consume" (.getPath fixture)])]
          (is (= 0 exit))
          (is (= "" err))
          (is (= (str (pr-str (buran/shrink parsed)) "\n") out)))))))

(deftest cli-consume-flag-goldens
  (let [golden  @github-golden
        fixture (io/file "test/buran/fixtures" (:fixture golden))
        xml     (slurp fixture)
        parsed  (:parsed golden)
        shrunk  (buran/shrink parsed)]
    (testing "--full from stdin prints full golden parsed map"
      (let [{:keys [exit out err]} (cli-run ["consume" "--full"] xml)]
        (is (= 0 exit))
        (is (= "" err))
        (is (= (str (pr-str parsed) "\n") out))))
    (testing "stdin dash shrinks by default"
      (let [{:keys [exit out err]} (cli-run ["consume" "-"] xml)]
        (is (= 0 exit))
        (is (= "" err))
        (is (= (str (pr-str shrunk) "\n") out))))
    (testing "--json prints exact shrunk JSON"
      (let [{:keys [exit out err]} (cli-run ["consume" "--json"] xml)]
        (is (= 0 exit))
        (is (= "" err))
        (is (= (str (cli/json-str shrunk) "\n") out))))
    (testing "--json --full prints exact full JSON"
      (let [{:keys [exit out err]} (cli-run ["consume" "--json" "--full"] xml)]
        (is (= 0 exit))
        (is (= "" err))
        (is (= (str (cli/json-str parsed) "\n") out))))))

(deftest cli-convert-fixture-goldens
  (let [golden  @github-golden
        fixture (io/file "test/buran/fixtures" (:fixture golden))
        path    (.getPath fixture)
        parsed  (:parsed golden)
        outputs (:outputs golden)]
    (testing "default type uses parsed feed type"
      (let [feed-type (get-in parsed [:info :feed-type])]
        (assert-cli-emit-result (get outputs [feed-type true])
                                (cli-run ["convert" path]))))
    (doseq [feed-type cli/feed-types
            pretty?   [true false]]
      (testing (str feed-type " pretty=" pretty?)
        (let [args (cond-> ["convert" path "--type" feed-type]
                     (not pretty?) (conj "--compact"))]
          (assert-cli-emit-result (get outputs [feed-type pretty?])
                                  (cli-run args)))))))

(deftest cli-produce-fixture-goldens
  (let [golden  @github-golden
        parsed  (:parsed golden)
        outputs (:outputs golden)]
    (doseq [feed-type cli/feed-types
            pretty?   [true false]]
      (testing (str feed-type " pretty=" pretty?)
        (let [feed (assoc-in parsed [:info :feed-type] feed-type)
              args (cond-> ["produce"]
                     (not pretty?) (conj "--compact"))]
          (assert-cli-emit-result (get outputs [feed-type pretty?])
                                  (cli-run args (pr-str feed))))))))

(deftest cli-to-goldens
  (let [golden      @github-golden
        fixture     (io/file "test/buran/fixtures" (:fixture golden))
        outputs     (:outputs golden)
        feed        (assoc-in (:parsed golden) [:info :feed-type] "rss_2.0")
        feed-path   (temp-output-path)
        convert-out (temp-output-path)
        produce-out (temp-output-path)]
    (try
      (spit feed-path (pr-str feed))
      (testing "convert --to writes exact pretty XML and nothing to stdout"
        (let [{:keys [exit out err]} (cli-run ["convert" (.getPath fixture)
                                               "--type" "rss_2.0"
                                               "--to" convert-out])]
          (is (= 0 exit))
          (is (= "" out))
          (is (= "" err))
          (is (= (get outputs ["rss_2.0" true]) (slurp convert-out)))))
      (testing "produce from file with --to --compact writes exact compact XML"
        (let [{:keys [exit out err]} (cli-run ["produce" feed-path
                                               "--to" produce-out
                                               "--compact"])]
          (is (= 0 exit))
          (is (= "" out))
          (is (= "" err))
          (is (= (get outputs ["rss_2.0" false]) (slurp produce-out)))))
      (finally
        (.delete (File. ^String feed-path))
        (.delete (File. ^String convert-out))
        (.delete (File. ^String produce-out))))))

(deftest cli-error-goldens
  (testing "invalid XML uses golden error message and exit 1"
    (let [{:keys [input message]} (edge-case-golden :invalid-xml)
          {:keys [exit out err]}  (cli-run ["consume"] input)]
      (is (= 1 exit))
      (is (= "" out))
      (is (= (str "buran: " message "\n") err))))
  (testing "invalid foreign markup uses golden error message and exit 1"
    (let [{:keys [feed message]} (edge-case-golden :invalid-foreign-markup)
          {:keys [exit out err]} (cli-run ["produce"] (pr-str feed))]
      (is (= 1 exit))
      (is (= "" out))
      (is (= (str "buran: " message "\n") err))))
  (testing "EDN that is not a map is rejected"
    (let [{:keys [exit out err]} (cli-run ["produce"] "42")]
      (is (= 1 exit))
      (is (= "" out))
      (is (= "buran: EDN input must be a feed map\n" err))))
  (testing "malformed EDN has stable error prefix"
    (let [{:keys [exit out err]} (cli-run ["produce"] "{")]
      (is (= 1 exit))
      (is (= "" out))
      (is (str/starts-with? err "buran: invalid EDN: "))
      (is (str/ends-with? err "\n"))))
  (testing "usage errors print exact stderr and exit 2"
    (let [fixture-path (str (io/file "test/buran/fixtures/github-releases.xml"))
          cases        [[["consume" "--nope"]
                         "buran: unknown option: --nope\nRun 'buran --help' for usage.\n"]
                        [["produce" "--to"]
                         "buran: option --to requires a value\nRun 'buran --help' for usage.\n"]
                        [["consume" "-H" "NoColon"]
                         "buran: invalid header (expected 'Name: Value'): NoColon\nRun 'buran --help' for usage.\n"]
                        [["consume" "a" "b"]
                         "buran: too many arguments\nRun 'buran --help' for usage.\n"]
                        [["convert" fixture-path "--type" "bogus"]
                         (str "buran: unknown feed type: bogus (expected one of: "
                              "atom_1.0, atom_0.3, rss_2.0, rss_1.0, rss_0.94, "
                              "rss_0.93, rss_0.92, rss_0.91U, rss_0.91N, rss_0.9)\n"
                              "Run 'buran --help' for usage.\n")]]]
      (doseq [[args expected-err] cases]
        (let [{:keys [exit out err]} (cli-run args)]
          (is (= 2 exit) (pr-str args))
          (is (= "" out) (pr-str args))
          (is (= expected-err err) (pr-str args))))))
  (testing "missing file reports a Throwable message with path prefix and exit 1"
    (let [missing-path "/no/such/buran-cli-fixture.xml"
          {:keys [exit out err]} (cli-run ["consume" missing-path])]
      (is (= 1 exit))
      (is (= "" out))
      (is (str/starts-with? err (str "buran: " missing-path)))
      (is (str/ends-with? err "\n")))))
