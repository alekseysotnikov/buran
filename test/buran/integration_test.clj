(ns buran.integration-test
  (:require
    [buran.core :as buran]
    [clojure.java.io :as io]
    [clojure.string :as str]
    [clojure.test :refer :all]))

(def fixtures
  [{:file               "arstechnica.xml"
    :title              "Ars Technica"
    :feed-type          "rss_2.0"
    :entries            20
    :feed-markup-count  3
    :feed-markup-tags   {:atom/link          1
                         :sy/updatePeriod    1
                         :sy/updateFrequency 1}
    :entry-markup-count 40
    :entry-markup-tags  {:slash/comments  20
                         :media/content   20
                         :media/thumbnail 20
                         :media/credit    20
                         :media/text      13}}
   {:file               "github-releases.xml"
    :title              "Release notes from buran"
    :feed-type          "atom_1.0"
    :entries            1
    :feed-markup-count  0
    :feed-markup-tags   {}
    :entry-markup-count 1
    :entry-markup-tags  {:media/thumbnail 1}}
   {:file               "hn-rss.xml"
    :title              "Hacker News"
    :feed-type          "rss_2.0"
    :entries            30
    :feed-markup-count  0
    :feed-markup-tags   {}
    :entry-markup-count 0
    :entry-markup-tags  {}}
   {:file               "nasa.xml"
    :title              "NASA"
    :feed-type          "rss_2.0"
    :entries            10
    :feed-markup-count  3
    :feed-markup-tags   {:atom/link          1
                         :sy/updatePeriod    1
                         :sy/updateFrequency 1}
    :entry-markup-count 0
    :entry-markup-tags  {}}
   {:file               "nytimes.xml"
    :title              "NYT > Top Stories"
    :feed-type          "rss_2.0"
    :entries            21
    :feed-markup-count  1
    :feed-markup-tags   {:atom/link 1}
    :entry-markup-count 73
    :entry-markup-tags  {:atom/link         21
                         :media/content     19
                         :media/credit      19
                         :media/description 14}}
   {:file               "rdf-slashdot.xml"
    :title              "Slashdot"
    :feed-type          "rss_0.9"
    :entries            15
    :feed-markup-count  0
    :feed-markup-tags   {}
    :entry-markup-count 0
    :entry-markup-tags  {}}
   {:file               "stackoverflow.xml"
    :title              "Active questions tagged clojure - Stack Overflow"
    :feed-type          "atom_1.0"
    :entries            30
    :feed-markup-count  1
    :feed-markup-tags   {:creativeCommons/license 1}
    :entry-markup-count 30
    :entry-markup-tags  {:re/rank 30}}
   {:file               "wired.xml"
    :title              "WIRED"
    :feed-type          "rss_2.0"
    :entries            50
    :feed-markup-count  1
    :feed-markup-tags   {:atom/link 1}
    :entry-markup-count 150
    :entry-markup-tags  {:media/content   50
                         :media/keywords  50
                         :media/thumbnail 50}}])

(defn- fixture-xml [file]
  (slurp (io/resource (str "buran/fixtures/" file))))

(defn- parse-fixture [file]
  (buran/consume {:from            (fixture-xml file)
                  :throw-exception true}))

(defn- produce-feed [feed pretty?]
  (buran/produce {:feed            feed
                  :pretty-print    pretty?
                  :throw-exception true}))

(defn- form-children [form]
  (if (map? (second form))
    (drop 2 form)
    (rest form)))

(defn- markup-tags [markup]
  (letfn [(walk [form]
            (when (and (vector? form) (keyword? (first form)))
              (cons (first form)
                    (mapcat walk (filter vector? (form-children form))))))]
    (frequencies (mapcat walk markup))))

(defn- forms-with-tag [tag markup]
  (letfn [(walk [form]
            (when (and (vector? form) (keyword? (first form)))
              (concat (when (= tag (first form)) [form])
                      (mapcat walk (filter vector? (form-children form))))))]
    (vec (mapcat walk markup))))

(defn- scalar? [x]
  (or (string? x) (number? x) (keyword? x) (symbol? x) (true? x) (false? x) (nil? x)))

(defn- valid-form? [form]
  (and (vector? form)
       (keyword? (first form))
       (let [[_ & more] form
             attrs?     (map? (first more))
             attrs      (if attrs? (first more) {})
             children   (if attrs? (rest more) more)]
         (and (every? keyword? (keys attrs))
              (every? scalar? (vals attrs))
              (every? #(or (string? %)
                           (and (vector? %) (valid-form? %)))
                      children)))))

(defn- form-text [form]
  (apply str (filter string? (form-children form))))

(deftest ^:integration real-fixtures-convert-to-hiccup
  (doseq [{:keys [file title feed-type entries feed-markup-count feed-markup-tags
                  entry-markup-count entry-markup-tags]}                          fixtures]
    (testing file
      (let [parsed       (parse-fixture file)
            feed-markup  (:foreign-markup parsed)
            entry-markup (mapcat :foreign-markup (:entries parsed))
            all-markup   (concat feed-markup entry-markup)]
        (is (= feed-type (get-in parsed [:info :feed-type])))
        (is (= title (get-in parsed [:info :title])))
        (is (= entries (count (:entries parsed))))
        (is (= feed-markup-count (count feed-markup)))
        (is (= feed-markup-tags (markup-tags feed-markup)))
        (is (= entry-markup-count (count entry-markup)))
        (is (= entry-markup-tags (markup-tags entry-markup)))
        (is (every? valid-form? all-markup))))))

(deftest ^:integration real-foreign-markup-namespaces-and-nesting
  (let [ars            (parse-fixture "arstechnica.xml")
        ars-entry-fm   (:foreign-markup (first (:entries ars)))
        media-content  (first (forms-with-tag :media/content ars-entry-fm))
        slash-comments (first (forms-with-tag :slash/comments ars-entry-fm))
        atom-link      (first (forms-with-tag :atom/link (:foreign-markup ars)))
        nasa           (parse-fixture "nasa.xml")
        update-period  (first (forms-with-tag :sy/updatePeriod (:foreign-markup nasa)))
        update-freq    (first (forms-with-tag :sy/updateFrequency (:foreign-markup nasa)))
        stack          (parse-fixture "stackoverflow.xml")
        license        (first (forms-with-tag :creativeCommons/license (:foreign-markup stack)))
        rank           (first (forms-with-tag :re/rank (:foreign-markup (first (:entries stack)))))]
    (testing "Ars Technica nested media and slash namespaces"
      (is (= "http://search.yahoo.com/mrss/" (get (second media-content) :xmlns/media)))
      (is (= "http://purl.org/rss/1.0/modules/slash/" (get (second slash-comments) :xmlns/slash)))
      (is (= [:media/thumbnail :media/credit :media/text]
             (mapv first (filter vector? (form-children media-content))))))
    (testing "Atom extension namespaces"
      (is (= "http://www.w3.org/2005/Atom" (get (second atom-link) :xmlns/atom))))
    (testing "Syndication namespace"
      (is (= "http://purl.org/rss/1.0/modules/syndication/" (get (second update-period) :xmlns/sy)))
      (is (= "http://purl.org/rss/1.0/modules/syndication/" (get (second update-freq) :xmlns/sy))))
    (testing "Stack Overflow extension namespaces"
      (is (= "http://backend.userland.com/creativeCommonsRssModule"
             (get (second license) :xmlns/creativeCommons)))
      (is (= "http://purl.org/atompub/rank/1.0" (get (second rank) :xmlns/re))))))

(deftest ^:integration real-feeds-roundtrip
  (doseq [{:keys [file]} fixtures
          pretty?        [false true]]
    (testing (str file " " (if pretty? "pretty-print" "compact"))
      (let [p1   (parse-fixture file)
            out1 (produce-feed p1 pretty?)
            p2   (buran/consume {:from            out1
                                 :throw-exception true})
            out2 (produce-feed p2 pretty?)
            p3   (buran/consume {:from            out2
                                 :throw-exception true})
            out3 (produce-feed p3 pretty?)]
        (is (str/starts-with? out1 "<?xml"))
        (is (= p1 p2))
        (is (= p2 p3))
        (is (= out2 out3))))))

(defn- whitespace-children [form]
  (filter #(and (string? %) (empty? (str/trim %))) (form-children form)))

(deftest ^:integration roundtrip-preserves-foreign-markup-whitespace
  (let [nasa        (parse-fixture "nasa.xml")
        nasa2       (buran/consume {:from            (produce-feed nasa false)
                                    :throw-exception true})
        ars         (parse-fixture "arstechnica.xml")
        ars2        (buran/consume {:from            (produce-feed ars false)
                                    :throw-exception true})
        period-form #(first (forms-with-tag :sy/updatePeriod (:foreign-markup %)))
        media-form  #(first (forms-with-tag :media/content
                                            (:foreign-markup (first (:entries %)))))]
    (testing "feed-level foreign markup text whitespace"
      (is (= "\n\thourly\t" (form-text (period-form nasa))))
      (is (= (form-text (period-form nasa))
             (form-text (period-form nasa2)))))
    (testing "entry foreign markup whitespace-only text nodes"
      (is (= ["\n" "\n"] (vec (whitespace-children (media-form ars)))))
      (is (= (vec (whitespace-children (media-form ars)))
             (vec (whitespace-children (media-form ars2))))))))

(deftest ^:integration roundtrip-preserves-missing-description
  (let [original (parse-fixture "github-releases.xml")
        reparsed (buran/consume {:from            (produce-feed original false)
                                 :throw-exception true})]
    (is (nil? (get-in original [:info :description])))
    (is (nil? (get-in reparsed [:info :description])))))
