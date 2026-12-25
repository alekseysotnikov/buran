(ns buran.format.public-api-test
  (:require [buran.data :as data]
            [buran.format.common :as common]
            [buran.format.jdom :as jdom]
            [buran.format.model :as model]
            [buran.format.modules :as modules]
            [clojure.test :refer :all]))

(def ^:private common-public-vars
  '[dc-uri sy-uri
    new-rss-channel new-rss-image new-rss-guid new-rss-enclosure
    new-rss-category new-rss-cloud new-rss-text-input new-rss-source
    new-rss-description new-rss-content new-rss-item
    new-synd-content new-synd-link new-synd-person new-synd-category
    new-synd-image new-synd-enclosure new-synd-feed new-synd-entry
    new-dc-module new-sy-module copy-date normalize-uri clone-modules
    get-module get-dc-module get-sy-module get-in-dc-value
    set-sy-update-period
    parse-dc-module parse-sy-module parse-modules extract-foreign-markup
    generate-simple-element generate-dc-module generate-sy-module
    get-module-generator all-module-namespaces
    generate-module-namespace-defs generate-modules
    generate-feed-modules generate-item-modules generate-person-modules
    generate-foreign-markup check-length check-not-null-and-length
    purge-unused-namespace-declarations
    set-synd-categories buran->synd synd->buran rss-wire->synd
    wire->buran synd->wire buran->wire])

(def ^:private data-public-vars
  '[foreign-markup->hiccup foreign-markup->jdom2
    legacy-atom-link rss-description])

(deftest common-public-vars-preserved
  (doseq [sym common-public-vars]
    (is (some? (ns-resolve 'buran.format.common sym))
        (str "missing public var buran.format.common/" sym))))

(deftest data-public-vars-preserved
  (doseq [sym data-public-vars]
    (is (some? (ns-resolve 'buran.data sym))
        (str "missing public var buran.data/" sym))))

(deftest public-facades-use-direct-var-aliases
  (is (identical? common/new-rss-channel model/new-rss-channel))
  (is (identical? common/buran->synd model/buran->synd))
  (is (identical? common/parse-modules modules/parse-modules))
  (is (identical? common/generate-modules modules/generate-modules))
  (is (identical? common/generate-simple-element jdom/generate-simple-element))
  (is (identical? common/extract-foreign-markup jdom/extract-foreign-markup))
  (is (identical? data/foreign-markup->hiccup jdom/foreign-markup->hiccup))
  (is (identical? data/foreign-markup->jdom2 jdom/foreign-markup->jdom2))
  (is (identical? data/legacy-atom-link model/legacy-atom-link))
  (is (identical? data/rss-description model/rss-description)))
