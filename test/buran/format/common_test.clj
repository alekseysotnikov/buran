(ns buran.format.common-test
  (:require [buran.data :as data]
            [buran.format.common :as common]
            [buran.xml :as xml]
            [clojure.test :refer :all])
  (:import [java.util Date Locale]
           [org.jdom2 Document Element Namespace]))

(def ^:private d1 (Date. 1000))
(def ^:private d2 (Date. 2000))
(def ^:private d3 (Date. 3000))

(defn- jdom-markup [hiccup]
  (data/foreign-markup->jdom2 hiccup))

(deftest wire-and-synd-default-shapes
  (testing "RSS wire constructors match ROME defaults"
    (let [channel (common/new-rss-channel "rss_2.0")
          image   (common/new-rss-image)
          guid    (common/new-rss-guid)
          enc     (common/new-rss-enclosure)
          cloud   (common/new-rss-cloud)
          item    (common/new-rss-item)]
      (is (= "rss_2.0" (:feed-type channel)))
      (is (nil? (:encoding channel)))
      (is (nil? (:style-sheet channel)))
      (is (= [] (:modules channel)))
      (is (= [] (:foreign-markup channel)))
      (is (= [] (:items channel)))
      (is (= -1 (:ttl channel)))
      (is (= -1 (:width image)))
      (is (= -1 (:height image)))
      (is (nil? (:description image)))
      (is (true? (:perma-link guid)))
      (is (= 0 (:length enc)))
      (is (= 0 (:port cloud)))
      (is (= [] (:enclosures item)))
      (is (= [] (:categories item)))
      (is (= [] (:foreign-markup item)))))
  (testing "Synd constructors match ROME defaults"
    (let [feed  (common/new-synd-feed)
          entry (common/new-synd-entry)
          link  (common/new-synd-link)
          enc   (common/new-synd-enclosure)
          image (common/new-synd-image)]
      (is (= [] (:entries feed)))
      (is (= [] (:modules feed)))
      (is (= [] (:foreign-markup feed)))
      (is (= [] (:categories entry)))
      (is (= [] (:contents entry)))
      (is (= [] (:enclosures entry)))
      (is (nil? (:title feed)))
      (is (nil? (:description feed)))
      (is (= 0 (:length link)))
      (is (= 0 (:length enc)))
      (is (nil? (:width image)))
      (is (nil? (:height image))))))

(deftest dc-and-sy-module-helpers
  (testing "DC module defaults and cloning"
    (let [dc (common/new-dc-module)]
      (is (= common/dc-uri (:uri dc)))
      (doseq [k [:titles :creators :subjects :descriptions :publishers
                 :contributors :dates :types :formats :identifiers :sources
                 :languages :relations :coverages :rights]]
        (is (= [] (get dc k)) (str k)))
      (let [modules [{:uri common/sy-uri :update-period "hourly" :update-frequency 1 :update-base nil}
                     dc]
            cloned  (common/clone-modules modules)]
        (is (= modules cloned))
        (is (not (identical? (first modules) (first cloned))))
        (is (nil? (common/clone-modules nil)))
        (is (= [] (common/clone-modules [])))
        (is (= "hourly"
               (:update-period (common/get-module cloned common/sy-uri))))
        (is (= dc (common/get-dc-module {:modules cloned})))
        (is (= {:uri common/sy-uri :update-period "hourly" :update-frequency 1 :update-base nil}
               (common/get-sy-module {:modules cloned}))))))
  (testing "Sy module defaults and period validation"
    (let [sy (common/new-sy-module)]
      (is (= common/sy-uri (:uri sy)))
      (is (nil? (:update-period sy)))
      (is (= 0 (:update-frequency sy)))
      (is (nil? (:update-base sy)))
      (is (= "daily" (:update-period (common/set-sy-update-period sy "daily"))))
      (is (thrown-with-msg? IllegalArgumentException
                            #"Invalid period \[sometimes\]"
                            (common/set-sy-update-period sy "sometimes")))
      (is (thrown-with-msg? IllegalArgumentException
                            #"Invalid period \[null\]"
                            (common/set-sy-update-period sy nil))))))

(deftest rss090-wire-to-buran-parity
  (let [foreign (jdom-markup [[:x/note {:xmlns/x "urn:x"} "feed"]])
        item-foreign (jdom-markup [[:x/item {:xmlns/x "urn:x"} "item"]])
        wire (assoc (common/new-rss-channel "rss_0.9")
                    :encoding "UTF-8"
                    :style-sheet "feed.xsl"
                    :title "Feed T"
                    :link "https://example.com/"
                    :description "Feed D"
                    :language "en"
                    :copyright "Copy"
                    :docs "Docs"
                    :managing-editor "editor@example.com"
                    :web-master "webmaster@example.com"
                    :generator "Gen"
                    :pub-date d1
                    :foreign-markup foreign
                    :image (assoc (common/new-rss-image)
                                  :title "Img"
                                  :url "https://example.com/i.png"
                                  :link "https://example.com/"
                                  :width 88
                                  :height 31
                                  :description "Logo")
                    :items [(assoc (common/new-rss-item)
                                   :title "Entry T"
                                   :link "https://example.com/1"
                                   :uri "urn:entry:1"
                                   :description {:type "text/html" :value "Entry D"}
                                   :content {:type "text/html" :value "Entry C"}
                                   :pub-date d2
                                   :categories [{:domain "urn:cats" :value "Cat"}]
                                   :enclosures [(assoc (common/new-rss-enclosure)
                                                       :url "https://example.com/a.mp3"
                                                       :type "audio/mpeg"
                                                       :length 12)]
                                   :foreign-markup item-foreign)])
        buran (common/wire->buran wire)
        info  (:info buran)
        entry (first (:entries buran))]
    (is (= "rss_0.9" (:feed-type info)))
    (is (= "UTF-8" (:encoding info)))
    (is (= "feed.xsl" (:style-sheet info)))
    (is (= "Feed T" (:title info)))
    (is (= "https://example.com/" (:link info)))
    (is (= "Feed D" (:description info)))
    (is (nil? (:language info)))
    (is (nil? (:copyright info)))
    (is (nil? (:docs info)))
    (is (nil? (:managing-editor info)))
    (is (nil? (:web-master info)))
    (is (nil? (:generator info)))
    (is (nil? (:published-date info)))
    (is (nil? (:author info)))
    (is (= () (:authors info)))
    (is (= () (:categories info)))
    (is (= {:title "Img" :url "https://example.com/i.png" :width 88
            :description nil :height 31 :link "https://example.com/"}
           (:image info)))
    (is (= [[:x/note {:xmlns/x "urn:x"} "feed"]]
           (:foreign-markup buran)))
    (is (= "Entry T" (:title entry)))
    (is (= "https://example.com/1" (:link entry)))
    (is (= "urn:entry:1" (:uri entry)))
    (is (nil? (:published-date entry)))
    (is (nil? (:description entry)))
    (is (= () (:contents entry)))
    (is (= "" (:author entry)))
    (is (= () (:categories entry)))
    (is (= () (:enclosures entry)))
    (is (= [[:x/item {:xmlns/x "urn:x"} "item"]]
           (:foreign-markup entry)))))

(deftest rss091-userland-and-netscape-wire-to-buran-parity
  (let [base-wire (assoc (common/new-rss-channel "rss_0.91U")
                         :title "T"
                         :link "L"
                         :description "D"
                         :language "en-US"
                         :copyright "Copy"
                         :docs "Docs"
                         :managing-editor "Ed"
                         :web-master "Web"
                         :generator "Gen"
                         :pub-date nil
                         :last-build-date d1
                         :categories [{:domain "urn:feed" :value "Wire Cat"}]
                         :image (assoc (common/new-rss-image)
                                       :title "Img"
                                       :url "U"
                                       :link "L"
                                       :description "Logo")
                         :items [(assoc (common/new-rss-item)
                                        :title "I"
                                        :link "IL"
                                        :comments "https://example.com/c"
                                        :pub-date d2
                                        :description {:type "text/plain" :value "Desc"}
                                        :content {:type "text/html" :value "Body"})
                                 (assoc (common/new-rss-item)
                                        :title "I2"
                                        :link "IL2"
                                        :modules [(assoc (common/new-dc-module)
                                                         :dates [d3])]
                                        :pub-date d1)])
        buran (common/wire->buran base-wire)
        info  (:info buran)
        [e1 e2] (:entries buran)]
    (is (= "rss_0.91U" (:feed-type info)))
    (is (= "en-US" (:language info)))
    (is (= "Copy" (:copyright info)))
    (is (= "Docs" (:docs info)))
    (is (= "Ed" (:managing-editor info)))
    (is (= "Web" (:web-master info)))
    (is (= "Gen" (:generator info)))
    (is (= d1 (:published-date info)))
    (is (= "Ed" (:author info)))
    (is (= () (:categories info)))
    (is (= "Logo" (get-in info [:image :description])))
    (is (= "https://example.com/c" (:comments e1)))
    (is (= {:mode nil :type "text/plain" :value "Desc"} (:description e1)))
    (is (= [{:mode nil :type "text/html" :value "Body"}] (:contents e1)))
    (is (= d2 (:published-date e1)))
    (is (= "I" (:title e1)))
    (is (= d3 (:published-date e2))))
  (testing "managing editor appends to existing DC creators preserving order and dedup"
    (let [wire (assoc (common/new-rss-channel "rss_0.91U")
                      :managing-editor "B"
                      :modules [(assoc (common/new-dc-module)
                                       :creators ["A" "B"])])
          synd (common/rss-wire->synd wire)]
      (is (= ["A" "B"] (get-in (common/get-dc-module synd) [:creators])))
      (is (= "A" (get-in (common/synd->buran synd) [:info :author]))))
    (let [wire (assoc (common/new-rss-channel "rss_0.91U")
                      :managing-editor "C"
                      :modules [(assoc (common/new-dc-module)
                                       :creators ["A" "B"])])
          synd (common/rss-wire->synd wire)]
      (is (= ["A" "B" "C"] (get-in (common/get-dc-module synd) [:creators]))))
    (let [wire (assoc (common/new-rss-channel "rss_0.91U")
                      :managing-editor "Ed")
          synd (common/rss-wire->synd wire)]
      (is (= ["Ed"] (get-in (common/get-dc-module synd) [:creators])))))
  (testing "rss_0.91N uses same conversion as userland"
    (let [wire (assoc (common/new-rss-channel "rss_0.91N")
                      :title "T" :language "en" :copyright "C")
          buran (common/wire->buran wire)]
      (is (= "rss_0.91N" (get-in buran [:info :feed-type])))
      (is (= "en" (get-in buran [:info :language])))
      (is (= "C" (get-in buran [:info :copyright]))))))

(deftest rss092-093-094-and-20-wire-to-buran-parity
  (testing "RSS 0.92 adds entry categories and enclosures only"
    (let [wire (assoc (common/new-rss-channel "rss_0.92")
                      :title "T"
                      :categories [{:domain "urn:feed" :value "Feed Cat"}]
                      :modules [(assoc (common/new-dc-module)
                                       :subjects [{:name "DC Cat" :taxonomy-uri "urn:dc"}])]
                      :items [(assoc (common/new-rss-item)
                                     :title "I"
                                     :categories [{:domain "urn:c" :value "Cat"}]
                                     :enclosures [(assoc (common/new-rss-enclosure)
                                                         :url "U" :type "audio/mpeg" :length 9)]
                                     :description {:type "text/html" :value "D"})])
          buran (common/wire->buran wire)
          entry (first (:entries buran))]
      (is (= [{:name "DC Cat" :taxonomy-uri "urn:dc"}] (get-in buran [:info :categories])))
      (is (= [{:name "Cat" :taxonomy-uri "urn:c"}] (:categories entry)))
      (is (= [{:url "U" :type "audio/mpeg" :length 9}] (:enclosures entry)))))
  (testing "RSS 0.93/0.94 copy item pubDate when entry has no DC date"
    (let [wire (assoc (common/new-rss-channel "rss_0.93")
                      :items [(assoc (common/new-rss-item)
                                     :title "I"
                                     :pub-date d1)])
          entry (first (:entries (common/wire->buran wire)))]
      (is (= d1 (:published-date entry)))))
  (testing "RSS 0.94/2.0 merge feed categories wire-first with DC subjects and dedup"
    (let [wire (assoc (common/new-rss-channel "rss_2.0")
                      :title "T"
                      :link "L"
                      :description "D"
                      :categories [{:domain "urn:a" :value "A"}
                                   {:domain "urn:b" :value "B"}]
                      :modules [(assoc (common/new-dc-module)
                                       :subjects [{:name "B" :taxonomy-uri "urn:b"}
                                                  {:name "C" :taxonomy-uri "urn:c"}])])
          buran (common/wire->buran wire)]
      (is (= [{:name "A" :taxonomy-uri "urn:a"}
              {:name "B" :taxonomy-uri "urn:b"}
              {:name "C" :taxonomy-uri "urn:c"}]
             (vec (get-in buran [:info :categories]))))))
  (testing "RSS 0.94 item author merges into DC creators after existing creators"
    (let [wire (assoc (common/new-rss-channel "rss_0.94")
                      :items [(assoc (common/new-rss-item)
                                     :title "I"
                                     :author "Item Author"
                                     :modules [(assoc (common/new-dc-module)
                                                      :creators ["DC Creator"])])
                              (assoc (common/new-rss-item)
                                     :title "I2"
                                     :author "Only Item Author")])
          [e1 e2] (:entries (common/wire->buran wire))
          synd (common/rss-wire->synd wire)
          entry-creators (mapv #(get-in (common/get-dc-module %) [:creators])
                               (:entries synd))]
      (is (= ["DC Creator" "Item Author"] (first entry-creators)))
      (is (= ["Only Item Author"] (second entry-creators)))
      (is (= "DC Creator" (:author e1)))
      (is (= "Only Item Author" (:author e2)))))
  (testing "RSS 0.94/2.0 guid mapping follows ROME rules"
    (let [wire (assoc (common/new-rss-channel "rss_2.0")
                      :items [(assoc (common/new-rss-item)
                                     :title "Perma no link"
                                     :guid (assoc (common/new-rss-guid)
                                                  :value "urn:1" :perma-link true))
                              (assoc (common/new-rss-item)
                                     :title "No perma no link"
                                     :guid (assoc (common/new-rss-guid)
                                                  :value "urn:2" :perma-link false))
                              (assoc (common/new-rss-item)
                                     :title "Perma with link"
                                     :link "https://example.com/3"
                                     :guid (assoc (common/new-rss-guid)
                                                  :value "urn:3" :perma-link true))
                              (assoc (common/new-rss-item)
                                     :title "No guid"
                                     :uri "urn:old"
                                     :link "https://example.com/4")])
          entries (:entries (common/wire->buran wire))]
      (is (= ["urn:1" "urn:1"] ((juxt :uri :link) (nth entries 0))))
      (is (= ["urn:2" nil] ((juxt :uri :link) (nth entries 1))))
      (is (= ["urn:3" "https://example.com/3"] ((juxt :uri :link) (nth entries 2))))
      (is (= ["https://example.com/4" "https://example.com/4"]
             ((juxt :uri :link) (nth entries 3)))))))

(deftest rss10-wire-to-buran-parity
  (let [wire (assoc (common/new-rss-channel "rss_1.0")
                    :title "T"
                    :link "https://example.com/"
                    :uri "urn:feed"
                    :description "D"
                    :language "en"
                    :copyright "Copy"
                    :modules [(assoc (common/new-dc-module)
                                     :languages ["dc-en"]
                                     :dates [d1])]
                    :items [(assoc (common/new-rss-item)
                                   :title "I"
                                   :link "https://example.com/1"
                                   :uri "urn:item"
                                   :pub-date d2
                                   :categories [{:domain "urn:c" :value "Cat"}]
                                   :description {:type "text/html" :value "Desc"}
                                   :content {:type "text/html" :value "Body"})])
        buran (common/wire->buran wire)
        info  (:info buran)
        entry (first (:entries buran))]
    (is (= "rss_1.0" (:feed-type info)))
    (is (= "urn:feed" (:uri info)))
    (is (= "https://example.com/" (:link info)))
    (is (= "dc-en" (:language info)))
    (is (nil? (:copyright info)))
    (is (= d1 (:published-date info)))
    (is (= "urn:item" (:uri entry)))
    (is (nil? (:published-date entry)))
    (is (= {:mode nil :type "text/html" :value "Desc"} (:description entry)))
    (is (= [{:mode nil :type "text/html" :value "Body"}] (:contents entry)))
    (is (= () (:categories entry))))
  (testing "RSS 1.0 feed URI falls back to channel link"
    (let [wire (assoc (common/new-rss-channel "rss_1.0")
                      :title "T" :link "https://example.com/")
          buran (common/wire->buran wire)]
      (is (= "https://example.com/" (get-in buran [:info :uri]))))))

(deftest synd-buran-conversion-and-foreign-markup
  (testing "Buran to synd maps all RSS fields and module values"
    (let [feed {:info {:feed-type "rss_2.0"
                       :web-master "Web"
                       :encoding "UTF-8"
                       :title "Title"
                       :categories [{:name "Cat" :taxonomy-uri "urn:cat"}]
                       :generator "Gen"
                       :contributors [{:name "Contrib" :email "c@example.com" :uri "urn:c"}]
                       :published-date d1
                       :copyright "Copy"
                       :image {:title "Img" :url "https://example.com/i.png"
                               :width 88 :description "Logo" :height 31 :link "L"}
                       :uri "urn:feed"
                       :links [{:hreflang nil :title nil :href "H" :type "text/html"
                                :rel "alternate" :length 0}]
                       :author "Feed Author"
                       :description nil
                       :docs "Docs"
                       :style-sheet "feed.xsl"
                       :authors [{:name "Feed Author" :email "a@example.com" :uri "urn:a"}]
                       :language "en"
                       :icon {:title "Icon" :url "https://example.com/icon.png"
                              :width 16 :description nil :height 16 :link nil}
                       :link "https://example.com/"
                       :managing-editor "Ed"}
                :entries [{:title "Entry"
                           :link "https://example.com/1"
                           :uri "urn:entry"
                           :categories [{:name "Entry Cat" :taxonomy-uri "urn:ec"}]
                           :comments "https://example.com/1#comments"
                           :contributors [{:name "EC" :email nil :uri nil}]
                           :contents [{:mode nil :type "text/html" :value "Body"}]
                           :published-date d2
                           :description {:mode nil :type "text/plain" :value "Desc"}
                           :links [{:href "L" :rel "self" :type nil :title nil :hreflang nil :length 0}]
                           :author "Ignored"
                           :authors [{:name "Entry Author" :email "e@example.com" :uri nil}]
                           :enclosures [{:url "https://example.com/a.mp3" :type "audio/mpeg" :length 12}]
                           :updated-date nil}
                          {:title "Entry 2" :link "L2" :uri "U2" :author ""
                           :foreign-markup [[:x/note {:xmlns/x "urn:x"} "item"]]}]
                :foreign-markup [[:x/note {:xmlns/x "urn:x"} "feed"]]}
          synd (common/buran->synd feed)]
      (is (= "rss_2.0" (:feed-type synd)))
      (is (= "Title" (:value (:title synd))))
      (is (= "" (:value (:description synd))))
      (is (= "https://example.com/" (:link synd)))
      (is (= "urn:feed" (:uri synd)))
      (is (= "Web" (:web-master synd)))
      (is (= "Ed" (:managing-editor synd)))
      (is (= "Docs" (:docs synd)))
      (is (= "Gen" (:generator synd)))
      (is (= "feed.xsl" (:style-sheet synd)))
      (is (= "UTF-8" (:encoding synd)))
      (is (= {:name "Feed Author" :email "a@example.com" :uri "urn:a"}
             (first (:authors synd))))
      (is (= {:name "Contrib" :email "c@example.com" :uri "urn:c"}
             (first (:contributors synd))))
      (is (= "H" (:href (first (:links synd)))))
      (is (= 0 (:length (first (:links synd)))))
      (let [dc (common/get-dc-module synd)]
        (is (= ["Feed Author"] (:creators dc)))
        (is (= ["Copy"] (:rights dc)))
        (is (= ["en"] (:languages dc)))
        (is (= [d1] (:dates dc)))
        (is (= [{:name "Cat" :taxonomy-uri "urn:cat"}] (:subjects dc))))
      (is (= "https://example.com/i.png" (get-in synd [:image :url])))
      (is (= 88 (get-in synd [:image :width])))
      (is (= "Logo" (get-in synd [:image :description])))
      (is (= "https://example.com/icon.png" (get-in synd [:icon :url])))
      (is (= [[:x/note {:xmlns/x "urn:x"} "feed"]] (data/foreign-markup->hiccup (:foreign-markup synd))))
      (is (every? #(instance? Element %) (:foreign-markup synd)))
      (let [entries (:entries synd)
            e1 (first entries)
            e2 (second entries)]
        (is (= "Entry" (:value (:title e1))))
        (is (= "https://example.com/1" (:link e1)))
        (is (= "urn:entry" (:uri e1)))
        (is (= "https://example.com/1#comments" (:comments e1)))
        (is (= {:mode nil :type "text/plain" :value "Desc"} (:description e1)))
        (is (= [{:mode nil :type "text/html" :value "Body"}] (:contents e1)))
        (is (= [{:name "Entry Cat" :taxonomy-uri "urn:ec"}] (:categories e1)))
        (is (= "https://example.com/a.mp3" (get-in e1 [:enclosures 0 :url])))
        (is (= 12 (get-in e1 [:enclosures 0 :length])))
        (is (= d2 (common/get-in-dc-value e1 :dates)))
        (let [dc1 (common/get-dc-module e1)]
          (is (= ["Ignored"] (:creators dc1))))
        (is (instance? Element (first (:foreign-markup e2))))
        (is (= [[:x/note {:xmlns/x "urn:x"} "item"]]
               (data/foreign-markup->hiccup (:foreign-markup e2)))))))
  (testing "synd to Buran produces canonical Buran map shape"
    (let [synd (-> (common/new-synd-feed)
                   (assoc :feed-type "rss_2.0"
                          :title (common/new-synd-content nil "T")
                          :description (common/new-synd-content nil "D")
                          :link "L"
                          :entries [(assoc (common/new-synd-entry)
                                           :title (common/new-synd-content nil "I")
                                           :link "IL")])
                   (common/set-synd-categories [{:name "Cat" :taxonomy-uri nil}]))
          buran (common/synd->buran synd)
          info (:info buran)
          entry (first (:entries buran))]
      (is (= "rss_2.0" (:feed-type info)))
      (is (= "T" (:title info)))
      (is (= "D" (:description info)))
      (is (= "L" (:link info)))
      (is (= nil (:author info)))
      (is (= () (:authors info)))
      (is (= [{:name "Cat" :taxonomy-uri nil}] (:categories info)))
      (is (= "I" (:title entry)))
      (is (= "" (:author entry)))
      (is (= () (:contents entry)))
      (is (= () (:links entry)))
      (is (= () (:enclosures entry)))))
  (testing "RSS description default applies only to RSS feed types"
    (is (= "" (:value (:description (common/buran->synd {:info {:feed-type "rss_2.0" :description nil}})))))
    (is (nil? (:value (:description (common/buran->synd {:info {:feed-type "atom_1.0" :description nil}}))))))
  (testing "invalid Hiccup is preserved as ::invalid-hiccup"
    (let [ex (try
               (common/buran->synd {:info {:feed-type "rss_2.0"}
                                    :foreign-markup [[:plain {} :bad]]})
               nil
               (catch clojure.lang.ExceptionInfo e e))]
      (is (some? ex))
      (is (= :buran.data/invalid-hiccup (:type (ex-data ex))))
      (is (= "Hiccup child must be a string or form" (.getMessage ex)))))
  (testing "legacy atom link selection in synd to Buran"
    (let [links [{:rel "self" :href "https://example.com/self" :length 0}
                 {:rel "alternate" :href "https://example.com/alt" :length 0}]
          atom-synd (-> (common/new-synd-feed)
                        (assoc :feed-type "atom_1.0" :link "direct" :links links))
          rss-synd  (-> (common/new-synd-feed)
                        (assoc :feed-type "rss_2.0" :link "direct" :links links))]
      (is (= "https://example.com/alt"
             (get-in (common/synd->buran atom-synd) [:info :link])))
      (is (= "direct"
             (get-in (common/synd->buran rss-synd) [:info :link]))))))

(deftest reverse-converters-buran-to-wire-parity
  (testing "RSS 2.0 reverse conversion maps fields, guid, author, comments, modules"
    (let [buran {:info {:feed-type "rss_2.0"
                        :title "T"
                        :link "https://example.com/"
                        :description nil
                        :language "en"
                        :copyright "Copy"
                        :published-date d1
                        :author "Feed Author"
                        :categories [{:name "Feed Cat" :taxonomy-uri "urn:fc"}]
                        :image {:title "Img" :url "U" :width 88 :description "Logo" :height 31 :link "L"}
                        :managing-editor "Ed"
                        :web-master "Web"
                        :docs "Docs"
                        :generator "Gen"
                        :authors [{:name "Override Ed" :email "oe@example.com" :uri nil}]}
                 :entries [{:title "I1"
                            :link "https://example.com/1"
                            :uri "urn:1"
                            :comments "direct-comments"
                            :published-date d2
                            :categories [{:name "Entry Cat" :taxonomy-uri "urn:ec"}]
                            :enclosures [{:url "https://example.com/a.mp3" :type "audio/mpeg" :length 12}]
                            :authors [{:name "Entry Author" :email "entry@example.com" :uri nil}]
                            :links [{:rel "comments" :href "https://example.com/1#comments" :type "text/html" :length 0}
                                    {:rel "self" :href "self" :length 0}]}
                           {:title "I2"
                            :link "https://example.com/2"
                            :comments "direct-2"
                            :links [{:rel "comments" :href "link-2" :type "application/rss+xml" :length 0}]
                            :foreign-markup [[:x/note {:xmlns/x "urn:x"} "item"]]}]
                 :foreign-markup [[:x/note {:xmlns/x "urn:x"} "feed"]]}
          wire (common/buran->wire buran)
          [i1 i2] (:items wire)]
      (is (= "rss_2.0" (:feed-type wire)))
      (is (= "T" (:title wire)))
      (is (= "https://example.com/" (:link wire)))
      (is (= "" (:description wire)))
      (is (= "en" (:language wire)))
      (is (= "Copy" (:copyright wire)))
      (is (= d1 (:pub-date wire)))
      (is (= "Web" (:web-master wire)))
      (is (= "Override Ed" (:managing-editor wire)))
      (is (= "Docs" (:docs wire)))
      (is (= "Gen" (:generator wire)))
      (is (= [{:domain "urn:fc" :value "Feed Cat"}] (:categories wire)))
      (is (= {:domain nil :value nil} (common/new-rss-category)) "sanity")
      (is (= "Logo" (get-in wire [:image :description])))
      (is (= 88 (get-in wire [:image :width])))
      (is (every? #(instance? Element %) (:foreign-markup wire)))
      (is (= "https://example.com/1" (:link i1)))
      (is (= "urn:1" (:uri i1)))
      (is (= {:value "urn:1" :perma-link false} (:guid i1)))
      (is (= "https://example.com/1#comments" (:comments i1)))
      (is (= "entry@example.com" (:author i1)))
      (is (= d2 (:pub-date i1)))
      (is (= [{:domain "urn:ec" :value "Entry Cat"}] (:categories i1)))
      (is (= [{:url "https://example.com/a.mp3" :length 12 :type "audio/mpeg"}] (:enclosures i1)))
      (is (= "direct-2" (:comments i2)))
      (is (= {:value "https://example.com/2" :perma-link true} (:guid i2)))
      (is (= [[:x/note {:xmlns/x "urn:x"} "item"]]
             (data/foreign-markup->hiccup (:foreign-markup i2))))
      (let [dc (common/get-dc-module wire)]
        (is (some? dc))
        (is (= ["Feed Author"] (:creators dc)))
        (is (= [d1] (:dates dc)))
        (is (= ["Copy"] (:rights dc)))
        (is (= ["en"] (:languages dc)))
        (is (= [{:name "Feed Cat" :taxonomy-uri "urn:fc"}] (:subjects dc))))))
  (testing "RSS 1.0 reverse keeps its limited feed/item field set"
    (let [buran {:info {:feed-type "rss_1.0"
                        :title "T"
                        :link "L"
                        :uri "U"
                        :description "D"
                        :language "en"
                        :entries []}
                 :entries [{:title "I"
                            :link "IL"
                            :uri "IU"
                            :description {:mode nil :type "text/html" :value "Desc"}
                            :contents [{:mode nil :type "text/html" :value "Body"}]
                            :published-date d1
                            :comments "C"
                            :authors [{:name "A" :email "a@example.com" :uri nil}]}]}
          wire (common/buran->wire buran)
          item (first (:items wire))]
      (is (= "U" (:uri wire)))
      (is (= "L" (:link wire)))
      (is (= "D" (:description wire)))
      (is (nil? (:language wire)))
      (is (nil? (:pub-date wire)))
      (is (= "IU" (:uri item)))
      (is (= "Desc" (get-in item [:description :value])))
      (is (= "Body" (get-in item [:content :value])))
      (is (nil? (:pub-date item)))
      (is (nil? (:comments item)))
      (is (nil? (:guid item)))
      (is (nil? (:author item))))
    (let [wire (common/buran->wire {:info {:feed-type "rss_1.0" :title "T" :link "L"}})]
      (is (= "L" (:uri wire)))))
  (testing "RSS 0.91U reverse uses authors[0].name for managing editor"
    (let [wire (common/buran->wire
                {:info {:feed-type "rss_0.91U"
                        :title "T"
                        :link "L"
                        :description "D"
                        :language "en"
                        :copyright "C"
                        :published-date d1
                        :docs "Docs"
                        :managing-editor "Ed"
                        :web-master "Web"
                        :generator "Gen"
                        :authors [{:name "Override" :email "o@example.com" :uri nil}]}})]
      (is (= "en" (:language wire)))
      (is (= "C" (:copyright wire)))
      (is (= d1 (:pub-date wire)))
      (is (= "Docs" (:docs wire)))
      (is (= "Web" (:web-master wire)))
      (is (= "Gen" (:generator wire)))
      (is (= "Override" (:managing-editor wire)))))
  (testing "unknown and nil feed types match ROME errors"
    (is (thrown-with-msg? IllegalArgumentException
                          #"Feed type cannot be null"
                          (common/buran->wire {:info {:feed-type nil}})))
    (is (thrown-with-msg? IllegalArgumentException
                          #"Invalid feed type \[rss_9\.9\]"
                          (common/buran->wire {:info {:feed-type "rss_9.9"}})))))

(deftest uri-and-date-helpers
  (is (nil? (common/normalize-uri nil)))
  (is (= "https://example.com/" (common/normalize-uri "https://example.com/")))
  (let [d (Date. 12345)
        c (common/copy-date d)]
    (is (= d c))
    (is (not (identical? d c)))
    (is (nil? (common/copy-date nil)))))

(deftest dc-module-generation-parity
  (let [dc-ns    (Namespace/getNamespace "dc" common/dc-uri)
        rdf-uri  "http://www.w3.org/1999/02/22-rdf-syntax-ns#"
        taxo-uri "http://purl.org/rss/1.0/modules/taxonomy/"
        rdf-ns   (Namespace/getNamespace "rdf" rdf-uri)
        taxo-ns  (Namespace/getNamespace "taxo" taxo-uri)
        module   (assoc (common/new-dc-module)
                        :titles ["Title 1" "Title 2"]
                        :creators ["Creator 1" "Creator 2"]
                        :subjects [{:name "Plain" :taxonomy-uri nil}
                                   {:name "Typed" :taxonomy-uri "urn:taxonomy"}]
                        :descriptions ["Desc 1" "Desc 2"]
                        :publishers ["Pub 1" "Pub 2"]
                        :contributors ["Contrib 1" "Contrib 2"]
                        :dates [d1 d2]
                        :types ["Type 1" "Type 2"]
                        :formats ["format/1" "format/2"]
                        :identifiers ["id-1" "id-2"]
                        :sources ["src-1" "src-2"]
                        :languages ["en" "fr"]
                        :relations ["rel-1" "rel-2"]
                        :coverages ["cov-1" "cov-2"]
                        :rights ["Rights 1" "Rights 2"])
        root     (Element. "root")
        result   (common/generate-dc-module module root)
        children (.getChildren root)]
    (is (identical? root result))
    (is (= ["title" "title" "creator" "creator" "subject" "subject"
            "description" "description" "publisher" "publisher"
            "contributor" "contributor" "date" "date" "type" "type"
            "format" "format" "identifier" "identifier" "source" "source"
            "language" "language" "relation" "relation"
            "coverage" "coverage" "rights" "rights"]
           (mapv #(.getName ^Element %) children)))
    (is (every? #(and (= common/dc-uri (.getNamespaceURI ^Element %))
                      (= "dc" (.getNamespacePrefix ^Element %)))
                children))
    (is (= ["Title 1" "Title 2"]
           (mapv #(.getText ^Element %) (.getChildren root "title" dc-ns))))
    (is (= ["1970-01-01T00:00:01Z" "1970-01-01T00:00:02Z"]
           (mapv #(.getText ^Element %) (.getChildren root "date" dc-ns))))
    (let [[plain typed] (vec (.getChildren root "subject" dc-ns))
          description (.getChild typed "Description" rdf-ns)
          topic       (.getChild description "topic" taxo-ns)
          value       (.getChild description "value" rdf-ns)]
      (is (= "Plain" (.getText plain)))
      (is (empty? (.getChildren plain)))
      (is (= "urn:taxonomy" (.getAttributeValue topic "resource" rdf-ns)))
      (is (= "Typed" (.getText value))))
    (is (= ["Creator 1" "Creator 2"]
           (mapv #(.getText ^Element %) (.getChildren root "creator" dc-ns))))
    (is (= ["Rights 1" "Rights 2"]
           (mapv #(.getText ^Element %) (.getChildren root "rights" dc-ns)))))
  (testing "first-value presence checks match ROME"
    (let [module (assoc (common/new-dc-module)
                        :titles [nil "Hidden"]
                        :creators ["Shown"]
                        :dates [nil d1]
                        :rights [nil "Hidden"])
          root   (Element. "root")]
      (common/generate-dc-module module root)
      (is (= ["creator"]
             (mapv #(.getName ^Element %) (.getChildren root)))))
    (is (empty? (.getChildren
                 (common/generate-dc-module
                  (common/new-dc-module)
                  (Element. "root")))))))

(deftest sy-module-generation-parity
  (let [root     (Element. "root")
        module   (assoc (common/new-sy-module)
                        :update-period "hourly"
                        :update-frequency 1
                        :update-base d1)
        result   (common/generate-sy-module module root)
        children (.getChildren root)]
    (is (identical? root result))
    (is (= ["updatePeriod" "updateFrequency" "updateBase"]
           (mapv #(.getName ^Element %) children)))
    (is (= ["hourly" "1" "1970-01-01T00:00:01Z"]
           (mapv #(.getText ^Element %) children)))
    (is (every? #(and (= common/sy-uri (.getNamespaceURI ^Element %))
                      (= "sy" (.getNamespacePrefix ^Element %)))
                children)))
  (testing "updateFrequency is always emitted and defaults to 0"
    (let [root (Element. "root")]
      (common/generate-sy-module
       (assoc (common/new-sy-module) :update-frequency 0)
       root)
      (is (= ["updateFrequency"]
             (mapv #(.getName ^Element %) (.getChildren root))))
      (is (= ["0"] (mapv #(.getText ^Element %) (.getChildren root)))))
    (let [root (Element. "root")]
      (common/generate-sy-module {:uri common/sy-uri :update-frequency nil} root)
      (is (= ["updateFrequency"]
             (mapv #(.getName ^Element %) (.getChildren root))))
      (is (= ["0"] (mapv #(.getText ^Element %) (.getChildren root)))))))

(deftest module-generator-lookup-and-namespace-collection
  (let [dc-gen (common/get-module-generator common/dc-uri)
        sy-gen (common/get-module-generator common/sy-uri)]
    (is (= common/dc-uri (:uri dc-gen)))
    (is (= common/sy-uri (:uri sy-gen)))
    (is (fn? (:generate dc-gen)))
    (is (fn? (:generate sy-gen)))
    (is (nil? (common/get-module-generator "urn:unknown")))
    (is (= #{common/dc-uri common/sy-uri}
           (set (map :uri (keep common/get-module-generator
                                [common/dc-uri common/sy-uri "urn:unknown"]))))))
  (let [rdf-uri  "http://www.w3.org/1999/02/22-rdf-syntax-ns#"
        taxo-uri "http://purl.org/rss/1.0/modules/taxonomy/"
        all      (common/all-module-namespaces)]
    (is (= #{["dc" common/dc-uri]
             ["rdf" rdf-uri]
             ["taxo" taxo-uri]
             ["sy" common/sy-uri]}
           (set (map (juxt #(.getPrefix ^Namespace %) #(.getURI ^Namespace %)) all))))
    (is (= 4 (count all))))
  (testing "namespace declarations are added for all or selected generators"
    (let [root (Element. "root")]
      (is (identical? root (common/generate-module-namespace-defs root)))
      (is (= #{"dc" "rdf" "taxo" "sy"}
             (set (map #(.getPrefix ^Namespace %)
                       (.getAdditionalNamespaces root))))))
    (let [root (Element. "root")]
      (common/generate-module-namespace-defs root [common/dc-uri])
      (is (= #{"dc" "rdf" "taxo"}
             (set (map #(.getPrefix ^Namespace %)
                       (.getAdditionalNamespaces root))))))
    (let [root (Element. "root")]
      (common/generate-module-namespace-defs root [common/sy-uri])
      (is (= #{"sy"}
             (set (map #(.getPrefix ^Namespace %)
                       (.getAdditionalNamespaces root))))))))

(deftest module-generation-dispatch-and-unknown-uris
  (let [dc     (assoc (common/new-dc-module) :titles ["DC Title"] :dates [d1])
        sy     (assoc (common/new-sy-module) :update-period "daily" :update-frequency 2)
        root   (Element. "root")
        result (common/generate-modules [{:uri "urn:unknown" :value "ignored"} dc sy] root)]
    (is (identical? root result))
    (is (= ["title" "date" "updatePeriod" "updateFrequency"]
           (mapv #(.getName ^Element %) (.getChildren root))))
    (is (= ["DC Title" "1970-01-01T00:00:01Z" "daily" "2"]
           (mapv #(.getText ^Element %) (.getChildren root)))))
  (let [root (Element. "root")]
    (common/generate-modules
     [(assoc (common/new-dc-module) :titles ["Ignored"])
      (assoc (common/new-sy-module) :update-frequency 3)]
     root
     [common/sy-uri])
    (is (= ["updateFrequency"]
           (mapv #(.getName ^Element %) (.getChildren root)))))
  (testing "feed, item, and person wrappers share static dispatch"
    (let [root (Element. "root")]
      (common/generate-feed-modules
       [(assoc (common/new-dc-module) :creators ["Feed"])] root)
      (common/generate-item-modules
       [(assoc (common/new-dc-module) :creators ["Item"])] root)
      (common/generate-person-modules
       [(assoc (common/new-dc-module) :creators ["Person"])] root)
      (is (= ["Feed" "Item" "Person"]
             (mapv #(.getText ^Element %) (.getChildren root)))))))

(deftest shared-element-and-constraint-helpers
  (let [ns (Namespace/getNamespace "rss" "urn:rss")
        e1 (common/generate-simple-element "title" "Hello" ns)
        e2 (common/generate-simple-element ns "description" "World")
        e3 (common/generate-simple-element "empty" nil ns)]
    (is (instance? Element e1))
    (is (= ["title" "Hello" "rss" "urn:rss"]
           [(.getName e1) (.getText e1)
            (.getNamespacePrefix e1) (.getNamespaceURI e1)]))
    (is (= ["description" "World"] [(.getName e2) (.getText e2)]))
    (is (= "" (.getText e3))))
  (let [no-ns  Namespace/NO_NAMESPACE
        parent (Element. "channel" no-ns)]
    (is (nil? (common/check-length "rss_2.0" parent "title" 1 100)))
    (is (thrown-with-msg?
         IllegalArgumentException
         #"^Invalid rss_2\.0 feed, missing channel title$"
         (common/check-not-null-and-length "rss_2.0" parent "title" 0 100)))
    (.addContent parent (common/generate-simple-element "title" "" no-ns))
    (is (thrown-with-msg?
         IllegalArgumentException
         #"^Invalid rss_0\.91U feed, channel titleshort of 1 length$"
         (common/check-not-null-and-length "rss_0.91U" parent "title" 1 100)))
    (is (nil? (common/check-length "rss_0.91U" parent "title" 0 100)))
    (is (nil? (common/check-length "rss_0.91U" parent "link" 1 500))))
  (let [no-ns      Namespace/NO_NAMESPACE
        parent     (Element. "channel" no-ns)
        long-title (apply str (repeat 101 "x"))]
    (.addContent parent (common/generate-simple-element "title" long-title no-ns))
    (is (thrown-with-msg?
         IllegalArgumentException
         #"^Invalid rss_0\.92 feed, channel titleexceeds 100 length$"
         (common/check-not-null-and-length "rss_0.92" parent "title" 1 100)))
    (is (nil? (common/check-length "rss_0.92" parent "title" 1 -1))))
  (let [ns     (Namespace/getNamespace "urn:rss09")
        parent (Element. "channel" ns)]
    (.addContent parent (common/generate-simple-element "title" "T" ns))
    (is (nil? (common/check-not-null-and-length "rss_0.9" parent "title" 1 40)))))

(deftest namespace-purge-and-foreign-markup
  (let [dc-ns   (Namespace/getNamespace "dc" common/dc-uri)
        sy-ns   (Namespace/getNamespace "sy" common/sy-uri)
        x-ns    (Namespace/getNamespace "x" "urn:x")
        root    (Element. "root")
        _       (.addNamespaceDeclaration root dc-ns)
        _       (.addNamespaceDeclaration root sy-ns)
        _       (.addNamespaceDeclaration root x-ns)
        wrapper (Element. "wrapper")
        _       (.addContent root wrapper)
        _       (.addContent wrapper (Element. "title" dc-ns))
        result  (common/purge-unused-namespace-declarations root)]
    (is (identical? root result))
    (is (= #{"dc"}
           (set (map #(.getPrefix ^Namespace %)
                     (.getAdditionalNamespaces root))))))
  (let [target (Element. "root")
        source (Element. "source")
        x-ns   (Namespace/getNamespace "x" "urn:x")
        f1     (Element. "one" x-ns)
        f2     (Element. "two" x-ns)]
    (.addContent source f1)
    (.addContent source f2)
    (is (identical? target (common/generate-foreign-markup target [f1 f2])))
    (is (= ["one" "two"] (mapv #(.getName ^Element %) (.getChildren target))))
    (is (every? #(identical? target (.getParent ^Element %))
                (.getChildren target)))
    (is (empty? (.getChildren source)))
    (is (identical? target (common/generate-foreign-markup target nil)))
    (is (= 2 (count (.getChildren target))))))

(defn- parsed-root
  [s]
  (.getRootElement ^Document (xml/parse s)))

(deftest module-parser-edge-parity
  (testing "DC parser groups children in document order and preserves subject structure"
    (let [root (parsed-root
                (str "<root xmlns:dc=\"" common/dc-uri "\""
                     " xmlns:rdf=\"http://www.w3.org/1999/02/22-rdf-syntax-ns#\""
                     " xmlns:taxo=\"http://purl.org/rss/1.0/modules/taxonomy/\""
                     " xmlns:x=\"urn:x\">"
                     "<dc:title>T1</dc:title><dc:title>T2</dc:title>"
                     "<x:title>ignored</x:title>"
                     "<dc:creator>C1</dc:creator><dc:creator>C2</dc:creator>"
                     "<dc:subject>Plain</dc:subject>"
                     "<dc:subject><rdf:Description>"
                     "<taxo:topic rdf:resource=\"urn:tax\"/>"
                     "<rdf:value>V1</rdf:value><rdf:value>V2</rdf:value>"
                     "</rdf:Description></dc:subject>"
                     "<dc:description>D1</dc:description>"
                     "<dc:publisher>P1</dc:publisher>"
                     "<dc:contributor>Co1</dc:contributor>"
                     "<dc:date>2019-01-01T00:00:00Z</dc:date>"
                     "<dc:date>2020-01-01T00:00:00Z</dc:date>"
                     "<dc:type>Ty1</dc:type><dc:format>F1</dc:format>"
                     "<dc:identifier>I1</dc:identifier>"
                     "<dc:source>S1</dc:source>"
                     "<dc:language>en</dc:language>"
                     "<dc:relation>R1</dc:relation>"
                     "<dc:coverage>Cv1</dc:coverage>"
                     "<dc:rights>Rt1</dc:rights></root>"))]
      (is (= {:uri         common/dc-uri
              :titles      ["T1" "T2"]
              :creators    ["C1" "C2"]
              :subjects    [{:name "Plain" :taxonomy-uri nil}
                            {:name "V1" :taxonomy-uri "urn:tax"}
                            {:name "V2" :taxonomy-uri "urn:tax"}]
              :descriptions ["D1"]
              :publishers  ["P1"]
              :contributors ["Co1"]
              :dates       [#inst "2019-01-01T00:00:00.000Z"
                            #inst "2020-01-01T00:00:00.000Z"]
              :types       ["Ty1"]
              :formats     ["F1"]
              :identifiers ["I1"]
              :sources     ["S1"]
              :languages   ["en"]
              :relations   ["R1"]
              :coverages   ["Cv1"]
              :rights      ["Rt1"]}
             (common/parse-dc-module root Locale/US))))
    (is (nil? (common/parse-dc-module
               (parsed-root (str "<root xmlns:dc=\"" common/dc-uri "\">"
                                 "<dc:foo>X</dc:foo></root>"))
               Locale/US))))

  (testing "module parsing preserves requested order, URI matching, and unknown-URI filtering"
    (let [root (parsed-root
                (str "<root xmlns:d=\"" common/dc-uri "\""
                     " xmlns:s=\"" common/sy-uri "\">"
                     "<s:updatePeriod>hourly</s:updatePeriod>"
                     "<s:updateFrequency>3</s:updateFrequency>"
                     "<s:updateBase>2020-01-02T03:04:05Z</s:updateBase>"
                     "<d:title>DT</d:title></root>"))
          dc (common/parse-dc-module root Locale/US)
          sy (common/parse-sy-module root Locale/US)]
      (is (= [{:uri              common/sy-uri
               :update-period    "hourly"
               :update-frequency 3
               :update-base      #inst "2020-01-02T03:04:05.000Z"}]
             (common/parse-modules root [common/sy-uri "urn:unknown"] Locale/US)))
      (is (= [sy dc]
             (common/parse-modules
              root [common/sy-uri common/dc-uri] Locale/US)))
      (is (= [dc sy]
             (common/parse-modules
              root [common/dc-uri common/sy-uri] Locale/US)))
      (is (= [] (common/parse-modules
                 (parsed-root "<root><title>x</title></root>")
                 [common/dc-uri common/sy-uri] Locale/US)))
      (is (= [] (common/parse-modules
                 (parsed-root (str "<root xmlns:dc=\"" common/dc-uri "\">"
                                   "<dc:foo>x</dc:foo></root>"))
                 [common/dc-uri] Locale/US)))))

  (testing "foreign markup extraction clones in order without detaching originals"
    (let [root (parsed-root
                (str "<r xmlns:a=\"http://www.w3.org/2005/Atom\""
                     " xmlns:dc=\"" common/dc-uri "\""
                     " xmlns:x=\"urn:x\">"
                     "<a:title>Atom</a:title>"
                     "<dc:creator>DC</dc:creator>"
                     "<x:one>1</x:one><plain>P</plain>"
                     "<x:two>2</x:two><x:one>dup</x:one></r>"))
          handled (Namespace/getNamespace "a" "http://www.w3.org/2005/Atom")
          dc-module (common/parse-dc-module root Locale/US)
          foreign (common/extract-foreign-markup root handled [dc-module])]
      (is (= ["one" "plain" "two" "one"]
             (mapv #(.getName ^Element %) foreign)))
      (is (= ["1" "P" "2" "dup"]
             (mapv #(.getText ^Element %) foreign)))
      (is (every? #(nil? (.getParent ^Element %)) foreign))
      (is (= 6 (count (.getChildren root)))))
    (let [root (parsed-root
                (str "<r xmlns:dc=\"" common/dc-uri "\">"
                     "<dc:foo>F</dc:foo></r>"))
          foreign (common/extract-foreign-markup
                   root (Namespace/getNamespace "a" "http://www.w3.org/2005/Atom")
                   [])]
      (is (= ["foo"] (mapv #(.getName ^Element %) foreign))))))
