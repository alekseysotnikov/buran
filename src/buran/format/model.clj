;; Portions of this namespace are ported from ROME 2.2.0
;; (https://github.com/rometools/rome), licensed under the Apache License, Version 2.0.
;; See THIRD_PARTY_NOTICES.md for the notice and license text.
(ns buran.format.model
  "Feed wire/synd model constructors, policies, and map conversions."
  (:require [buran.format.jdom :as jdom]
            [clojure.string :as str]))

(when-not (System/getProperty "org.graalvm.nativeimage.imagecode")
  (set! *warn-on-reflection* true))

(def dc-uri "http://purl.org/dc/elements/1.1/")
(def sy-uri "http://purl.org/rss/1.0/modules/syndication/")

(def ^:private sy-periods
  #{"hourly" "daily" "weekly" "monthly" "yearly"})

;; ---------------------------------------------------------------------------
;; Wire model constructors

(defn new-rss-channel
  ([] (new-rss-channel nil))
  ([feed-type]
   {:feed-type       feed-type
    :encoding        nil
    :style-sheet     nil
    :modules         []
    :foreign-markup  []
    :title           nil
    :link            nil
    :description     nil
    :language        nil
    :copyright       nil
    :managing-editor nil
    :web-master      nil
    :pub-date        nil
    :last-build-date nil
    :categories      []
    :docs            nil
    :cloud           nil
    :ttl             -1
    :image           nil
    :rating          nil
    :text-input      nil
    :skip-hours      []
    :skip-days       []
    :generator       nil
    :items           []
    :uri             nil}))

(defn new-rss-image
  []
  {:title       nil
   :url         nil
   :link        nil
   :width       -1
   :height      -1
   :description nil})

(defn new-rss-guid
  []
  {:perma-link true
   :value      nil})

(defn new-rss-enclosure
  []
  {:url    nil
   :length 0
   :type   nil})

(defn new-rss-category
  []
  {:domain nil
   :value  nil})

(defn new-rss-cloud
  []
  {:domain             nil
   :port               0
   :path               nil
   :register-procedure nil
   :protocol           nil})

(defn new-rss-text-input
  []
  {:title       nil
   :description nil
   :name        nil
   :link        nil})

(defn new-rss-source
  []
  {:url   nil
   :value nil})

(defn new-rss-description
  []
  {:type  nil
   :value nil})

(defn new-rss-content
  []
  {:type  nil
   :value nil})

(defn new-rss-item
  []
  {:title           nil
   :link            nil
   :uri             nil
   :description     nil
   :content         nil
   :source          nil
   :enclosures      []
   :categories      []
   :guid            nil
   :comments        nil
   :author          nil
   :pub-date        nil
   :expiration-date nil
   :modules         []
   :foreign-markup  []})

;; ---------------------------------------------------------------------------
;; Synd model constructors

(defn new-synd-content
  ([] {:mode nil :type nil :value nil})
  ([value-or-map]
   (if (map? value-or-map)
     {:mode  (:mode value-or-map)
      :type  (:type value-or-map)
      :value (:value value-or-map)}
     {:mode nil :type nil :value value-or-map}))
  ([type value]
   {:mode nil :type type :value value})
  ([mode type value]
   {:mode mode :type type :value value}))

(defn new-synd-link
  []
  {:hreflang nil
   :title    nil
   :href     nil
   :type     nil
   :rel      nil
   :length   0})

(defn new-synd-person
  []
  {:name  nil
   :email nil
   :uri   nil})

(defn new-synd-category
  []
  {:name         nil
   :taxonomy-uri nil})

(defn new-synd-image
  []
  {:title       nil
   :url         nil
   :width       nil
   :height      nil
   :link        nil
   :description nil})

(defn new-synd-enclosure
  []
  {:url    nil
   :type   nil
   :length 0})

(defn new-synd-feed
  []
  {:feed-type       nil
   :encoding        nil
   :style-sheet     nil
   :modules         []
   :foreign-markup  []
   :entries         []
   :links           []
   :authors         []
   :contributors    []
   :categories      []
   :title           nil
   :description     nil
   :link            nil
   :uri             nil
   :image           nil
   :icon            nil
   :published-date  nil
   :copyright       nil
   :language        nil
   :author          nil
   :docs            nil
   :managing-editor nil
   :web-master      nil
   :generator       nil})

(defn new-synd-entry
  []
  {:uri             nil
   :title           nil
   :description     nil
   :link            nil
   :comments        nil
   :published-date  nil
   :updated-date    nil
   :author          nil
   :source          nil
   :contents        []
   :categories      []
   :links           []
   :authors         []
   :contributors    []
   :enclosures      []
   :modules         []
   :foreign-markup  []})

;; ---------------------------------------------------------------------------
;; Modules

(defn new-dc-module
  []
  {:uri         dc-uri
   :titles      []
   :creators    []
   :subjects    []
   :descriptions []
   :publishers  []
   :contributors []
   :dates       []
   :types       []
   :formats     []
   :identifiers []
   :sources     []
   :languages   []
   :relations   []
   :coverages   []
   :rights      []})

(defn new-sy-module
  []
  {:uri              sy-uri
   :update-period    nil
   :update-frequency 0
   :update-base      nil})

(defn copy-date
  [d]
  (when d
    (java.util.Date. (.getTime ^java.util.Date d))))

(defn normalize-uri
  [uri]
  (when uri uri))

(defn- clone-value
  [v]
  (cond
    (instance? java.util.Date v) (copy-date v)
    (map? v) (into {} (map (fn [[k x]] [k (clone-value x)]) v))
    (vector? v) (mapv clone-value v)
    (sequential? v) (mapv clone-value v)
    :else v))

(defn- clone-module
  [module]
  (into {} (map (fn [[k v]] [k (clone-value v)]) module)))

(defn clone-modules
  [modules]
  (when modules
    (mapv clone-module modules)))

(defn get-module
  [modules-or-object uri]
  (let [modules (if (map? modules-or-object)
                  (:modules modules-or-object)
                  modules-or-object)]
    (some (fn [module]
            (when (= uri (:uri module))
              module))
          modules)))

(defn get-dc-module
  [object]
  (or (get-module object dc-uri)
      (new-dc-module)))

(defn get-sy-module
  [object]
  (get-module object sy-uri))

(defn get-in-dc-value
  [object k]
  (first (get (get-dc-module object) k)))

(defn- update-module
  [object uri constructor f]
  (let [modules (vec (or (:modules object) []))
        idx     (first (keep-indexed (fn [i module]
                                       (when (= uri (:uri module)) i))
                                     modules))]
    (if (some? idx)
      (assoc object :modules (assoc modules idx (f (nth modules idx))))
      (assoc object :modules (conj modules (f (constructor)))))))

(defn update-dc-module
  "Apply f to the first DC module, creating one when absent."
  [object f]
  (update-module object dc-uri new-dc-module f))

(defn set-dc-list
  "Set a Dublin Core field to a vector of values, updating the DC module."
  [object k values]
  (update-dc-module object #(assoc % k (vec (or values [])))))

(defn set-dc-single
  "Set a Dublin Core field to a single value, updating the DC module."
  [object k value]
  (set-dc-list object k [value]))

(defn set-sy-update-period
  [sy-module period]
  (when-not (contains? sy-periods period)
    (throw (IllegalArgumentException.
            (str "Invalid period [" (if (nil? period) "null" period) "]"))))
  (assoc sy-module :update-period period))

;; ---------------------------------------------------------------------------
;; Content, feed policy, foreign markup, and Buran map helpers

(defn rss-description
  "Return the RSS description value, defaulting nil descriptions to an empty string."
  [info]
  (let [description (:description info)
        feed-type   (:feed-type info)]
    (if (and (nil? description)
             (string? feed-type)
             (.startsWith ^String feed-type "rss_"))
      ""
      description)))

(defn alternate-link?
  "Return true when rel is blank or alternate."
  [{:keys [rel]}]
  (or (str/blank? rel)
      (= "alternate" rel)))

(defn legacy-atom-link
  "Return the first alternate link href from Atom links, or nil."
  [links]
  (some->> links
           (filter alternate-link?)
           first
           :href))

(defn- content-value
  [content]
  (cond
    (map? content) (:value content)
    (string? content) content
    :else nil))

(defn- set-synd-title
  [synd title]
  (let [existing (:title synd)
        content  (if (map? existing)
                   (assoc existing :value title)
                   (assoc (new-synd-content) :value title))]
    (assoc synd :title content)))

(defn- set-synd-description
  [synd description]
  (let [existing (:description synd)
        content  (if (map? existing)
                   (assoc existing :value description)
                   (assoc (new-synd-content) :value description))]
    (assoc synd :description content)))

(defn- set-synd-entry-title
  [entry title]
  (let [existing (:title entry)
        content  (if (map? existing)
                   (assoc existing :value title)
                   (assoc (new-synd-content) :value title))]
    (assoc entry :title content)))

(defn- set-synd-entry-description
  [entry content]
  (assoc entry :description content))

(defn- set-synd-entry-published-date
  [entry date]
  (-> entry
      (assoc :published-date date)
      (set-dc-single :dates date)))

(defn- set-synd-published-date
  [feed date]
  (-> feed
      (assoc :published-date date)
      (set-dc-single :dates date)))

(defn set-synd-categories
  [synd categories]
  (let [subjects (mapv (fn [category]
                         {:name         (:name category)
                          :taxonomy-uri (:taxonomy-uri category)})
                       categories)]
    (-> synd
        (assoc :categories subjects)
        (set-dc-list :subjects subjects))))

(defn- clj->synd-content
  [content]
  (when content
    {:mode  (:mode content)
     :type  (:type content)
     :value (:value content)}))

(defn- clj->synd-link
  [link]
  (when link
    {:hreflang (:hreflang link)
     :title    (:title link)
     :href     (:href link)
     :type     (:type link)
     :rel      (:rel link)
     :length   (or (:length link) 0)}))

(defn- clj->synd-person
  [person]
  (when person
    {:name  (:name person)
     :email (:email person)
     :uri   (:uri person)}))

(defn- clj->synd-category
  [category]
  (when category
    {:name         (:name category)
     :taxonomy-uri (:taxonomy-uri category)}))

(defn- clj->synd-image
  [image]
  (when image
    {:title       (:title image)
     :url         (:url image)
     :width       (when (some? (:width image)) (int (:width image)))
     :description (:description image)
     :height      (when (some? (:height image)) (int (:height image)))
     :link        (:link image)}))

(defn- clj->synd-enclosure
  [enclosure]
  (when enclosure
    {:url    (:url enclosure)
     :type   (:type enclosure)
     :length (or (:length enclosure) 0)}))

(defn- buran-entry->synd
  [entry]
  (let [entry (or entry {})
        synd-entry
        (-> (new-synd-entry)
            (assoc :foreign-markup (jdom/foreign-markup->jdom (:foreign-markup entry))
                   :categories (mapv clj->synd-category (:categories entry))
                   :comments (:comments entry)
                   :contributors (mapv clj->synd-person (:contributors entry))
                   :contents (mapv clj->synd-content (:contents entry))
                   :updated-date (copy-date (:updated-date entry))
                   :uri (normalize-uri (:uri entry))
                   :links (mapv clj->synd-link (:links entry))
                   :description (clj->synd-content (:description entry))
                   :authors (mapv clj->synd-person (:authors entry))
                   :link (:link entry)
                   :enclosures (mapv clj->synd-enclosure (:enclosures entry)))
            (set-synd-entry-title (:title entry))
            (set-dc-single :dates (:published-date entry))
            (set-dc-single :creators (:author entry))
            (set-synd-entry-description (clj->synd-content (:description entry)))
            (assoc :published-date (:published-date entry)))
        authors (:authors synd-entry)
        creators (vec (get (get-dc-module synd-entry) :creators))
        author (if (seq authors)
                 (or (:name (first authors)) "")
                 (or (first creators) ""))]
    (assoc synd-entry :author author)))

(defn buran->synd
  [{:keys [info entries foreign-markup]}]
  (let [info (or info {})
        categories (mapv clj->synd-category (:categories info))
        feed
        (-> (new-synd-feed)
            (assoc :feed-type (:feed-type info)
                   :web-master (:web-master info)
                   :encoding (:encoding info)
                   :foreign-markup (jdom/foreign-markup->jdom foreign-markup)
                   :generator (:generator info)
                   :contributors (mapv clj->synd-person (:contributors info))
                   :entries (mapv buran-entry->synd entries)
                   :image (clj->synd-image (:image info))
                   :uri (normalize-uri (:uri info))
                   :links (mapv clj->synd-link (:links info))
                   :docs (:docs info)
                   :style-sheet (:style-sheet info)
                   :authors (mapv clj->synd-person (:authors info))
                   :icon (clj->synd-image (:icon info))
                   :link (:link info)
                   :managing-editor (:managing-editor info)
                   :published-date (:published-date info)
                   :copyright (:copyright info)
                   :author (:author info)
                   :language (:language info))
            (set-synd-title (:title info))
            (set-synd-description (rss-description info))
            (set-synd-categories categories)
            (set-dc-single :dates (:published-date info))
            (set-dc-single :rights (:copyright info))
            (set-dc-single :creators (:author info))
            (set-dc-single :languages (:language info)))]
    feed))

;; ---------------------------------------------------------------------------
;; Synd/Buran -> Buran maps

(defn- synd-image->clj
  [image]
  (when image
    {:title       (:title image)
     :url         (:url image)
     :width       (:width image)
     :description (:description image)
     :height      (:height image)
     :link        (:link image)}))

(defn- synd-link->clj
  [link]
  {:hreflang (:hreflang link)
   :title    (:title link)
   :href     (:href link)
   :type     (:type link)
   :rel      (:rel link)
   :length   (:length link)})

(defn- synd-person->clj
  [person]
  {:name  (:name person)
   :email (:email person)
   :uri   (:uri person)})

(defn- synd-category->clj
  [category]
  {:name         (:name category)
   :taxonomy-uri (:taxonomy-uri category)})

(defn- synd-content->clj
  [content]
  (when content
    {:mode  (:mode content)
     :type  (:type content)
     :value (:value content)}))

(defn- synd-enclosure->clj
  [enclosure]
  {:url    (:url enclosure)
   :type   (:type enclosure)
   :length (:length enclosure)})

(defn- dc-list-values
  [object k direct-key]
  (let [values (vec (or (get (get-dc-module object) k) []))]
    (if (seq values)
      values
      (vec (or (get object direct-key) [])))))

(defn dc-first-value
  ([object k]
   (first (get (get-dc-module object) k)))
  ([object k direct-key]
   (let [values (vec (or (get (get-dc-module object) k) []))]
     (if (seq values)
       (first values)
       (get object direct-key)))))

(defn- synd-feed-author
  [feed]
  (dc-first-value feed :creators :author))

(defn- synd-feed-categories
  [feed]
  (dc-list-values feed :subjects :categories))

(defn- synd-entry-author
  [entry]
  (let [authors (:authors entry)]
    (if (seq authors)
      (or (:name (first authors)) "")
      (or (first (dc-list-values entry :creators :author)) ""))))

(defn- synd-entry-published-date
  [entry]
  (dc-first-value entry :dates :published-date))

(defn- synd-entry->buran
  [entry]
  (let [authors (:authors entry)
        contents (:contents entry)
        description (:description entry)
        foreign-markup (:foreign-markup entry)]
    {:updated-date   (copy-date (:updated-date entry))
     :title          (content-value (:title entry))
     :foreign-markup (jdom/foreign-markup->hiccup foreign-markup)
     :categories     (mapv synd-category->clj (:categories entry))
     :comments       (:comments entry)
     :contributors   (mapv synd-person->clj (:contributors entry))
     :contents       (mapv synd-content->clj contents)
     :published-date (synd-entry-published-date entry)
     :uri            (:uri entry)
     :links          (mapv synd-link->clj (:links entry))
     :author         (synd-entry-author entry)
     :description    (synd-content->clj description)
     :authors        (mapv synd-person->clj authors)
     :link           (:link entry)
     :enclosures     (mapv synd-enclosure->clj (:enclosures entry))}))

(defn synd->buran
  [feed]
  (let [links (mapv synd-link->clj (:links feed))
        feed-type (:feed-type feed)
        feed-link (if (= "atom_1.0" feed-type)
                    (legacy-atom-link links)
                    (:link feed))]
    {:info
     {:feed-type       feed-type
      :web-master      (:web-master feed)
      :encoding        (:encoding feed)
      :title           (content-value (:title feed))
      :categories      (mapv synd-category->clj (synd-feed-categories feed))
      :generator       (:generator feed)
      :contributors    (mapv synd-person->clj (:contributors feed))
      :published-date  (dc-first-value feed :dates :published-date)
      :copyright       (dc-first-value feed :rights :copyright)
      :image           (synd-image->clj (:image feed))
      :uri             (:uri feed)
      :links           links
      :author          (synd-feed-author feed)
      :description     (not-empty (content-value (:description feed)))
      :docs            (:docs feed)
      :style-sheet     (:style-sheet feed)
      :authors         (mapv synd-person->clj (:authors feed))
      :language        (dc-first-value feed :languages :language)
      :icon            (synd-image->clj (:icon feed))
      :link            feed-link
      :managing-editor (:managing-editor feed)}
     :entries        (mapv synd-entry->buran (:entries feed))
     :foreign-markup (jdom/foreign-markup->hiccup (:foreign-markup feed))}))

;; ---------------------------------------------------------------------------
;; RSS wire <-> synd converters

(def ^:private rss-features
  {"rss_0.9"   #{}
   "rss_0.91U" #{:userland}
   "rss_0.91N" #{:userland}
   "rss_0.92"  #{:userland :rss092}
   "rss_0.93"  #{:userland :rss092 :rss093}
   "rss_0.94"  #{:userland :rss092 :rss093 :rss094}
   "rss_2.0"   #{:userland :rss092 :rss093 :rss094}
   "rss_1.0"   #{:rss10}})

(defn- display-feed-type
  [feed-type]
  (if (nil? feed-type) "null" (str feed-type)))

(defn- invalid-feed-type
  [feed-type]
  (throw (IllegalArgumentException.
          (str "Invalid feed type [" (display-feed-type feed-type) "]"))))

(defn- rss-features-for
  [feed-type]
  (or (get rss-features feed-type)
      (invalid-feed-type feed-type)))

(defn- ensure-dc-modules
  [modules]
  (let [modules (vec (or modules []))]
    (if (get-module modules dc-uri)
      modules
      (conj modules (new-dc-module)))))

(defn- modules-with-dc
  [object]
  (ensure-dc-modules (:modules object)))

(defn- add-dc-creator
  [object author]
  (let [creators (vec (or (get (get-dc-module object) :creators) []))]
    (if (some #(= author %) creators)
      object
      (set-dc-list object :creators (vec (distinct (concat creators [author])))))))

(defn- synd-image-base
  [wire-image]
  (when wire-image
    {:title       (:title wire-image)
     :url         (:url wire-image)
     :width       (:width wire-image)
     :height      (:height wire-image)
     :link        (:link wire-image)
     :description nil}))

(defn- create-synd-source
  [source]
  (when source
    (-> (new-synd-feed)
        (set-synd-title (:value source))
        (assoc :link (:url source)
               :uri (normalize-uri (:url source))))))

(defn- rss-base-entry
  [item]
  (let [entry (-> (new-synd-entry)
                  (assoc :modules (clone-modules (or (:modules item) []))
                         :foreign-markup (if (seq (:foreign-markup item))
                                           (:foreign-markup item)
                                           [])
                         :uri (normalize-uri (:uri item))
                         :link (:link item)))
        entry (set-synd-entry-title entry (:title item))]
    (assoc entry :source (create-synd-source (:source item)))))

(defn- rss-base-feed
  [wire]
  (let [feed (-> (new-synd-feed)
                 (assoc :feed-type (:feed-type wire)
                        :modules (clone-modules (or (:modules wire) []))
                        :foreign-markup (if (seq (:foreign-markup wire))
                                          (:foreign-markup wire)
                                          [])
                        :style-sheet (:style-sheet wire)
                        :encoding (:encoding wire)
                        :link (:link wire)))
        feed (set-synd-title feed (:title wire))
        feed (set-synd-description feed (:description wire))
        image (synd-image-base (:image wire))]
    (-> feed
        (assoc :image image
               :entries (mapv rss-base-entry (or (:items wire) []))))))

(defn- synd-categories-from-wire
  [categories]
  (mapv (fn [category]
          {:name         (:value category)
           :taxonomy-uri (:domain category)})
        categories))

(defn- apply-userland-forward-feed
  [feed wire]
  (let [feed (-> feed
                 (assoc :language (:language wire)
                        :copyright (:copyright wire)
                        :docs (:docs wire)
                        :managing-editor (:managing-editor wire)
                        :web-master (:web-master wire)
                        :generator (:generator wire))
                 (set-dc-single :languages (:language wire))
                 (set-dc-single :rights (:copyright wire)))
        pub-date (:pub-date wire)
        last-build-date (:last-build-date wire)
        feed (cond
               pub-date (set-synd-published-date feed pub-date)
               last-build-date (set-synd-published-date feed last-build-date)
               :else feed)
        author (:managing-editor wire)
        feed (if (some? author)
               (add-dc-creator feed author)
               feed)
        image (:image wire)]
    (if image
      (assoc-in feed [:image :description] (:description image))
      feed)))

(defn- apply-userland-forward-entry
  [entry item]
  (let [entry (assoc entry :comments (:comments item))
        entry (if (nil? (synd-entry-published-date entry))
                (set-synd-entry-published-date entry (:pub-date item))
                entry)
        desc (:description item)
        entry (if desc
                (set-synd-entry-description
                 entry
                 {:mode nil :type (:type desc) :value (:value desc)})
                entry)
        content (:content item)]
    (if content
      (assoc entry :contents [{:mode nil :type (:type content) :value (:value content)}])
      entry)))

(defn- apply-rss092-forward-entry
  [entry item]
  (let [categories (:categories item)
        entry (if (seq categories)
                (let [converted (synd-categories-from-wire categories)
                      existing  (:categories entry)]
                  (assoc entry :categories (vec (distinct (concat converted existing)))))
                entry)
        enclosures (:enclosures item)]
    (if (seq enclosures)
      (assoc entry :enclosures
             (mapv (fn [enclosure]
                     {:url    (:url enclosure)
                      :type   (:type enclosure)
                      :length (:length enclosure)})
                   enclosures))
      entry)))

(defn- apply-rss093-forward-entry
  [entry item]
  (let [pub-date (:pub-date item)
        published-date (synd-entry-published-date entry)]
    (if (and pub-date (nil? published-date))
      (set-synd-entry-published-date entry pub-date)
      entry)))

(defn- apply-rss094-forward-feed
  [feed wire]
  (let [categories (:categories wire)]
    (if (seq categories)
      (let [converted (synd-categories-from-wire categories)
            existing  (synd-feed-categories feed)
            merged    (vec (distinct (concat converted existing)))]
        (set-synd-categories feed merged))
      feed)))

(defn- apply-rss094-forward-entry
  [entry item]
  (let [author (:author item)
        entry  (if (some? author)
                 (add-dc-creator entry author)
                 entry)
        guid   (:guid item)
        link   (:link item)]
    (if guid
      (let [guid-value (:value guid)
            entry (assoc entry :uri (normalize-uri guid-value))]
        (if (and (nil? link) (:perma-link guid))
          (assoc entry :link guid-value)
          entry))
      (assoc entry :uri (normalize-uri link)))))

(defn- apply-rss10-forward-feed
  [feed wire]
  (assoc feed :uri (normalize-uri (or (:uri wire) (:link wire)))))

(defn- apply-rss10-forward-entry
  [entry item]
  (let [desc (:description item)
        entry (if desc
                (set-synd-entry-description
                 entry
                 {:mode nil :type (:type desc) :value (:value desc)})
                entry)
        content (:content item)]
    (if content
      (assoc entry :contents [{:mode nil :type (:type content) :value (:value content)}])
      entry)))

(defn rss-wire->synd
  [wire]
  (let [feed-type (:feed-type wire)
        features  (rss-features-for feed-type)
        base      (rss-base-feed wire)
        feed      (if (:userland features)
                    (apply-userland-forward-feed base wire)
                    base)
        entries   (:entries feed)
        entries   (if (:userland features)
                    (mapv #(apply-userland-forward-entry %1 %2) entries (:items wire))
                    entries)
        feed      (assoc feed :entries entries)
        entries   (if (:rss092 features)
                    (mapv #(apply-rss092-forward-entry %1 %2) entries (:items wire))
                    entries)
        entries   (if (:rss093 features)
                    (mapv #(apply-rss093-forward-entry %1 %2) entries (:items wire))
                    entries)
        feed      (if (:rss094 features)
                    (apply-rss094-forward-feed feed wire)
                    feed)
        entries   (if (:rss094 features)
                    (mapv #(apply-rss094-forward-entry %1 %2) entries (:items wire))
                    entries)
        feed      (if (:rss10 features)
                    (apply-rss10-forward-feed feed wire)
                    feed)
        entries   (if (:rss10 features)
                    (mapv #(apply-rss10-forward-entry %1 %2) entries (:items wire))
                    entries)]
    (assoc feed :entries entries)))

(defn wire->buran
  [wire]
  (synd->buran (rss-wire->synd wire)))

;; ---------------------------------------------------------------------------
;; Synd -> RSS wire reverse converters

(defn- synd-title-value
  [synd]
  (content-value (:title synd)))

(defn- synd-description-value
  [synd]
  (content-value (:description synd)))

(defn- synd-image->wire-base
  [image]
  (when image
    (-> (new-rss-image)
        (assoc :title  (:title image)
               :url    (:url image)
               :link   (:link image)
               :height (:height image)
               :width  (:width image)))))

(defn- create-wire-source
  [source]
  (when source
    (assoc (new-rss-source)
           :url (:uri source)
           :value (synd-title-value source))))

(defn- synd-entry->wire-base
  [entry]
  (let [uri (:uri entry)]
    (cond-> (-> (new-rss-item)
                (assoc :modules (clone-modules (modules-with-dc entry))
                       :title (synd-title-value entry)
                       :link (:link entry)
                       :foreign-markup (if (seq (:foreign-markup entry))
                                         (:foreign-markup entry)
                                         [])
                       :source (create-wire-source (:source entry))))
      uri (assoc :uri uri))))

(defn- synd->wire-base
  [synd feed-type]
  (let [link  (:link synd)
        links (:links synd)
        channel-link (if (some? link)
                       link
                       (when (seq links)
                         (:href (first links))))
        image (synd-image->wire-base (:image synd))]
    (-> (new-rss-channel feed-type)
        (assoc :modules (clone-modules (modules-with-dc synd))
               :style-sheet (:style-sheet synd)
               :encoding (:encoding synd)
               :title (synd-title-value synd)
               :link channel-link
               :description (synd-description-value synd)
               :image image
               :items (mapv synd-entry->wire-base (:entries synd))
               :foreign-markup (if (seq (:foreign-markup synd))
                                 (:foreign-markup synd)
                                 [])))))

(defn- apply-userland-reverse-feed
  [channel synd]
  (let [authors (:authors synd)
        channel (-> channel
                    (assoc :language (dc-first-value synd :languages :language)
                           :copyright (dc-first-value synd :rights :copyright)
                           :pub-date (copy-date (dc-first-value synd :dates :published-date))
                           :docs (:docs synd)
                           :managing-editor (:managing-editor synd)
                           :web-master (:web-master synd)
                           :generator (:generator synd)))
        channel (if (seq authors)
                  (assoc channel :managing-editor (:name (first authors)))
                  channel)
        image (:image synd)]
    (if image
      (assoc-in channel [:image :description] (:description image))
      channel)))

(defn- apply-userland-reverse-entry
  [item entry]
  (let [item (assoc item :comments (:comments entry))
        description (:description entry)
        item (if description
               (assoc item :description
                      {:type (:type description) :value (:value description)})
               item)
        contents (:contents entry)]
    (if (seq contents)
      (let [content (first contents)]
        (assoc item :content {:type (:type content) :value (:value content)}))
      item)))

(defn- apply-rss092-reverse-entry
  [item entry]
  (let [categories (:categories entry)
        item (if (seq categories)
               (assoc item :categories
                      (mapv (fn [category]
                              {:domain (:taxonomy-uri category)
                               :value  (:name category)})
                            categories))
               item)
        enclosures (:enclosures entry)]
    (if (seq enclosures)
      (assoc item :enclosures
             (mapv (fn [enclosure]
                     {:url    (:url enclosure)
                      :type   (:type enclosure)
                      :length (:length enclosure)})
                   enclosures))
      item)))

(defn- apply-rss093-reverse-entry
  [item entry]
  (assoc item :pub-date (copy-date (synd-entry-published-date entry))))

(defn- apply-rss094-reverse-feed
  [channel synd]
  (let [categories (synd-feed-categories synd)]
    (if (seq categories)
      (assoc channel :categories
             (mapv (fn [category]
                     {:domain (:taxonomy-uri category)
                      :value  (:name category)})
                   categories))
      channel)))

(defn- find-related-link
  [entry relation]
  (some (fn [link]
          (when (= relation (:rel link))
            link))
        (:links entry)))

(defn- apply-rss094-reverse-entry
  [item entry]
  (let [authors (:authors entry)
        item (if (seq authors)
               (assoc item :author (:email (first authors)))
               item)
        uri (:uri entry)
        link (:link entry)
        guid (cond
               (some? uri) {:value uri :perma-link false}
               (some? link) {:value link :perma-link true}
               :else nil)
        item (assoc item :guid guid)
        comments (find-related-link entry "comments")
        type (:type comments)]
    (if (and comments
             (or (nil? type)
                 (.endsWith ^String type "html")))
      (assoc item :comments (:href comments))
      item)))

(defn- apply-rss10-reverse-feed
  [channel synd]
  (let [uri (:uri synd)]
    (assoc channel :uri (if (some? uri) uri (:link synd)))))

(defn- apply-rss10-reverse-entry
  [item entry]
  (let [description (:description entry)
        item (if description
               (assoc item :description
                      {:type (:type description) :value (:value description)})
               item)
        contents (:contents entry)
        item (if (seq contents)
               (let [content (first contents)]
                 (assoc item :content {:type (:type content) :value (:value content)}))
               item)
        uri (:uri entry)]
    (if (some? uri)
      (assoc item :uri uri)
      item)))

(defn synd->wire
  [synd]
  (let [feed-type (:feed-type synd)]
    (when (nil? feed-type)
      (throw (IllegalArgumentException. "Feed type cannot be null")))
    (let [features (rss-features-for feed-type)
          channel  (synd->wire-base synd feed-type)
          channel  (if (:userland features)
                     (apply-userland-reverse-feed channel synd)
                     channel)
          items    (:items channel)
          items    (if (:userland features)
                     (mapv #(apply-userland-reverse-entry %1 %2) items (:entries synd))
                     items)
          items    (if (:rss092 features)
                     (mapv #(apply-rss092-reverse-entry %1 %2) items (:entries synd))
                     items)
          items    (if (:rss093 features)
                     (mapv #(apply-rss093-reverse-entry %1 %2) items (:entries synd))
                     items)
          channel  (if (:rss094 features)
                     (apply-rss094-reverse-feed channel synd)
                     channel)
          items    (if (:rss094 features)
                     (mapv #(apply-rss094-reverse-entry %1 %2) items (:entries synd))
                     items)
          channel  (if (:rss10 features)
                     (apply-rss10-reverse-feed channel synd)
                     channel)
          items    (if (:rss10 features)
                     (mapv #(apply-rss10-reverse-entry %1 %2) items (:entries synd))
                     items)]
      (assoc channel :items items))))

(defn buran->wire
  [buran]
  (synd->wire (buran->synd buran)))
