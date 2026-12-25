;; Portions of this namespace are ported from ROME 2.2.0
;; (https://github.com/rometools/rome), licensed under the Apache License, Version 2.0.
;; See THIRD_PARTY_NOTICES.md for the notice and license text.
(ns buran.format.common
  "Shared ROME-like wire/synd models and RSS converter parity helpers."
  (:require [buran.format.jdom :as jdom]
            [buran.format.model :as model]
            [buran.format.modules :as modules]))

(when-not (System/getProperty "org.graalvm.nativeimage.imagecode")
  (set! *warn-on-reflection* true))

(def dc-uri model/dc-uri)
(def sy-uri model/sy-uri)

;; ---------------------------------------------------------------------------
;; Wire model constructors

(def new-rss-channel model/new-rss-channel)
(def new-rss-image model/new-rss-image)
(def new-rss-guid model/new-rss-guid)
(def new-rss-enclosure model/new-rss-enclosure)
(def new-rss-category model/new-rss-category)
(def new-rss-cloud model/new-rss-cloud)
(def new-rss-text-input model/new-rss-text-input)
(def new-rss-source model/new-rss-source)
(def new-rss-description model/new-rss-description)
(def new-rss-content model/new-rss-content)
(def new-rss-item model/new-rss-item)

;; ---------------------------------------------------------------------------
;; Synd model constructors

(def new-synd-content model/new-synd-content)
(def new-synd-link model/new-synd-link)
(def new-synd-person model/new-synd-person)
(def new-synd-category model/new-synd-category)
(def new-synd-image model/new-synd-image)
(def new-synd-enclosure model/new-synd-enclosure)
(def new-synd-feed model/new-synd-feed)
(def new-synd-entry model/new-synd-entry)

;; ---------------------------------------------------------------------------
;; Modules and feed model helpers

(def new-dc-module model/new-dc-module)
(def new-sy-module model/new-sy-module)
(def copy-date model/copy-date)
(def normalize-uri model/normalize-uri)
(def clone-modules model/clone-modules)
(def get-module model/get-module)
(def get-dc-module model/get-dc-module)
(def get-sy-module model/get-sy-module)
(def get-in-dc-value model/get-in-dc-value)
(def set-sy-update-period model/set-sy-update-period)
(def set-synd-categories model/set-synd-categories)

;; ---------------------------------------------------------------------------
;; Module parsing and generation

(def parse-dc-module modules/parse-dc-module)
(def parse-sy-module modules/parse-sy-module)
(def parse-modules modules/parse-modules)
(def extract-foreign-markup jdom/extract-foreign-markup)
(def generate-simple-element jdom/generate-simple-element)
(def generate-dc-module modules/generate-dc-module)
(def generate-sy-module modules/generate-sy-module)
(def get-module-generator modules/get-module-generator)
(def all-module-namespaces modules/all-module-namespaces)
(def generate-module-namespace-defs modules/generate-module-namespace-defs)
(def generate-modules modules/generate-modules)
(def generate-feed-modules modules/generate-feed-modules)
(def generate-item-modules modules/generate-item-modules)
(def generate-person-modules modules/generate-person-modules)
(def generate-foreign-markup jdom/generate-foreign-markup)
(def check-length jdom/check-length)
(def check-not-null-and-length jdom/check-not-null-and-length)
(def purge-unused-namespace-declarations jdom/purge-unused-namespace-declarations)

;; ---------------------------------------------------------------------------
;; Buran <-> Synd and RSS wire converters

(def buran->synd model/buran->synd)
(def synd->buran model/synd->buran)
(def rss-wire->synd model/rss-wire->synd)
(def wire->buran model/wire->buran)
(def synd->wire model/synd->wire)
(def buran->wire model/buran->wire)
