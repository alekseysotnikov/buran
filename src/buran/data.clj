(ns buran.data
  "Internal feed model helpers shared by parsers and generators."
  (:require [buran.format.jdom :as jdom]
            [buran.format.model :as model]))

(def foreign-markup->hiccup jdom/foreign-markup->hiccup)

(def foreign-markup->jdom2 jdom/foreign-markup->jdom2)

(def legacy-atom-link model/legacy-atom-link)

(def rss-description model/rss-description)
