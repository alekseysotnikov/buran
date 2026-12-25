(ns ^:no-doc buran.format.primitives
  "Internal tolerant parsing primitives shared by format implementations.
  Not part of the public API."
  (:import [org.jdom2 Content Document ProcessingInstruction]))

(when-not (System/getProperty "org.graalvm.nativeimage.imagecode")
  (set! *warn-on-reflection* true))

(defn parse-int
  "Parse trimmed string as Integer, returning nil on nil or invalid input."
  [^String s]
  (when s
    (try
      (Integer/valueOf (.trim s))
      (catch Exception _ nil))))

(defn parse-long-or
  "Parse trimmed string as Long, returning default on nil or invalid input."
  [^String s default]
  (if (nil? s)
    default
    (try
      (Long/parseLong (.trim s))
      (catch Exception _ default))))

(defn style-sheet
  "Return href of first text/xsl processing instruction in document, or nil."
  [^Document document]
  (loop [contents (seq (.getContent document))]
    (when-let [^Content content (first contents)]
      (if (instance? ProcessingInstruction content)
        (let [^ProcessingInstruction pi content]
          (if (= "text/xsl" (.getPseudoAttributeValue pi "type"))
            (.getPseudoAttributeValue pi "href")
            (recur (next contents))))
        (recur (next contents))))))
