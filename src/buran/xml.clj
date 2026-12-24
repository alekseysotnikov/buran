;; Portions of this namespace are ported from ROME 2.2.0
;; (https://github.com/rometools/rome), licensed under the Apache License, Version 2.0.
;; See THIRD_PARTY_NOTICES.md for the notice and license text.
(ns buran.xml
  "Internal XML runtime around JDOM2.
  Charset detection and XML healing behavior are ported from ROME 2.2.0
  (XmlReader, XmlFixerReader, and SAXBuilderFactory)."
  (:require [clojure.string :as str])
  (:import [java.io BufferedInputStream ByteArrayInputStream File FileReader
            IOException InputStream InputStreamReader Reader StringReader]
           [java.net URL]
           [java.util HashSet Locale Properties]
           [javax.xml.parsers ParserConfigurationException SAXParserFactory]
           [org.jdom2 Document JDOMException]
           [org.jdom2.input DOMBuilder JDOMParseException SAXBuilder]
           [org.jdom2.input.sax XMLReaderJDOMFactory]
           [org.xml.sax EntityResolver InputSource Locator SAXException
            SAXParseException XMLReader]
           [org.xml.sax.helpers XMLFilterImpl]))

(set! *warn-on-reflection* true)

;; Charset detection (ported from ROME XmlReader)

(def ^:private buffer-size 4096)
(def ^:private us-ascii "US-ASCII")
(def ^:private utf-8 "UTF-8")
(def ^:private utf-16 "UTF-16")
(def ^:private utf-16be "UTF-16BE")
(def ^:private utf-16le "UTF-16LE")
(def ^:private cp1047 "CP1047")
(def ^:private charset-pattern #"charset=([.[^; ]]*)")
(def ^:private encoding-pattern
  #"(?m)<\?xml.*encoding[\s]*=[\s]*((?:\"[^\"]*\")|(?:'.[^']*'))")

(defn- charset-error
  [message fields]
  (ex-info message (assoc fields :type ::charset-error)))

(defn- charset-error? [e]
  (and (instance? clojure.lang.ExceptionInfo e)
       (= ::charset-error (:type (ex-data e)))))

(defn- content-type-mime [^String content-type]
  (when content-type
    (let [i (.indexOf content-type ";")]
      (.trim (if (neg? i)
               content-type
               (subs content-type 0 i))))))

(defn- content-type-encoding [^String content-type]
  (when content-type
    (let [i (.indexOf content-type ";")]
      (when (> i -1)
        (let [m (re-find charset-pattern (subs content-type (inc i)))]
          (when m
            (let [encoding (.toUpperCase ^String (second m) Locale/ENGLISH)]
              (if (or (and (.startsWith encoding "\"") (.endsWith encoding "\""))
                      (and (.startsWith encoding "'") (.endsWith encoding "'")))
                (subs encoding 1 (dec (.length encoding)))
                encoding))))))))

(defn- bom-encoding [^BufferedInputStream is]
  (.mark is 3)
  (let [b0 (.read is)
        b1 (.read is)
        b2 (.read is)]
    (cond
      (and (= b0 0xFE) (= b1 0xFF))
      (do (.reset is) (.read is) (.read is) utf-16be)

      (and (= b0 0xFF) (= b1 0xFE))
      (do (.reset is) (.read is) (.read is) utf-16le)

      (and (= b0 0xEF) (= b1 0xBB) (= b2 0xBF))
      utf-8

      :else
      (do (.reset is) nil))))

(defn- xml-guess-encoding [^BufferedInputStream is]
  (.mark is 4)
  (let [b0 (.read is)
        b1 (.read is)
        b2 (.read is)
        b3 (.read is)]
    (.reset is)
    (cond
      (and (= b0 0x00) (= b1 0x3C) (= b2 0x00) (= b3 0x3F))
      utf-16be

      (and (= b0 0x3C) (= b1 0x00) (= b2 0x3F) (= b3 0x00))
      utf-16le

      (and (= b0 0x3C) (= b1 0x3F) (= b2 0x78) (= b3 0x6D))
      utf-8

      (and (= b0 0x4C) (= b1 0x6F) (= b2 0xA7) (= b3 0x94))
      cp1047

      :else
      nil)))

(defn- xml-prolog-encoding [^BufferedInputStream is ^String guessed]
  (when guessed
    (let [^bytes buf (byte-array buffer-size)]
      (.mark is buffer-size)
      (loop [offset 0
             max    buffer-size
             c      (.read is buf 0 buffer-size)
             first-gt -1]
        (if (and (not= c -1) (= first-gt -1) (< offset buffer-size))
          (let [offset   (+ offset c)
                max      (- max c)
                c        (.read is buf offset max)
                text     (String. buf 0 offset guessed)
                first-gt (.indexOf text ">")]
            (recur offset max c first-gt))
          (if (= first-gt -1)
            (if (= c -1)
              (throw (IOException. "Unexpected end of XML stream"))
              (throw (IOException.
                      (str "XML prolog or ROOT element not found on first "
                           offset " bytes"))))
            (do
              (when (pos? offset)
                (.reset is))
              (when (pos? offset)
                (let [prolog (subs (String. buf 0 offset guessed) 0 first-gt)
                      m      (re-find encoding-pattern prolog)]
                  (when m
                    (let [raw (.toUpperCase ^String (second m) Locale/ENGLISH)]
                      (subs raw 1 (dec (.length raw))))))))))))))

(defn- ^String raw-mismatch-message [bom guess xml-enc]
  (format "Invalid encoding, BOM [%s] XML guess [%s] XML prolog [%s] encoding mismatch"
          bom guess xml-enc))

(defn- ^String raw-unknown-bom-message [bom guess xml-enc]
  (format "Invalid encoding, BOM [%s] XML guess [%s] XML prolog [%s] unknown BOM"
          bom guess xml-enc))

(defn- ^String http-bom-message [mime ct-enc bom guess xml-enc]
  (format "Invalid encoding, CT-MIME [%s] CT-Enc [%s] BOM [%s] XML guess [%s] XML prolog [%s], BOM must be NULL"
          mime ct-enc bom guess xml-enc))

(defn- ^String http-mismatch-message [mime ct-enc bom guess xml-enc]
  (format "Invalid encoding, CT-MIME [%s] CT-Enc [%s] BOM [%s] XML guess [%s] XML prolog [%s], encoding mismatch"
          mime ct-enc bom guess xml-enc))

(defn- ^String http-invalid-mime-message [mime ct-enc bom guess xml-enc]
  (format "Invalid encoding, CT-MIME [%s] CT-Enc [%s] BOM [%s] XML guess [%s] XML prolog [%s], Invalid MIME"
          mime ct-enc bom guess xml-enc))

(defn- calculate-raw-encoding
  [bom guess xml-enc ^InputStream is default-encoding]
  (if (nil? bom)
    (if (or (nil? guess) (nil? xml-enc))
      (or default-encoding utf-8)
      (if (and (= xml-enc utf-16)
               (or (= guess utf-16be) (= guess utf-16le)))
        guess
        xml-enc))
    (cond
      (= bom utf-8)
      (do
        (when (and guess (not= guess utf-8))
          (throw (charset-error (raw-mismatch-message bom guess xml-enc)
                                {:stream is :bom bom :guess guess :xml-enc xml-enc})))
        (when (and xml-enc (not= xml-enc utf-8))
          (throw (charset-error (raw-mismatch-message bom guess xml-enc)
                                {:stream is :bom bom :guess guess :xml-enc xml-enc})))
        utf-8)

      (or (= bom utf-16be) (= bom utf-16le))
      (do
        (when (and guess (not= guess bom))
          (throw (IOException. (raw-mismatch-message bom guess xml-enc))))
        (when (and xml-enc (not= xml-enc utf-16) (not= xml-enc bom))
          (throw (charset-error (raw-mismatch-message bom guess xml-enc)
                                {:stream is :bom bom :guess guess :xml-enc xml-enc})))
        bom)

      :else
      (throw (charset-error (raw-unknown-bom-message bom guess xml-enc)
                            {:stream is :bom bom :guess guess :xml-enc xml-enc})))))

(defn- app-xml? [^String mime]
  (and mime
       (or (= mime "application/xml")
           (= mime "application/xml-dtd")
           (= mime "application/xml-external-parsed-entity")
           (and (.startsWith mime "application/") (.endsWith mime "+xml")))))

(defn- text-xml? [^String mime]
  (and mime
       (or (= mime "text/xml")
           (= mime "text/xml-external-parsed-entity")
           (and (.startsWith mime "text/") (.endsWith mime "+xml")))))

(defn- calculate-http-encoding
  [mime ct-enc bom guess xml-enc ^InputStream is lenient default-encoding]
  (if (and lenient xml-enc)
    xml-enc
    (let [app?  (app-xml? mime)
          text? (text-xml? mime)]
      (if (or app? text?)
        (cond
          (nil? ct-enc)
          (if app?
            (calculate-raw-encoding bom guess xml-enc is default-encoding)
            (or default-encoding us-ascii))

          (and bom (or (= ct-enc utf-16be) (= ct-enc utf-16le)))
          (throw (charset-error
                  (http-bom-message mime ct-enc bom guess xml-enc)
                  {:stream is :bom bom :guess guess :xml-enc xml-enc
                   :mime mime :ct-enc ct-enc}))

          (= ct-enc utf-16)
          (if (and bom (str/starts-with? bom utf-16))
            bom
            (throw (charset-error
                    (http-mismatch-message mime ct-enc bom guess xml-enc)
                    {:stream is :bom bom :guess guess :xml-enc xml-enc
                     :mime mime :ct-enc ct-enc})))

          :else
          ct-enc)
        (throw (charset-error
                (http-invalid-mime-message mime ct-enc bom guess xml-enc)
                {:stream is :bom bom :guess guess :xml-enc xml-enc
                 :mime mime :ct-enc ct-enc}))))))

(defn- do-raw-stream [^InputStream is lenient default-encoding]
  (let [^BufferedInputStream pis (BufferedInputStream. is buffer-size)
        bom    (bom-encoding pis)
        guess  (xml-guess-encoding pis)
        xml-enc (xml-prolog-encoding pis guess)
        encoding (calculate-raw-encoding bom guess xml-enc pis default-encoding)]
    (InputStreamReader. pis ^String encoding)))

(defn- do-http-stream [^InputStream is content-type lenient default-encoding]
  (let [^BufferedInputStream pis (BufferedInputStream. is buffer-size)
        mime    (content-type-mime content-type)
        ct-enc  (content-type-encoding content-type)
        bom     (bom-encoding pis)
        guess   (xml-guess-encoding pis)
        xml-enc (xml-prolog-encoding pis guess)
        encoding (calculate-http-encoding
                  mime ct-enc bom guess xml-enc pis lenient default-encoding)]
    (InputStreamReader. pis ^String encoding)))

(defn- lenient-fallback [^Throwable e default-encoding]
  (let [{:keys [stream xml-enc ct-enc]} (ex-data e)
        encoding (or xml-enc ct-enc default-encoding utf-8)]
    (InputStreamReader. ^InputStream stream ^String encoding)))

(defn- lenient-detection [http-content-type ^Throwable e default-encoding]
  (if (and http-content-type
           (str/starts-with? ^String http-content-type "text/html"))
    (let [rewritten (str "text/xml" (subs ^String http-content-type (count "text/html")))]
      (try
        (do-http-stream ^InputStream (:stream (ex-data e))
                        rewritten true default-encoding)
        (catch clojure.lang.ExceptionInfo e2
          (if (charset-error? e2)
            (lenient-fallback e2 default-encoding)
            (throw e2)))))
    (lenient-fallback e default-encoding)))

(defn input-stream-reader
  ([^InputStream is]
   (input-stream-reader is true nil))
  ([^InputStream is lenient default-encoding]
   (try
     (do-raw-stream is (boolean lenient) default-encoding)
     (catch clojure.lang.ExceptionInfo e
       (if (charset-error? e)
         (if lenient
           (lenient-detection nil e default-encoding)
           (throw e))
         (throw e))))))

(defn http-stream-reader
  [^InputStream is content-type lenient default-encoding]
  (try
    (do-http-stream is content-type (boolean lenient) default-encoding)
    (catch clojure.lang.ExceptionInfo e
      (if (charset-error? e)
        (if lenient
          (lenient-detection content-type e default-encoding)
          (throw e))
        (throw e)))))

;; XML healing (ported from ROME XmlFixerReader)

(def ^:private coded-entities
  {"&nbsp;" "&#160;" "&iexcl;" "&#161;" "&cent;" "&#162;" "&pound;" "&#163;"
   "&curren;" "&#164;" "&yen;" "&#165;" "&brvbar;" "&#166;" "&sect;" "&#167;"
   "&uml;" "&#168;" "&copy;" "&#169;" "&ordf;" "&#170;" "&laquo;" "&#171;"
   "&not;" "&#172;" "&shy;" "&#173;" "&reg;" "&#174;" "&macr;" "&#175;"
   "&deg;" "&#176;" "&plusmn;" "&#177;" "&sup2;" "&#178;" "&sup3;" "&#179;"
   "&acute;" "&#180;" "&micro;" "&#181;" "&para;" "&#182;" "&middot;" "&#183;"
   "&cedil;" "&#184;" "&sup1;" "&#185;" "&ordm;" "&#186;" "&raquo;" "&#187;"
   "&frac14;" "&#188;" "&frac12;" "&#189;" "&frac34;" "&#190;" "&iquest;" "&#191;"
   "&Agrave;" "&#192;" "&Aacute;" "&#193;" "&Acirc;" "&#194;" "&Atilde;" "&#195;"
   "&Auml;" "&#196;" "&Aring;" "&#197;" "&AElig;" "&#198;" "&Ccedil;" "&#199;"
   "&Egrave;" "&#200;" "&Eacute;" "&#201;" "&Ecirc;" "&#202;" "&Euml;" "&#203;"
   "&Igrave;" "&#204;" "&Iacute;" "&#205;" "&Icirc;" "&#206;" "&Iuml;" "&#207;"
   "&ETH;" "&#208;" "&Ntilde;" "&#209;" "&Ograve;" "&#210;" "&Oacute;" "&#211;"
   "&Ocirc;" "&#212;" "&Otilde;" "&#213;" "&Ouml;" "&#214;" "&times;" "&#215;"
   "&Oslash;" "&#216;" "&Ugrave;" "&#217;" "&Uacute;" "&#218;" "&Ucirc;" "&#219;"
   "&Uuml;" "&#220;" "&Yacute;" "&#221;" "&THORN;" "&#222;" "&szlig;" "&#223;"
   "&agrave;" "&#224;" "&aacute;" "&#225;" "&acirc;" "&#226;" "&atilde;" "&#227;"
   "&auml;" "&#228;" "&aring;" "&#229;" "&aelig;" "&#230;" "&ccedil;" "&#231;"
   "&egrave;" "&#232;" "&eacute;" "&#233;" "&ecirc;" "&#234;" "&euml;" "&#235;"
   "&igrave;" "&#236;" "&iacute;" "&#237;" "&icirc;" "&#238;" "&iuml;" "&#239;"
   "&eth;" "&#240;" "&ntilde;" "&#241;" "&ograve;" "&#242;" "&oacute;" "&#243;"
   "&ocirc;" "&#244;" "&otilde;" "&#245;" "&ouml;" "&#246;" "&divide;" "&#247;"
   "&oslash;" "&#248;" "&ugrave;" "&#249;" "&uacute;" "&#250;" "&ucirc;" "&#251;"
   "&uuml;" "&#252;" "&yacute;" "&#253;" "&thorn;" "&#254;" "&yuml;" "&#255;"
   "&fnof;" "&#402;" "&Alpha;" "&#913;" "&Beta;" "&#914;" "&Gamma;" "&#915;"
   "&Delta;" "&#916;" "&Epsilon;" "&#917;" "&Zeta;" "&#918;" "&Eta;" "&#919;"
   "&Theta;" "&#920;" "&Iota;" "&#921;" "&Kappa;" "&#922;" "&Lambda;" "&#923;"
   "&Mu;" "&#924;" "&Nu;" "&#925;" "&Xi;" "&#926;" "&Omicron;" "&#927;"
   "&Pi;" "&#928;" "&Rho;" "&#929;" "&Sigma;" "&#931;" "&Tau;" "&#932;"
   "&Upsilon;" "&#933;" "&Phi;" "&#934;" "&Chi;" "&#935;" "&Psi;" "&#936;"
   "&Omega;" "&#937;" "&alpha;" "&#945;" "&beta;" "&#946;" "&gamma;" "&#947;"
   "&delta;" "&#948;" "&epsilon;" "&#949;" "&zeta;" "&#950;" "&eta;" "&#951;"
   "&theta;" "&#952;" "&iota;" "&#953;" "&kappa;" "&#954;" "&lambda;" "&#955;"
   "&mu;" "&#956;" "&nu;" "&#957;" "&xi;" "&#958;" "&omicron;" "&#959;"
   "&pi;" "&#960;" "&rho;" "&#961;" "&sigmaf;" "&#962;" "&sigma;" "&#963;"
   "&tau;" "&#964;" "&upsilon;" "&#965;" "&phi;" "&#966;" "&chi;" "&#967;"
   "&psi;" "&#968;" "&omega;" "&#969;" "&thetasym;" "&#977;" "&upsih;" "&#978;"
   "&piv;" "&#982;" "&bull;" "&#8226;" "&hellip;" "&#8230;" "&prime;" "&#8242;"
   "&Prime;" "&#8243;" "&oline;" "&#8254;" "&frasl;" "&#8260;" "&weierp;" "&#8472;"
   "&image;" "&#8465;" "&real;" "&#8476;" "&trade;" "&#8482;" "&alefsym;" "&#8501;"
   "&larr;" "&#8592;" "&uarr;" "&#8593;" "&rarr;" "&#8594;" "&darr;" "&#8595;"
   "&harr;" "&#8596;" "&crarr;" "&#8629;" "&lArr;" "&#8656;" "&uArr;" "&#8657;"
   "&rArr;" "&#8658;" "&dArr;" "&#8659;" "&hArr;" "&#8660;" "&forall;" "&#8704;"
   "&part;" "&#8706;" "&exist;" "&#8707;" "&empty;" "&#8709;" "&nabla;" "&#8711;"
   "&isin;" "&#8712;" "&notin;" "&#8713;" "&ni;" "&#8715;" "&prod;" "&#8719;"
   "&sum;" "&#8721;" "&minus;" "&#8722;" "&lowast;" "&#8727;" "&radic;" "&#8730;"
   "&prop;" "&#8733;" "&infin;" "&#8734;" "&ang;" "&#8736;" "&and;" "&#8743;"
   "&or;" "&#8744;" "&cap;" "&#8745;" "&cup;" "&#8746;" "&int;" "&#8747;"
   "&there4;" "&#8756;" "&sim;" "&#8764;" "&cong;" "&#8773;" "&asymp;" "&#8776;"
   "&ne;" "&#8800;" "&equiv;" "&#8801;" "&le;" "&#8804;" "&ge;" "&#8805;"
   "&sub;" "&#8834;" "&sup;" "&#8835;" "&nsub;" "&#8836;" "&sube;" "&#8838;"
   "&supe;" "&#8839;" "&oplus;" "&#8853;" "&otimes;" "&#8855;" "&perp;" "&#8869;"
   "&sdot;" "&#8901;" "&lceil;" "&#8968;" "&rceil;" "&#8969;" "&lfloor;" "&#8970;"
   "&rfloor;" "&#8971;" "&lang;" "&#9001;" "&rang;" "&#9002;" "&loz;" "&#9674;"
   "&spades;" "&#9824;" "&clubs;" "&#9827;" "&hearts;" "&#9829;" "&diams;" "&#9830;"
   "&quot;" "&#34;" "&amp;" "&#38;" "&lt;" "&#60;" "&gt;" "&#62;"
   "&OElig;" "&#338;" "&oelig;" "&#339;" "&Scaron;" "&#352;" "&scaron;" "&#353;"
   "&Yuml;" "&#376;" "&circ;" "&#710;" "&tilde;" "&#732;" "&ensp;" "&#8194;"
   "&emsp;" "&#8195;" "&thinsp;" "&#8201;" "&zwnj;" "&#8204;" "&zwj;" "&#8205;"
   "&lrm;" "&#8206;" "&rlm;" "&#8207;" "&ndash;" "&#8211;" "&mdash;" "&#8212;"
   "&lsquo;" "&#8216;" "&rsquo;" "&#8217;" "&sbquo;" "&#8218;" "&ldquo;" "&#8220;"
   "&rdquo;" "&#8221;" "&bdquo;" "&#8222;" "&dagger;" "&#8224;" "&Dagger;" "&#8225;"
   "&permil;" "&#8240;" "&lsaquo;" "&#8249;" "&rsaquo;" "&#8250;" "&euro;" "&#8364;"})

(def ^:private cdata-start "<![CDATA[")

(defn- xml-whitespace? [c]
  (or (= c \space) (= c \newline) (= c \return) (= c \tab)))

(defn- find-comment-end [^String s start]
  (let [n (.length s)]
    (loop [i start
           state 4]
      (if (>= i n)
        nil
        (let [c (.charAt s i)]
          (case state
            4 (recur (inc i) (if (= c \-) 5 4))
            5 (recur (inc i) (if (= c \-) 6 4))
            6 (if (= c \>)
                (inc i)
                (recur (inc i) 4))))))))

(defn- trim-leading-bounds [^String s]
  (let [n (.length s)]
    (loop [start 0]
      (if (>= start n)
        [n n]
        (let [c (.charAt s start)]
          (cond
            (xml-whitespace? c)
            (recur (inc start))

            (= c \<)
            (if (>= (inc start) n)
              [start n]
              (let [c1 (.charAt s (inc start))]
                (if (not= c1 \!)
                  [start (min n (+ start 2))]
                  (if (>= (+ start 2) n)
                    [start n]
                    (let [c2 (.charAt s (+ start 2))]
                      (if (not= c2 \-)
                        [start (min n (+ start 3))]
                        (if (>= (+ start 3) n)
                          [start n]
                          (let [c3 (.charAt s (+ start 3))]
                            (if (not= c3 \-)
                              [start (min n (+ start 4))]
                              (if-let [end (find-comment-end s (+ start 4))]
                                (recur (long end))
                                [start n]))))))))))

            :else
            [start (inc start)]))))))

(def ^:private entity-char-table
  (let [table (boolean-array 65536)]
    (doseq [c (concat (range 48 58) (range 65 91) (range 97 123) [35])]
      (aset table (int c) true))
    table))

(defn- entity-char? [c]
  (let [i (int c)]
    (or (<= 97 i 122)
        (<= 65 i 90)
        (= i 35)
        (<= 48 i 57))))

(defn- append-range!
  [^StringBuilder out ^String s ^long from ^long to]
  (when (< from to)
    (.append out ^CharSequence s (int from) (int to))))

(defn- heal-entities-from
  [^StringBuilder out ^String s ^long from]
  (let [n (long (.length s))
        cache (long-array 3 -1)
        ^"[Z" table entity-char-table]
    (loop [i (long from)
           cdata? false]
      (if (>= i n)
        out
        (let [next-amp (let [p (aget cache 0)]
                         (if (< p i)
                           (let [q (.indexOf s (int \&) (int i))
                                 p (long (if (neg? q) n q))]
                             (aset cache 0 p)
                             p)
                           p))
              next-lt (let [p (aget cache 1)]
                        (if (< p i)
                          (let [q (.indexOf s (int \<) (int i))
                                p (long (if (neg? q) n q))]
                            (aset cache 1 p)
                            p)
                          p))
              next-rb (if cdata?
                        (let [p (aget cache 2)]
                          (if (< p i)
                            (let [q (.indexOf s (int \]) (int i))
                                  p (long (if (neg? q) n q))]
                              (aset cache 2 p)
                              p)
                            p))
                        n)
              j (min next-amp next-lt next-rb)]
          (when (< i j)
            (append-range! out s i j))
          (if (>= j n)
            out
            (let [c (.charAt s (int j))]
              (cond
                (= c \&)
                (let [k (loop [k (long (inc j))]
                          (if (< k n)
                            (let [ci (int (.charAt s (int k)))]
                              (if (aget table ci)
                                (recur (long (inc k)))
                                k))
                            k))]
                  (cond
                    (and (< k n) (= (.charAt s (int k)) \;))
                    (let [^String candidate (.substring s (int j) (int (inc k)))
                          ^String coded (or (get coded-entities candidate)
                                            candidate)]
                      (.append out coded)
                      (recur (long (inc k)) cdata?))

                    (>= k n)
                    (do
                      (if cdata?
                        (append-range! out s j n)
                        (do
                          (.append out "&amp;")
                          (append-range! out s (inc j) n)))
                      (recur n cdata?))

                    :else
                    (do
                      (if cdata?
                        (append-range! out s j (inc k))
                        (do
                          (.append out "&amp;")
                          (append-range! out s (inc j) (inc k))))
                      (recur (long (inc k)) cdata?))))

                (= c \<)
                (if (.startsWith s ^String cdata-start (int j))
                  (let [^String cdata-prefix cdata-start]
                    (.append out cdata-prefix)
                    (recur (long (+ j (long (.length cdata-prefix)))) true))
                  (let [k (loop [k (long (inc j))]
                            (if (>= k n)
                              k
                              (let [c1 (.charAt s (int k))]
                                (if (or (= c1 \space) (= c1 \>) (= c1 \/))
                                  k
                                  (recur (long (inc k)))))))]
                    (if (>= k n)
                      (do
                        (append-range! out s j n)
                        (recur n cdata?))
                      (do
                        (append-range! out s j (inc k))
                        (recur (long (inc k)) cdata?)))))

                :else
                (let [k (loop [k (long (inc j))]
                          (if (and (< k n) (= (.charAt s (int k)) \]))
                            (recur (long (inc k)))
                            k))]
                  (if (< k n)
                    (do
                      (append-range! out s j (inc k))
                      (recur (long (inc k)) cdata?))
                    (do
                      (append-range! out s j n)
                      (recur n cdata?))))))))))))

(defn- heal-string [^String s]
  (let [n (.length s)
        [start split] (trim-leading-bounds s)]
    (cond
      (>= start n)
      ""

      (>= split n)
      (.substring s (int start) (int n))

      (and (neg? (.indexOf s (int \&) (int split)))
           (neg? (.indexOf s (int \<) (int split))))
      (if (zero? start)
        s
        (.substring s (int start) (int n)))

      :else
      (let [out (StringBuilder. (int (- n start)))]
        (append-range! out s start split)
        (heal-entities-from out s split)
        (.toString out)))))

(defn- read-all [^Reader reader]
  (let [out (StringBuilder.)
        buf (char-array 4096)]
    (loop []
      (let [n (.read reader buf 0 4096)]
        (when (pos? n)
          (.append out buf 0 n)
          (recur))))
    (.toString out)))

;; JDOM2 SAXBuilder setup, security, and namespace limit

(def ^:private default-max-namespaces 100)
(def ^:private max-namespaces-property "xml.namespaces.max")
(def ^:private max-namespaces-resource "rome.properties")

(defn- ^Properties read-classpath-properties [^URL url]
  (let [properties (Properties.)]
    (with-open [stream (.openStream url)]
      (.load properties stream))
    properties))

(defn- configured-max-namespaces []
  (let [loader    (or (.getContextClassLoader (Thread/currentThread))
                      (.getClassLoader clojure.lang.RT))
        resources (enumeration-seq (.getResources ^ClassLoader loader
                                                  max-namespaces-resource))]
    (loop [urls  resources
           value nil]
      (if-let [url (first urls)]
        (let [properties (read-classpath-properties url)
              property   (.getProperty properties max-namespaces-property)]
          (recur (next urls) (if property property value)))
        (if (nil? value)
          default-max-namespaces
          (let [trimmed (.trim ^String value)]
            (try
              (Integer/parseInt trimmed)
              (catch NumberFormatException e
                (throw (IllegalStateException.
                        (str "Invalid value '" trimmed "' for " max-namespaces-property
                             " in rome.properties, an integer is required")
                        e))))))))))

(defn- namespace-limiting-filter [^XMLReader parent max]
  (let [declared (HashSet.)
        locator  (atom nil)
        filter   (proxy [XMLFilterImpl] []
                   (startDocument []
                     (.clear declared)
                     (proxy-call-with-super
                      (fn [] (. ^XMLFilterImpl this startDocument))
                      this
                      "startDocument"))
                   (setDocumentLocator [loc]
                     (reset! locator loc)
                     (proxy-call-with-super
                      (fn [] (. ^XMLFilterImpl this setDocumentLocator ^Locator loc))
                      this
                      "setDocumentLocator"))
                   (startPrefixMapping [prefix uri]
                     (let [key (str prefix "\u0000" uri)]
                       (when (and (.add declared key)
                                  (> (.size declared) max))
                         (let [^Locator loc @locator
                               message (format (str "Document declares more than %d distinct namespaces. "
                                                    "If your feeds legitimately need more namespaces, you can raise "
                                                    "the limit with the property '%s' in a rome.properties file on "
                                                    "the classpath (a negative value disables it). The limit is "
                                                    "configured globally and applied to each feed separately.")
                                               max max-namespaces-property)]
                           (throw (SAXParseException. message loc))))
                       (proxy-call-with-super
                        (fn [] (. ^XMLFilterImpl this startPrefixMapping
                                  ^String prefix ^String uri))
                        this
                        "startPrefixMapping"))))]
    (.setParent ^XMLFilterImpl filter parent)
    filter))

(defn- secure-reader-factory [max]
  (reify XMLReaderJDOMFactory
    (createXMLReader [_]
      (try
        (let [factory (SAXParserFactory/newInstance)]
          (.setNamespaceAware factory true)
          (.setValidating factory false)
          (let [reader (.getXMLReader (.newSAXParser factory))]
            (if (neg? max)
              reader
              (namespace-limiting-filter reader max))))
        (catch ParserConfigurationException e
          (throw (JDOMException. "Could not create a SAX parser" e)))
        (catch SAXException e
          (throw (JDOMException. "Could not create a SAX parser" e)))))
    (isValidating [_]
      false)))

(defn- secure-sax-builder [allow-doctypes]
  (let [builder (SAXBuilder. ^XMLReaderJDOMFactory
                 (secure-reader-factory (configured-max-namespaces)))]
    (.setEntityResolver builder
                        (reify EntityResolver
                          (resolveEntity [_ public-id system-id]
                            (when (and system-id (.endsWith ^String system-id ".dtd"))
                              (InputSource. (ByteArrayInputStream. (byte-array 0)))))))
    (.setFeature builder "http://xml.org/sax/features/external-general-entities" false)
    (.setFeature builder "http://xml.org/sax/features/external-parameter-entities" false)
    (.setFeature builder "http://apache.org/xml/features/nonvalidating/load-external-dtd" false)
    (.setFeature builder "http://apache.org/xml/features/disallow-doctype-decl" (not allow-doctypes))
    (.setExpandEntities builder false)
    builder))

;; Error wrapping and input normalization

(defn parse-error
  "Build an ex-info carrying the Buran parse-error category."
  ([message]
   (ex-info message {:type :buran/parse-error}))
  ([message cause]
   (ex-info message {:type :buran/parse-error} cause)))

(defn- invalid-xml [^Throwable cause]
  (parse-error (str "Invalid XML: " (.getMessage cause)) cause))

(defn- invalid-xml-generic [^Throwable cause]
  (parse-error "Invalid XML" cause))

(defn- parse-reader [^SAXBuilder builder source heal?]
  (try
    (let [^Reader reader (cond
                           (string? source)
                           (let [^String s source]
                             (StringReader. (if heal? (heal-string s) s)))

                           heal?
                           (StringReader. (heal-string (read-all ^Reader source)))

                           :else
                           (let [^Reader r source] r))]
      (.build builder reader))
    (catch JDOMParseException e
      (throw (invalid-xml e)))
    (catch IllegalArgumentException e
      (throw e))
    (catch Exception e
      (throw (invalid-xml-generic e)))))

(defn- parse-input-source [^SAXBuilder builder ^InputSource source]
  (try
    (.build builder source)
    (catch JDOMParseException e
      (throw (invalid-xml e)))
    (catch IllegalArgumentException e
      (throw e))
    (catch Exception e
      (throw (invalid-xml-generic e)))))

(defn- parse-w3c-dom [document]
  (try
    (.build (DOMBuilder.) ^org.w3c.dom.Document document)
    (catch IllegalArgumentException e
      (throw e))
    (catch Exception e
      (throw (invalid-xml-generic e)))))

(defn parse
  "Parse XML into a JDOM2 Document.

  source may be a String, File, Reader, InputStream, W3C DOM Document,
  JDOM2 Document, or SAX InputSource.

  Options:
    :xml-healer-on - default true; applies to String, File, Reader, InputStream
    :allow-doctypes - default false
    :validate - accepted for ROME behavior parity; currently a no-op"
  ([source]
   (parse source {}))
  ([source {:keys [xml-healer-on allow-doctypes]
            :or   {xml-healer-on true
                   allow-doctypes false}}]
   (let [heal? (boolean xml-healer-on)]
     (cond
       (instance? Document source)
       source

       (instance? org.w3c.dom.Document source)
       (parse-w3c-dom source)

       (string? source)
       (parse-reader (secure-sax-builder (boolean allow-doctypes))
                     ^String source
                     heal?)

       (instance? File source)
       (let [reader (FileReader. ^File source)]
         (try
           (parse-reader (secure-sax-builder (boolean allow-doctypes))
                         reader
                         heal?)
           (finally
             (.close reader))))

       (instance? Reader source)
       (parse-reader (secure-sax-builder (boolean allow-doctypes))
                     ^Reader source
                     heal?)

       (instance? InputStream source)
       (let [reader (input-stream-reader ^InputStream source)]
         (parse-reader (secure-sax-builder (boolean allow-doctypes))
                       reader
                       heal?))

       (instance? InputSource source)
       (parse-input-source (secure-sax-builder (boolean allow-doctypes))
                           ^InputSource source)

       :else
       (throw (IllegalArgumentException. "Invalid document"))))))
