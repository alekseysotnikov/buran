(ns buran.cli
  "Command-line interface for Buran.

  Subcommands: consume, produce, convert."
  (:require [buran.core :as buran]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str])
  (:import [java.io File]
           [java.text SimpleDateFormat]
           [java.util Date Locale TimeZone])
  (:gen-class))

(def feed-types
  "All feed types documented by Buran."
  ["atom_1.0" "atom_0.3" "rss_2.0" "rss_1.0"
   "rss_0.94" "rss_0.93" "rss_0.92" "rss_0.91U" "rss_0.91N" "rss_0.9"])

(def ^:private usage
  (str "Usage:\n"
       "  buran consume [SOURCE] [--full] [--json]\n"
       "  buran produce [SOURCE] [--to FILE] [--pretty|--compact]\n"
       "  buran convert [SOURCE] [--type FORMAT] [--to FILE] [--pretty|--compact]\n"
       "  buran --help | --version\n"))

(def ^:private help-text
  (str "Buran - RSS/Atom feed CLI\n\n"
       usage
       "\n"
       "Commands:\n"
       "  consume   Parse a feed and print it as EDN (shrunk by default)\n"
       "  produce   Read an EDN feed map and print XML\n"
       "  convert   Parse a feed and re-emit it in another format\n"
       "\n"
       "SOURCE:\n"
       "  omitted or -       read from stdin\n"
       "  http(s)://...      fetch over HTTP\n"
       "  anything else      read from a file\n"
       "\n"
       "Options:\n"
       "  --full                 consume: do not shrink empty values\n"
       "  --json                 consume: print JSON instead of EDN\n"
       "  --to FILE              produce/convert: write XML to FILE instead of stdout\n"
       "  --type FORMAT          convert: output feed type (" (str/join ", " feed-types) ")\n"
       "  --pretty               pretty-print XML (default)\n"
       "  --compact              do not pretty-print XML\n"
       "  -H, --header 'K: V'    consume/convert over HTTP: add request header (repeatable)\n"
       "  --lenient              consume/convert over HTTP: lenient charset detection (default)\n"
       "  --strict               consume/convert over HTTP: strict charset detection\n"
       "  --default-encoding ENC consume/convert over HTTP: fallback encoding\n"
       "  --debug                show stack traces on errors (or BURAN_DEBUG=1)\n"
       "  -h, --help             show this help\n"
       "  --version              show version\n"))

;; Command-line parsing

(defn- usage-error
  [message]
  (throw (ex-info message {:type ::usage-error})))

(def ^:private value-options
  #{:to :type :header :default-encoding})

(def ^:private flag-options
  {"--help"             :help
   "-h"                 :help
   "--version"          :version
   "--full"             :full
   "--json"             :json
   "--to"               :to
   "--type"             :type
   "--pretty"           :pretty
   "--compact"          :compact
   "--debug"            :debug
   "-H"                 :header
   "--header"           :header
   "--lenient"          :lenient
   "--strict"           :strict
   "--default-encoding" :default-encoding})

(defn- parse-header
  [s]
  (let [idx (.indexOf ^String s ":")]
    (when (neg? idx)
      (usage-error (str "invalid header (expected 'Name: Value'): " s)))
    (let [k (str/trim (subs s 0 idx))
          v (str/trim (subs s (inc idx)))]
      (when (empty? k)
        (usage-error (str "invalid header (expected 'Name: Value'): " s)))
      [k v])))

(defn- add-option
  [options k v]
  (case k
    :header  (update options :headers (fnil conj []) (parse-header v))
    :lenient (assoc options :lenient true)
    :strict  (assoc options :lenient false)
    :pretty  (assoc options :pretty true)
    :compact (assoc options :pretty false)
    (assoc options k (if (contains? value-options k) v true))))

(defn parse-args
  "Parse CLI args into {:command :options :positionals}.

  Flags may appear before or after positionals; `--` ends option parsing.
  Throws ex-info with :type ::usage-error on malformed input."
  [args]
  (loop [tokens (seq args)
         options {}
         positionals []]
    (if-not tokens
      (let [command     (first positionals)
            positionals (vec (rest positionals))
            headers     (:headers options)]
        (when (> (count positionals) 1)
          (usage-error "too many arguments"))
        {:command     command
         :options     (cond-> options
                        headers (assoc :headers (into {} headers)))
         :positionals positionals})
      (let [token (first tokens)
            more  (next tokens)]
        (cond
          (= token "--")
          (recur nil options (into positionals more))

          (or (= token "-") (not (str/starts-with? token "-")))
          (recur more options (conj positionals token))

          :else
          (let [eq-idx (.indexOf ^String token "=")
                [flag inline-value] (if (pos? eq-idx)
                                      [(subs token 0 eq-idx) (subs token (inc eq-idx))]
                                      [token nil])
                k (get flag-options flag)]
            (when-not k
              (usage-error (str "unknown option: " flag)))
            (if (contains? value-options k)
              (if inline-value
                (recur more (add-option options k inline-value) positionals)
                (if-let [v (first more)]
                  (recur (next more) (add-option options k v) positionals)
                  (usage-error (str "option " flag " requires a value"))))
              (do
                (when inline-value
                  (usage-error (str "option " flag " does not take a value")))
                (recur more (add-option options k nil) positionals)))))))))

;; Helpers

(defn- project-version
  []
  (try
    (let [form (edn/read-string (slurp "project.clj"))]
      (when (and (sequential? form) (= 'defproject (first form)))
        (let [v (nth form 2)]
          (when (string? v) v))))
    (catch Throwable _ nil)))

(defn- resource-version
  []
  (try
    (some-> (io/resource "buran-version.txt") slurp str/trim not-empty)
    (catch Throwable _ nil)))

(defn version
  "Version string for the CLI: embedded build resource, else build-time property,
  else project.clj, else \"dev\"."
  []
  (or (resource-version)
      (System/getProperty "buran.version")
      (project-version)
      "dev"))

(defn source-kind
  "Classify a SOURCE argument: :stdin, :url or :file."
  [source]
  (cond
    (or (nil? source) (= "-" source)) :stdin
    (and (string? source)
         (or (str/starts-with? source "http://")
             (str/starts-with? source "https://"))) :url
    :else :file))

(def ^:private command-options
  {"consume" #{:full :json :headers :lenient :default-encoding}
   "produce" #{:to :pretty}
   "convert" #{:type :to :pretty :headers :lenient :default-encoding}})

(defn- validate-command!
  [{:keys [command options positionals]}]
  (when (and command
             (not (contains? #{"consume" "produce" "convert" "help"} command)))
    (usage-error (str "unknown command: " command)))
  (when (contains? command-options command)
    (let [allowed  (command-options command)
          provided (set (keys (dissoc options :help :version :debug)))]
      (doseq [k (sort (remove allowed provided))]
        (usage-error (str "option not valid for " command ": " (name k))))))
  (when-let [type (:type options)]
    (when-not (some #(= type %) feed-types)
      (usage-error (str "unknown feed type: " type
                        " (expected one of: " (str/join ", " feed-types) ")")))))

;; JSON output

(defn- json-escape
  [^String s]
  (let [sb (StringBuilder.)
        escapes {"\"" "\\\"" "\\" "\\\\" "\n" "\\n" "\r" "\\r" "\t" "\\t"
                 "\b" "\\b" "\f" "\\f"}]
    (.append sb \")
    (doseq [ch s]
      (cond
        (contains? escapes (str ch)) (.append sb ^String (get escapes (str ch)))
        (< (int ch) 0x20) (.append sb (format "\\u%04x" (int ch)))
        :else (.append sb ch)))
    (.append sb \")
    (.toString sb)))

(defn- iso-date
  [^Date d]
  (let [fmt (SimpleDateFormat. "yyyy-MM-dd'T'HH:mm:ss.SSS'Z'" Locale/US)]
    (.setTimeZone fmt (TimeZone/getTimeZone "UTC"))
    (.format fmt d)))

(defn- json-key
  [k]
  (cond
    (keyword? k) (if-let [ns (namespace k)]
                   (str ns "/" (name k))
                   (name k))
    (string? k) k
    :else (str k)))

(defn json-str
  "Serialize x (a feed data structure or value) to JSON."
  [x]
  (cond
    (nil? x)     "null"
    (true? x)    "true"
    (false? x)   "false"
    (string? x)  (json-escape x)
    (number? x)  (str x)
    (keyword? x) (json-escape (json-key x))
    (symbol? x)  (json-escape (str x))
    (instance? Date x) (json-escape (iso-date x))
    (map? x)     (str "{"
                      (str/join ","
                                (map (fn [[k v]]
                                       (str (json-escape (json-key k)) ":" (json-str v)))
                                     (sort-by (comp json-key key) x)))
                      "}")
    (or (sequential? x) (set? x))
    (str "[" (str/join "," (map json-str x)) "]")
    :else        (json-escape (str x))))

;; Commands

(defn- read-input
  [source]
  (case (source-kind source)
    :stdin (slurp *in*)
    :file  (slurp (File. ^String source))
    :url   (slurp (io/reader source))))

(defn- consume-source
  [{:keys [headers lenient default-encoding]} source]
  (let [kind (source-kind source)]
    (if (= :url kind)
      (buran/consume-http (cond-> {:from source :throw-exception true}
                            headers          (assoc :headers headers)
                            (some? lenient)  (assoc :lenient lenient)
                            default-encoding (assoc :default-encoding default-encoding)))
      (buran/consume {:from (case kind
                              :stdin (fn [] *in*)
                              :file  (fn [] (File. ^String source)))
                      :throw-exception true}))))

(defn- emit-xml
  [{:keys [type to pretty]} feed]
  (let [feed (if type
               (assoc-in feed [:info :feed-type] type)
               feed)
        opts {:feed            feed
              :pretty-print    (not (false? pretty))
              :throw-exception true}]
    (if to
      (do
        (buran/produce (assoc opts :to to))
        nil)
      (println (buran/produce (assoc opts :to :string))))))

(defn- run-consume
  [{:keys [full json] :as options} [source]]
  (let [data (consume-source options source)
        data (if full data (buran/shrink data))]
    (if json
      (println (json-str data))
      (println (pr-str data)))
    0))

(defn- run-produce
  [options [source]]
  (let [text (read-input source)
        feed (try
               (edn/read-string text)
               (catch Exception e
                 (throw (ex-info (str "invalid EDN: " (.getMessage e)) {}))))]
    (when-not (map? feed)
      (throw (ex-info "EDN input must be a feed map" {})))
    (emit-xml options feed)
    0))

(defn- run-convert
  [options [source]]
  (let [feed (consume-source options source)]
    (emit-xml options feed)
    0))

;; Entry point

(defn- error-message
  [^Throwable t]
  (or (not-empty (.getMessage t))
      (.getName (class t))))

(defn run-cli
  "Run the CLI with args, printing to *out* / *err*. Returns the exit code."
  [args]
  (let [debug? (or (some #{"--debug"} args)
                   (= "1" (System/getenv "BURAN_DEBUG")))]
    (try
      (let [{:keys [command options positionals] :as parsed} (parse-args args)]
        (cond
          (:help options)      (do (println help-text) 0)
          (:version options)   (do (println (str "buran " (version))) 0)
          (nil? command)       (usage-error "missing command")
          (= command "help")   (do (println help-text) 0)
          :else
          (do
            (validate-command! parsed)
            (case command
              "consume" (run-consume options positionals)
              "produce" (run-produce options positionals)
              "convert" (run-convert options positionals)))))
      (catch Throwable t
        (if (and (instance? clojure.lang.ExceptionInfo t)
                 (= ::usage-error (:type (ex-data t))))
          (do
            (binding [*out* *err*]
              (println (str "buran: " (.getMessage t)))
              (println "Run 'buran --help' for usage."))
            2)
          (do
            (binding [*out* *err*]
              (println (str "buran: " (error-message t))))
            (when debug?
              (let [^java.io.PrintWriter pw (java.io.PrintWriter. ^java.io.Writer *err*)]
                (.printStackTrace ^Throwable t pw)
                (.flush pw)))
            1))))))

(defn -main
  [& args]
  (let [code (run-cli args)]
    (flush)
    (when-not (zero? code)
      (System/exit code))))
