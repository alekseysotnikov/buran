(ns gen-golden
  (:require [buran.oracle.core :as oracle]
            [clojure.java.io :as io]
            [clojure.pprint :as pp])
  (:import [java.util Locale TimeZone]))

(def feed-types
  ["atom_1.0" "atom_0.3" "rss_2.0" "rss_1.0"
   "rss_0.94" "rss_0.93" "rss_0.92" "rss_0.91U" "rss_0.91N" "rss_0.9"])

(defn- fixture-files []
  (->> (.listFiles (io/file "test/buran/fixtures"))
       (filter #(.endsWith (.getName ^java.io.File %) ".xml"))
       (sort-by #(.getName ^java.io.File %))))

(defn- produce-outcome [options]
  (let [result (oracle/produce (dissoc options :throw-exception))]
    (if (map? result)
      {:error-message (:message result)}
      result)))

(defn- golden-data [^java.io.File fixture]
  (let [fixture-name (.getName fixture)
        xml          (slurp fixture)
        parsed       (oracle/consume {:from           xml
                                      :throw-exception true})
        outputs      (into {}
                           (for [feed-type feed-types
                                 pretty?   [false true]]
                             [[feed-type pretty?]
                              (produce-outcome {:feed            (assoc-in parsed [:info :feed-type] feed-type)
                                                :pretty-print    pretty?
                                                :throw-exception true})]))]
    {:fixture fixture-name
     :parsed  parsed
     :outputs outputs}))

(defn- namespaced-atom-feed [extra-namespaces]
  (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
       "<feed xmlns=\"http://www.w3.org/2005/Atom\""
       (apply str (for [i (range extra-namespaces)]
                    (format " xmlns:n%d=\"urn:example:%d\"" i i)))
       ">"
       "<title>Feed</title><id>urn:feed</id>"
       "<updated>2020-01-01T00:00:00Z</updated></feed>"))

(defn- edge-case-definitions []
  (let [doctype-feed (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
                          "<!DOCTYPE feed>"
                          "<feed xmlns=\"http://www.w3.org/2005/Atom\">"
                          "<title>Feed</title><id>urn:feed</id>"
                          "<updated>2020-01-01T00:00:00Z</updated></feed>")]
    [{:id     :compact-timezone-offset
      :kind   :consume
      :input  (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
                   "<feed xmlns=\"http://www.w3.org/2005/Atom\">"
                   "<title>Feed</title><id>urn:feed</id>"
                   "<entry><title>Entry</title>"
                   "<updated>2005-07-19T17:00:42+0230</updated>"
                   "</entry></feed>")}
     {:id     :atom-03-base64-content
      :kind   :consume
      :input  (str "<?xml version=\"1.0\" encoding=\"utf-8\"?>\n"
                   "<feed version=\"0.3\" xmlns=\"http://purl.org/atom/ns#\">\n"
                   "<title>Feed</title>\n"
                   "<modified>2000-01-01T00:00:00Z</modified>\n"
                   "<entry><title>Entry</title><id>urn:entry</id>\n"
                   "<issued>2000-01-01T00:00:00Z</issued>\n"
                   "<modified>2000-01-01T00:00:00Z</modified>\n"
                   "<content type=\"text/html\" mode=\"base64\">\n"
                   "      RXhhbXBs\n      ZSA8Yj5B\n      dG9tPC9i\n      Pg==\n"
                   "</content></entry></feed>\n")}
     {:id     :missing-atom-subtitle
      :kind   :consume
      :input  (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
                   "<feed xmlns=\"http://www.w3.org/2005/Atom\">"
                   "<title>T</title><entry><title>E</title></entry></feed>")}
     {:id     :empty-rss-description
      :kind   :consume
      :input  (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
                   "<rss version=\"2.0\"><channel>"
                   "<title>Feed title</title>"
                   "<link>https://example.com</link>"
                   "<description></description>"
                   "<item><title>Entry title</title>"
                   "<description>Entry description</description></item>"
                   "</channel></rss>")}
     {:id     :doctype-rejected
      :kind   :consume-error
      :input  doctype-feed
      :options {:allow-doctypes false}}
     {:id     :doctype-allowed
      :kind   :consume
      :input  doctype-feed
      :options {:allow-doctypes true}}
     {:id     :namespace-limit
      :kind   :consume-error
      :input  (namespaced-atom-feed 100)}
     {:id     :invalid-xml
      :kind   :consume-error
      :input  "<invalid rss>"}
     {:id     :unknown-protocol
      :kind   :consume-http-error
      :input  "invalid://url"}
     {:id     :invalid-foreign-markup
      :kind   :produce-error
      :feed   {:info           {:feed-type "atom_1.0"
                                :title     "Feed"}
               :entries        []
               :foreign-markup [:plain {} "text"]}}]))

(defn- edge-case-data []
  (mapv
   (fn [{:keys [id kind input options feed] :as definition}]
     (case kind
       :consume
       (assoc definition
              :parsed (oracle/consume (merge {:from            input
                                              :throw-exception true}
                                             options)))
       :consume-error
       (let [{:keys [message]} (oracle/consume (merge {:from input}
                                                      options))]
         (assoc definition :message message))
       :consume-http-error
       (let [{:keys [message]} (oracle/consume-http input)]
         (assoc definition :message message))
       :produce-error
       (let [{:keys [message]} (oracle/produce {:feed feed})]
         (assoc definition :message message))))
   (edge-case-definitions)))

(defn- write-edn! [path data]
  (let [content (with-out-str
                  (binding [pp/*print-right-margin* 120
                            pp/*print-miser-width*  100]
                    (pp/pprint data)))]
    (io/make-parents path)
    (spit path content :encoding "UTF-8")
    (println "wrote" path)))

(defn -main [& args]
  (when-not (= ["--write"] (vec args))
    (binding [*out* *err*]
      (println "usage: clojure.main script/gen-golden.clj --write")
      (println "Explicit --write is required to update committed golden snapshots."))
    (System/exit 1))
  (let [original-time-zone (TimeZone/getDefault)
        original-locale    (Locale/getDefault)]
    (try
      (TimeZone/setDefault (TimeZone/getTimeZone "UTC"))
      (Locale/setDefault (Locale/US))
      (doseq [fixture (fixture-files)]
        (let [base (-> (.getName fixture)
                       (clojure.string/replace #"\.xml$" ".edn"))
              path (io/file "test/buran/golden" base)]
          (write-edn! path (golden-data fixture))))
      (write-edn! (io/file "test/buran/golden/edge-cases.edn")
                  (edge-case-data))
      (println "golden snapshots written")
      (finally
        (TimeZone/setDefault original-time-zone)
        (Locale/setDefault original-locale)))))

(apply -main *command-line-args*)
