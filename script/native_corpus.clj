;; Shared test corpus for the native CLI smoke test and reachability-metadata generation.
;;
;; Modes:
;;   compare              (default) run every case through the JVM CLI and the native
;;                        binary, compare exit code, stdout, stderr and --to output bytes.
;;   --metadata-dir DIR   run every case through the JVM CLI with
;;                        -agentlib:native-image-agent=config-merge-dir=DIR to record
;;                        reachability metadata (used by gen-native-metadata.sh).

(require '[clojure.java.io :as io]
         '[clojure.string :as str])

(import '[com.sun.net.httpserver HttpExchange HttpHandler HttpServer]
        '[java.io File]
        '[java.net InetSocketAddress]
        '[java.nio.charset StandardCharsets]
        '[java.nio.file Files]
        '[java.nio.file.attribute FileAttribute]
        '[java.util Arrays]
        '[java.util.concurrent Executors])

(def ^:private feed-types
  ["atom_1.0" "atom_0.3" "rss_2.0" "rss_1.0"
   "rss_0.94" "rss_0.93" "rss_0.92" "rss_0.91U" "rss_0.91N" "rss_0.9"])

(def ^:private http-feed
  (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n"
       "<rss version=\"2.0\">\n"
       "  <channel>\n"
       "    <title>Buran HTTP caf\u00e9 \u65e5\u672c\u8a9e</title>\n"
       "    <link>http://example.com/</link>\n"
       "    <description>Local fixture feed \u2014 UTF-8</description>\n"
       "    <item>\n"
       "      <title>First entry</title>\n"
       "      <link>http://example.com/1</link>\n"
       "      <description>Hello from the local server</description>\n"
       "      <pubDate>Mon, 01 Jan 2024 00:00:00 GMT</pubDate>\n"
       "    </item>\n"
       "  </channel>\n"
       "</rss>\n"))

(def ^:private http-edn
  (str "{:info {:feed-type \"rss_2.0\" :title \"HTTP EDN\" "
       ":link \"http://example.com/\" :description \"desc\" :language \"en\"} "
       ":entries [{:title \"Entry\" :description {:value \"entry desc\"}}]}\n"))

(def ^:private bad-edn
  "<?xml version=\"1.0\"?>\n")

(def ^:private not-a-map-edn
  "[1 2 3]\n")

;; ---------------------------------------------------------------- CLI options

(defn- parse-args
  [args]
  (loop [args (seq args)
         opts {}]
    (if-not args
      opts
      (let [k (first args)]
        (recur (nnext args) (assoc opts (keyword (subs k 2)) (second args)))))))

;; ---------------------------------------------------------------- Byte helpers

(defn- ->bytes
  ^bytes [^String s]
  (.getBytes s StandardCharsets/UTF_8))

(defn- bytes->str
  [^bytes b]
  (String. ^bytes b StandardCharsets/UTF_8))

(defn- read-bytes
  [^File f]
  (Files/readAllBytes (.toPath f)))

(defn- write-bytes
  [^File f ^bytes b]
  (Files/write (.toPath f) ^bytes b (make-array java.nio.file.OpenOption 0)))

(def ^:private ^File tmp-dir
  (.toFile (Files/createTempDirectory "buran-corpus"
                                      (make-array FileAttribute 0))))

(def ^:private path-counter (atom 0))

(defn- temp-file
  [prefix]
  (File. ^File tmp-dir (str prefix "-" (swap! path-counter inc))))

(defn- bytes=
  [a b]
  (Arrays/equals ^bytes a ^bytes b))

;; ---------------------------------------------------------------- HTTP server

(defn- respond
  [^HttpExchange exchange status content-type body]
  (let [b (if (nil? body) (byte-array 0) (->bytes body))
        ^com.sun.net.httpserver.Headers headers (.getResponseHeaders exchange)]
    (.set headers "Content-Type" content-type)
    (.sendResponseHeaders exchange status (if (zero? (alength b)) -1 (alength b)))
    (when (pos? (alength b))
      (with-open [^java.io.OutputStream os (.getResponseBody exchange)]
        (.write os b)))))

(defn- handler
  [f]
  (reify HttpHandler
    (handle [_ exchange]
      (let [^HttpExchange ex exchange]
        (try
          (f ex)
          (finally
            (.close ex)))))))

(defn- start-server
  []
  (let [^HttpServer server (HttpServer/create (InetSocketAddress. "127.0.0.1" 0) 0)
        executor (Executors/newCachedThreadPool
                  (reify java.util.concurrent.ThreadFactory
                    (newThread [_ r]
                      (doto (Thread. ^Runnable r)
                        (.setDaemon true)))))]
    (.setExecutor server executor)
    (.createContext server "/feed.xml"
                    (handler (fn [^HttpExchange ex]
                               (respond ex 200 "application/rss+xml; charset=UTF-8" http-feed))))
    (.createContext server "/feed.edn"
                    (handler (fn [^HttpExchange ex]
                               (respond ex 200 "application/edn; charset=UTF-8" http-edn))))
    (.createContext server "/redirect"
                    (handler (fn [^HttpExchange ex]
                               (let [^com.sun.net.httpserver.Headers headers (.getResponseHeaders ex)]
                                 (.set headers "Location" "/feed.xml"))
                               (respond ex 302 "text/plain; charset=UTF-8" nil))))
    (.createContext server "/not-found"
                    (handler (fn [^HttpExchange ex]
                               (respond ex 404 "text/plain; charset=UTF-8" "not found"))))
    (.createContext server "/header-check"
                    (handler (fn [^HttpExchange ex]
                               (let [h (.getFirst (.getRequestHeaders ex) "X-Buran-Test")]
                                 (if (= "ok" h)
                                   (respond ex 200 "application/rss+xml; charset=UTF-8" http-feed)
                                   (respond ex 400 "text/plain; charset=UTF-8" "missing header"))))))
    (.start server)
    {:server   server
     :executor executor
     :url      (str "http://127.0.0.1:" (.getPort (.getAddress server)))}))

;; ---------------------------------------------------------------- Runners

(defn- jvm-argv
  [{:keys [classpath metadata-dir]} args]
  (vec (concat [(str (System/getProperty "java.home") "/bin/java")]
               (when metadata-dir
                 [(str "-agentlib:native-image-agent=config-merge-dir=" metadata-dir)])
               ["-cp" classpath
                "buran.cli"]
               args)))

(defn- run-process
  [repo-root argv stdin-bytes]
  (let [in-file  (temp-file "stdin")
        out-file (temp-file "stdout")
        err-file (temp-file "stderr")]
    (write-bytes in-file (or stdin-bytes (byte-array 0)))
    (.delete out-file)
    (.delete err-file)
    (let [pb (ProcessBuilder. ^java.util.List (vec argv))]
      (.directory pb ^File repo-root)
      (.redirectInput pb in-file)
      (.redirectOutput pb out-file)
      (.redirectError pb err-file)
      (let [proc (.start pb)
            code (.waitFor proc)]
        {:exit   code
         :stdout (read-bytes out-file)
         :stderr (read-bytes err-file)}))))

;; ---------------------------------------------------------------- Cases

(defn- build-cases
  [{:keys [repo fixtures fixture-paths edn-files bad-edn-path not-a-map-path url]}]
  (let [fixture-pairs (map vector fixtures fixture-paths)]
    (vec
     (concat
      [{:name "version" :args ["--version"]}
       {:name "help" :args ["--help"]}
       {:name "help-short" :args ["-h"]}
       {:name "help-subcommand" :args ["help"]}
       {:name "usage-missing-command" :args []}
       {:name "usage-unknown-command" :args ["frobnicate"]}
       {:name "usage-unknown-option" :args ["consume" "--nope"]}
       {:name "usage-option-missing-value" :args ["produce" "--to"]}
       {:name "usage-unknown-type" :args ["convert" (first fixture-paths) "--type" "bogus"]}
       {:name "usage-invalid-header" :args ["consume" (str url "/feed.xml") "-H" "NoColon"]}]

      (for [[f path] fixture-pairs]
        {:name (str "consume " f)
         :args ["consume" path]})
      (for [[f path] fixture-pairs]
        {:name (str "consume-full " f)
         :args ["consume" path "--full"]})
      (for [[f path] fixture-pairs]
        {:name (str "consume-json " f)
         :args ["consume" path "--json"]})
      (for [[f path] fixture-pairs]
        {:name (str "convert-default " f)
         :args ["convert" path]})

        ;; stdin / stdout
      (let [fixture-bytes (read-bytes (File. ^String (first fixture-paths)))]
        [{:name "consume-stdin" :args ["consume"] :stdin fixture-bytes}
         {:name "consume-stdin-dash" :args ["consume" "-" "--full"] :stdin fixture-bytes}
         {:name "consume-stdin-json" :args ["consume" "--json"] :stdin fixture-bytes}
         {:name "convert-stdin" :args ["convert" "--type" "atom_1.0"] :stdin fixture-bytes}])

        ;; produce from EDN on disk and stdin
      (for [[f edn-path] (map vector fixtures edn-files)]
        {:name (str "produce " f)
         :args ["produce" edn-path]})
      (for [[f edn-path] (map vector fixtures edn-files)]
        {:name (str "produce-compact " f)
         :args ["produce" edn-path "--compact"]})
      (for [[f edn-path] (map vector fixtures edn-files)]
        {:name (str "produce-stdin " f)
         :args ["produce"]
         :stdin (read-bytes (File. ^String edn-path))})
      [{:name "produce-to-file"
        :args ["produce" (first edn-files) "--to" "{OUT}" "--pretty"]
        :out? true}
       {:name "produce-to-file-compact"
        :args ["produce" (first edn-files) "--to" "{OUT}" "--compact"]
        :out? true}]

        ;; convert matrix: every fixture x every feed type
      (for [[f path] fixture-pairs
            t feed-types]
        {:name (str "convert " f " -> " t)
         :args ["convert" path "--type" t]})
      [{:name "convert-to-file"
        :args ["convert" (first fixture-paths) "--type" "rss_2.0" "--to" "{OUT}" "--compact"]
        :out? true}
       {:name "convert-compact"
        :args ["convert" (first fixture-paths) "--type" "atom_1.0" "--compact"]}]

        ;; HTTP against the local fixture server
      (let [feed-url (str url "/feed.xml")]
        [{:name "http-consume" :args ["consume" feed-url]}
         {:name "http-consume-full" :args ["consume" feed-url "--full"]}
         {:name "http-consume-json" :args ["consume" feed-url "--json"]}
         {:name "http-convert" :args ["convert" feed-url "--type" "atom_1.0"]}
         {:name "http-convert-compact" :args ["convert" feed-url "--type" "rss_2.0" "--compact"]}
         {:name "http-convert-header" :args ["convert" (str url "/header-check") "--header" "X-Buran-Test: ok" "--type" "rss_2.0"]}
         {:name "http-produce" :args ["produce" (str url "/feed.edn")]}
         {:name "http-produce-compact" :args ["produce" (str url "/feed.edn") "--compact"]}
         {:name "http-redirect" :args ["consume" (str url "/redirect")]}
         {:name "http-not-found" :args ["consume" (str url "/not-found")]}
         {:name "http-header-missing" :args ["consume" (str url "/header-check")]}
         {:name "http-header-ok" :args ["consume" (str url "/header-check") "-H" "X-Buran-Test: ok"]}
         {:name "http-header-long" :args ["consume" (str url "/header-check") "--header" "X-Buran-Test: ok"]}
         {:name "http-lenient-encoding" :args ["consume" feed-url "--lenient" "--default-encoding" "UTF-8"]}
         {:name "http-strict" :args ["consume" feed-url "--strict"]}
         {:name "http-to-file" :args ["convert" feed-url "--type" "atom_1.0" "--to" "{OUT}"] :out? true}])

        ;; error paths
      [{:name "error-missing-file"
        :args ["consume" (str (.getPath ^File repo) "/no/such/file.xml")]}
       {:name "error-bad-xml-stdin"
        :args ["consume"]
        :stdin (->bytes "<not-a-feed")}
       {:name "error-invalid-edn"
        :args ["produce" bad-edn-path]}
       {:name "error-edn-not-a-map"
        :args ["produce" not-a-map-path]}
       {:name "error-to-missing-dir"
        :args ["produce" (first edn-files) "--to" (str (.getPath ^File repo) "/no/such/dir/out.xml")]}]))))

;; ---------------------------------------------------------------- Execution

(defn- substitute-out
  [args out-file]
  (mapv #(if (= "{OUT}" %) (.getPath ^File out-file) %) args))

(defn- run-case
  [runner {:keys [args stdin out?]}]
  (let [out-file (when out? (temp-file "out"))]
    (when out-file
      (.delete out-file))
    (let [result (runner (substitute-out args out-file) stdin)]
      (assoc result
             :out-file out-file
             :out-exists? (boolean (and out-file (.exists out-file)))
             :out (when (and out-file (.exists out-file))
                    (read-bytes out-file))))))

(defn- describe-diff
  [c jvm native]
  (let [parts (cond-> []
                (not= (:exit jvm) (:exit native))
                (conj (str "exit code: jvm=" (:exit jvm) " native=" (:exit native)))

                (not (bytes= (:stdout jvm) (:stdout native)))
                (conj (str "stdout differs\n--- jvm ---\n" (bytes->str (:stdout jvm))
                           "\n--- native ---\n" (bytes->str (:stdout native))))

                (not (bytes= (:stderr jvm) (:stderr native)))
                (conj (str "stderr differs\n--- jvm ---\n" (bytes->str (:stderr jvm))
                           "\n--- native ---\n" (bytes->str (:stderr native))))

                (not= (:out-exists? jvm) (:out-exists? native))
                (conj (str "output file existence: jvm=" (:out-exists? jvm)
                           " native=" (:out-exists? native)))

                (and (:out-exists? jvm) (:out-exists? native)
                     (not (bytes= (:out jvm) (:out native))))
                (conj "output file bytes differ"))]
    (when (seq parts)
      (str "FAIL " (:name c) " [" (str/join " " (:args c)) "]\n  "
           (str/join "\n  " parts)))))

(defn- run-compare
  [{:keys [repo]} runner-fn cases]
  (let [failures (reduce
                  (fn [acc c]
                    (let [jvm    (run-case #(runner-fn :jvm %1 %2) c)
                          native (run-case #(runner-fn :native %1 %2) c)
                          diff   (describe-diff c jvm native)]
                      (if diff
                        (do
                          (println diff)
                          (conj acc (:name c)))
                        acc)))
                  []
                  cases)]
    (if (seq failures)
      (do
        (println (str "FAILED: " (count failures) " of " (count cases) " cases differ"))
        1)
      (do
        (println (str "OK: " (count cases) " cases matched between JVM and native binary"))
        0))))

(defn- run-metadata-cases
  [runner-fn cases]
  (doseq [c cases]
    (run-case #(runner-fn :jvm %1 %2) c))
  (println (str "Executed " (count cases) " cases for metadata generation"))
  0)

(defn -main
  [& argv]
  (let [opts (parse-args argv)
        repo (File. ^String (:repo-root opts))
        {:keys [server executor url]} (start-server)
        code (try
               (let [fixture-dir (File. repo "test/buran/fixtures")
                     fixtures (vec (sort (map #(.getName ^File %)
                                              (filter #(and (.isFile ^File %)
                                                            (str/ends-with? (.getName ^File %) ".xml"))
                                                      (.listFiles fixture-dir)))))
                     fixture-paths (mapv #(.getPath (File. fixture-dir %)) fixtures)
                     runner-fn (fn [kind args stdin]
                                 (if (= kind :jvm)
                                   (run-process repo (jvm-argv opts args) stdin)
                                   (run-process repo (into [(:native-bin opts)] args) stdin)))
                     edn-files (vec
                                (for [path fixture-paths]
                                  (let [result (runner-fn :jvm
                                                          ["consume" path "--full"] nil)]
                                    (when-not (zero? (:exit result))
                                      (throw (ex-info (str "failed to build EDN fixture for " path ": "
                                                           (bytes->str (:stderr result)))
                                                      {:exit (:exit result)})))
                                    (let [f (temp-file "edn")]
                                      (write-bytes f (:stdout result))
                                      (.getPath f)))))
                     bad-edn-file (let [f (temp-file "bad-edn")]
                                    (write-bytes f (->bytes bad-edn))
                                    (.getPath f))
                     not-a-map-file (let [f (temp-file "not-a-map")]
                                      (write-bytes f (->bytes not-a-map-edn))
                                      (.getPath f))
                     cases (build-cases {:repo          repo
                                         :fixtures      fixtures
                                         :fixture-paths fixture-paths
                                         :edn-files     edn-files
                                         :bad-edn-path  bad-edn-file
                                         :not-a-map-path not-a-map-file
                                         :url           url})]
                 (if (:metadata-dir opts)
                   (run-metadata-cases runner-fn cases)
                   (run-compare opts runner-fn cases)))
               (finally
                 (.stop ^HttpServer server 0)
                 (.shutdownNow ^java.util.concurrent.ExecutorService executor)))]
    code))

(let [code (try
             (apply -main *command-line-args*)
             (catch Throwable t
               (.printStackTrace t)
               1))]
  (flush)
  (System/exit code))
