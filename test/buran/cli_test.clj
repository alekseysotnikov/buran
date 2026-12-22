(ns buran.cli-test
  (:require [buran.cli :as cli]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test :refer :all])
  (:import [java.io File StringReader StringWriter]))

(def ^:private short-feed
  (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n"
       "<rss version=\"2.0\"><channel>"
       "<title>Test feed</title>"
       "<link>http://example.com/</link>"
       "<description>desc</description>"
       "<language>en</language>"
       "<item>"
       "<title>Entry</title>"
       "<link>http://example.com/1</link>"
       "<description>entry desc</description>"
       "<pubDate>Mon, 01 Jan 2024 00:00:00 GMT</pubDate>"
       "</item>"
       "</channel></rss>"))

(defn- run-cli
  [args in]
  (let [out (StringWriter.)
        err (StringWriter.)]
    (binding [*in*  (StringReader. (or in ""))
              *out* out
              *err* err]
      {:exit (cli/run-cli args)
       :out  (str out)
       :err  (str err)})))

(defn- temp-file
  [prefix content]
  (let [f (File/createTempFile prefix ".tmp")]
    (.deleteOnExit f)
    (spit f content)
    (.getPath f)))

(defn- usage-error?
  [f]
  (try
    (f)
    false
    (catch clojure.lang.ExceptionInfo e
      (= ::cli/usage-error (:type (ex-data e))))))

(deftest feed-types-test
  (testing "all documented feed types are listed"
    (is (= 10 (count cli/feed-types)))
    (is (= #{"atom_1.0" "atom_0.3" "rss_2.0" "rss_1.0"
             "rss_0.94" "rss_0.93" "rss_0.92" "rss_0.91U" "rss_0.91N" "rss_0.9"}
           (set cli/feed-types)))))

(deftest parse-args-test
  (testing "command, positional and flags"
    (let [{:keys [command options positionals]} (cli/parse-args ["consume" "feed.xml" "--full" "--json"])]
      (is (= "consume" command))
      (is (= ["feed.xml"] positionals))
      (is (= {:full true :json true} options))))

  (testing "flags may precede the command and source"
    (let [{:keys [command options positionals]} (cli/parse-args ["--json" "consume" "--full" "-"])]
      (is (= "consume" command))
      (is (= ["-"] positionals))
      (is (= {:full true :json true} options))))

  (testing "value options support inline = form"
    (let [{:keys [command options]} (cli/parse-args ["convert" "in.xml" "--type=rss_2.0" "--to=out.xml"])]
      (is (= "convert" command))
      (is (= {:type "rss_2.0" :to "out.xml"} options))))

  (testing "repeated headers become a map"
    (let [{:keys [options]} (cli/parse-args ["consume" "http://example.com/feed"
                                             "-H" "Accept: application/xml"
                                             "--header" "X-One: 1"])]
      (is (= {"Accept" "application/xml" "X-One" "1"} (:headers options)))))

  (testing "charset and pretty flags"
    (is (= {:lenient true} (:options (cli/parse-args ["consume" "--lenient"]))))
    (is (= {:lenient false} (:options (cli/parse-args ["consume" "--strict"]))))
    (is (= {:pretty true} (:options (cli/parse-args ["produce" "--pretty"]))))
    (is (= {:pretty false} (:options (cli/parse-args ["produce" "--compact"]))))
    (is (= {:default-encoding "UTF-8"} (:options (cli/parse-args ["consume" "--default-encoding" "UTF-8"])))))

  (testing "-- ends option parsing"
    (let [{:keys [options positionals]} (cli/parse-args ["consume" "--" "-weird-file.xml"])]
      (is (= ["-weird-file.xml"] positionals))
      (is (= {} options))))

  (testing "malformed input raises usage errors"
    (is (usage-error? #(cli/parse-args ["consume" "--nope"])))
    (is (usage-error? #(cli/parse-args ["produce" "--to"])))
    (is (usage-error? #(cli/parse-args ["consume" "-H" "NoColon"])))
    (is (usage-error? #(cli/parse-args ["consume" "-H" ": empty-name"])))
    (is (usage-error? #(cli/parse-args ["consume" "a" "b"])))
    (is (usage-error? #(cli/parse-args ["consume" "--full=yes"])))))

(deftest source-kind-test
  (is (= :stdin (cli/source-kind nil)))
  (is (= :stdin (cli/source-kind "-")))
  (is (= :url (cli/source-kind "http://example.com/feed.xml")))
  (is (= :url (cli/source-kind "https://example.com/feed.xml")))
  (is (= :file (cli/source-kind "feed.xml")))
  (is (= :file (cli/source-kind "/tmp/feed.xml"))))

(deftest help-and-version-test
  (testing "--help lists commands and flags"
    (let [{:keys [exit out err]} (run-cli ["--help"] nil)]
      (is (= 0 exit))
      (is (empty? err))
      (doseq [token ["consume" "produce" "convert"
                     "SOURCE" "--full" "--json" "--to" "--type"
                     "--pretty" "--compact" "--header" "--lenient" "--strict"
                     "--default-encoding" "--debug" "--help" "--version"]]
        (is (str/includes? out token) (str "help missing " token)))))

  (testing "help subcommand"
    (is (= 0 (:exit (run-cli ["help"] nil)))))

  (testing "--version prints buran <project version>"
    (let [{:keys [exit out err]} (run-cli ["--version"] nil)]
      (is (= 0 exit))
      (is (empty? err))
      (is (= (str "buran " (cli/version) "\n") out))
      (is (re-find #"^buran \d+\.\d+\.\d+$" (str/trim out))))))

(deftest consume-test
  (testing "consume from stdin prints shrunk EDN"
    (let [{:keys [exit out err]} (run-cli ["consume"] short-feed)
          feed (edn/read-string out)]
      (is (= 0 exit))
      (is (empty? err))
      (is (= "rss_2.0" (get-in feed [:info :feed-type])))
      (is (= "Test feed" (get-in feed [:info :title])))
      (is (= 1 (count (:entries feed))))
      (is (= "Entry" (-> feed :entries first :title)))))

  (testing "consume from file and stdin dash"
    (let [path (temp-file "feed" short-feed)]
      (is (= 0 (:exit (run-cli ["consume" path] nil))))
      (is (= 0 (:exit (run-cli ["consume" "-"] short-feed))))))

  (testing "consume --full keeps empty values"
    (let [xml (str "<rss version=\"2.0\"><channel><title>T</title>"
                   "<link>http://example.com/</link><description>D</description>"
                   "<item><title>E</title><description></description></item>"
                   "</channel></rss>")
          shrunk (edn/read-string (:out (run-cli ["consume"] xml)))
          full (edn/read-string (:out (run-cli ["consume" "--full"] xml)))]
      (is (not= full shrunk))))

  (testing "consume --json prints JSON"
    (let [{:keys [exit out err]} (run-cli ["consume" "--json"] short-feed)]
      (is (= 0 exit))
      (is (empty? err))
      (is (str/starts-with? out "{"))
      (is (str/includes? out "\"info\""))
      (is (str/includes? out "\"feed-type\":\"rss_2.0\""))
      (is (str/includes? out "\"entries\""))
      (is (re-find #"2024-01-01T00:00:00\.000Z" out)))))

(deftest json-str-test
  (is (= "null" (cli/json-str nil)))
  (is (= "true" (cli/json-str true)))
  (is (= "42" (cli/json-str 42)))
  (is (= "\"a\\\"b\\n\"" (cli/json-str "a\"b\n")))
  (is (= "{\"a\":1,\"b\":[true,null]}" (cli/json-str {:b [true nil] :a 1})))
  (is (= "\"value\"" (cli/json-str :value))))

(deftest produce-test
  (testing "produce reads EDN from stdin and prints XML"
    (let [feed (edn/read-string (:out (run-cli ["consume" "--full"] short-feed)))
          {:keys [exit out err]} (run-cli ["produce"] (pr-str feed))]
      (is (= 0 exit))
      (is (empty? err))
      (is (str/starts-with? out "<?xml"))
      (is (str/includes? out "<rss"))
      (is (str/includes? out "<title>Test feed</title>"))))

  (testing "produce --compact is shorter than pretty output"
    (let [feed (pr-str (edn/read-string (:out (run-cli ["consume" "--full"] short-feed))))
          pretty (:out (run-cli ["produce"] feed))
          compact (:out (run-cli ["produce" "--compact"] feed))]
      (is (< (count compact) (count pretty)))
      (is (str/starts-with? compact "<?xml"))))

  (testing "produce --to writes a file"
    (let [feed (pr-str (edn/read-string (:out (run-cli ["consume" "--full"] short-feed))))
          out-path (temp-file "out" "")
          {:keys [exit out err]} (run-cli ["produce" "--to" out-path] feed)]
      (is (= 0 exit))
      (is (empty? out))
      (is (empty? err))
      (is (str/includes? (slurp out-path) "<rss"))))

  (testing "produce accepts numeric image dimensions from EDN (Long)"
    (let [feed (pr-str {:info {:feed-type "rss_2.0"
                               :title "Feed"
                               :link "http://example.com/"
                               :description "desc"
                               :language "en"
                               :image {:url "http://example.com/logo.png"
                                       :title "logo"
                                       :link "http://example.com/"
                                       :width 144
                                       :height 400}}
                        :entries []})
          {:keys [exit out err]} (run-cli ["produce"] feed)]
      (is (= 0 exit))
      (is (empty? err))
      (is (str/includes? out "<width>144</width>"))
      (is (str/includes? out "<height>400</height>")))))

(deftest convert-test
  (testing "convert accepts every documented feed type"
    (let [path (temp-file "feed" short-feed)]
      (doseq [t cli/feed-types]
        (let [{:keys [exit out err]} (run-cli ["convert" path "--type" t] nil)]
          (is (= 0 exit) (str "feed type " t " failed: " err))
          (is (str/starts-with? out "<?xml") (str "feed type " t " produced no XML"))))))

  (testing "convert defaults to the input format"
    (let [path (temp-file "feed" short-feed)
          {:keys [exit out]} (run-cli ["convert" path] nil)]
      (is (= 0 exit))
      (is (str/includes? out "<rss"))))

  (testing "convert --to writes a file"
    (let [path (temp-file "feed" short-feed)
          out-path (temp-file "out" "")
          {:keys [exit out err]} (run-cli ["convert" path "--type" "atom_1.0" "--to" out-path] nil)]
      (is (= 0 exit))
      (is (empty? out))
      (is (empty? err))
      (is (str/includes? (slurp out-path) "<feed")))))

(deftest error-contract-test
  (testing "usage errors exit 2 with a hint on stderr"
    (doseq [args [[] ["frobnicate"] ["consume" "--nope"] ["convert" "f.xml" "--type" "bogus"]]]
      (let [{:keys [exit out err]} (run-cli args nil)]
        (is (= 2 exit) (str "args " args))
        (is (empty? out))
        (is (str/starts-with? err "buran: "))
        (is (str/includes? err "Run 'buran --help' for usage.")))))

  (testing "option not valid for the command is a usage error"
    (let [{:keys [exit err]} (run-cli ["consume" "--to" "x.xml"] nil)]
      (is (= 2 exit))
      (is (str/includes? err "option not valid for consume"))))

  (testing "data errors exit 1 with a single buran: line"
    (let [{:keys [exit out err]} (run-cli ["consume" "/no/such/feed.xml"] nil)]
      (is (= 1 exit))
      (is (empty? out))
      (is (= 1 (count (str/split-lines (str/trim err)))))
      (is (str/starts-with? err "buran: "))))

  (testing "invalid EDN exits 1"
    (let [{:keys [exit err]} (run-cli ["produce"] "{:a")]
      (is (= 1 exit))
      (is (str/includes? err "invalid EDN"))))

  (testing "non-map EDN exits 1"
    (let [{:keys [exit err]} (run-cli ["produce"] "[1 2 3]")]
      (is (= 1 exit))
      (is (str/includes? err "EDN input must be a feed map"))))

  (testing "--debug includes a stack trace"
    (let [{:keys [exit err]} (run-cli ["consume" "/no/such/feed.xml" "--debug"] nil)]
      (is (= 1 exit))
      (is (str/includes? err "buran: "))
      (is (str/includes? err "Exception")))
    (let [{:keys [exit err]} (run-cli ["consume" "/no/such/feed.xml" "--debug"] nil)]
      (is (= 1 exit))
      (is (> (count (str/split-lines err)) 1)))))
