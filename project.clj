(defproject buran "0.2.2"
  :description "Bidirectional, data-driven RSS/Atom feed consumer, producer and feeds aggregator"
  :url "https://github.com/alekseysotnikov/buran"
  :main buran.cli
  :license {:name "MIT License"
            :url  "https://opensource.org/licenses/MIT"}
  :dependencies [[org.clojure/clojure "1.8.0"]
                 [com.rometools/rome "2.2.0"]]
  :plugins [[lein-cloverage "1.1.1"]]
  :profiles {:dev     {:source-paths ["dev"]
                       :dependencies [[com.rometools/rome "2.2.0"]]}
             :uberjar {:aot :all}
             :native  {:aot          [buran.cli]
                       :dependencies [[org.slf4j/slf4j-nop "2.0.20"]]}
             :linters {:dependencies [[org.clojure/clojure "1.10.0"]
                                      [clj-kondo "2019.07.18-alpha-SNAPSHOT"]]
                       :plugins      [[lein-kibit "0.1.7"]
                                      [jonase/eastwood "0.3.6"]]}}
  :deploy-repositories {"clojars" {:url           "https://repo.clojars.org"
                                   :sign-releases false
                                   :username      :env/CLOJARS_USERNAME
                                   :password      :env/CLOJARS_TOKEN}}
  :test-selectors {:integration :integration}
  :aliases {"kibit"            ["with-profile" "+linters" "kibit"]
            "eastwood"         ["with-profile" "+linters" "eastwood" "{:continue-on-exception true :namespaces [:source-paths]}"]
            "kondo"            ["with-profile" "+linters" "run" "-m" "clj-kondo.main" "--lint" "src"]
            "integration-test" ["test" ":integration"]})
