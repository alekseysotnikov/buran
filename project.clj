(defproject buran "0.3.0"
  :description "Bidirectional, data-driven RSS/Atom feed consumer, producer and feeds aggregator"
  :url "https://github.com/alekseysotnikov/buran"
  :main buran.cli
  :license {:name "MIT License"
            :url  "https://opensource.org/licenses/MIT"}
  :dependencies [[org.clojure/clojure "1.8.0"]
                 [org.jdom/jdom2 "2.0.6.1"]]
  :plugins [[lein-cloverage "1.1.1"]]
  :profiles {:uberjar {:aot :all}
             :native  {:aot [buran.cli]}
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
