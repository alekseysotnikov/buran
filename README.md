![](pic/buran.png)

> Buran (meaning "Snowstorm" or "Blizzard") was the first spaceplane to be produced as part of the Soviet/Russian Buran programme. [Wikipedia](https://en.wikipedia.org/wiki/Buran_(spacecraft))

# Buran 🌀 (*native*)


**Parse and generate RSS/Atom feeds in Clojure**

[![Clojars Project](https://img.shields.io/clojars/v/buran.svg)](https://clojars.org/buran)
[![CircleCI](https://circleci.com/gh/alekseysotnikov/buran.svg?style=shield)](https://circleci.com/gh/alekseysotnikov/buran)
[![codecov](https://codecov.io/gh/alekseysotnikov/buran/branch/master/graph/badge.svg)](https://codecov.io/gh/alekseysotnikov/buran)
[![CodeScene System Mastery](https://codescene.io/projects/9187/status-badges/system-mastery)](https://codescene.io/projects/9187)
[![CodeScene Code Health](https://codescene.io/projects/9187/status-badges/code-health)](https://codescene.io/projects/9187)

Buran is a bidirectional feed library: parse any RSS/Atom feed into Clojure data structures, transform them with standard functions, and produce feeds in any format. Implemented in native Clojure on top of [JDOM2](https://github.com/hunterhacker/jdom) with a data-driven approach and no ROME runtime dependency.

Buran can be used as an aggregator for various feed formats, converting them into regular Clojure data structures. When consuming a feed, Buran creates a map, which can be read or manipulated using regular functions such as ```filter```, ```sort```, ```assoc```, ```dissoc```, and more. After the modifications, Buran can generate your own feed, for example, in a different format (RSS 2.0, 1.0, 0.9x or Atom 1.0, 0.3).

Buran is also available as a [standalone native binary](#cli-native-binary).
## Quick Start
````clojure
;; Add to deps.edn
{:deps {buran/buran {:mvn/version "0.3.0"}}}

;; Or to project.clj
[buran "0.3.0"]

;; In your namespace
(ns your.app
  (:require [buran.core :as buran]))

;; Parse a feed
(def data (buran/consume-http "https://stackoverflow.com/feeds/tag?tagnames=clojure"))

;; Generate a feed
(buran/produce {:info {:feed-type "atom_1.0" :title "My Feed"}
                :entries [{:title "Hello" :description {:value "World"}}]})
````
## Usage

Regardless of the feed format you are working with and whether you want to consume or produce a new feed, Buran uses the same data structure every time. Buran's API is concise, with functions such as `consume`, `consume-http`, `produce`, and some helpers to manipulate feeds, including `combine-feeds`, `filter-entries`, `sort-entries-by` and `shrink`. The basic workflow involves passing the data structure to the API functions repeatedly. See [Basic API Reference](#basic-api-reference) and [Feed helpers](#feed-helpers) for details.

### Examples

Consume a feed from String
````clojure
(def feed "<?xml version=\"1.0\" encoding=\"UTF-8\"?>
           <feed xmlns=\"http://www.w3.org/2005/Atom\">
             <title>Feed title</title>
             <subtitle />
             <entry>
               <title>Entry title</title>
               <author>
                 <name />
               </author>
               <summary>entry description</summary>
             </entry>
           </feed>
           ")
(shrink (consume feed))
=>
{:info    {:feed-type "atom_1.0", 
           :title     "Feed title"},
 :entries [{:title       "Entry title", 
            :description {:value "entry description"}}]}
````

Produce a feed

````clojure
(def feed {:info {:feed-type "atom_1.0"
                  :title     "Feed title"}
           :entries [{:title       "Entry title"
                      :description {:value "entry description"}}]})
(produce feed)
=>
"<?xml version=\"1.0\" encoding=\"UTF-8\"?>
 <feed xmlns=\"http://www.w3.org/2005/Atom\">\r
   <title>Feed title</title>\r
   <subtitle />\r
   <entry>\r
     <title>Entry title</title>\r
     <author>\r
       <name />\r
     </author>\r
     <summary>entry description</summary>\r
   </entry>\r
 </feed>
 "
````

Consume a feed over http

````clojure
(consume-http "https://stackoverflow.com/feeds/tag?tagnames=clojure")
=>
{:info {...},
 :entries [...],
 :foreign-markup [...]}
````

Shrink a feed (remove nils, empty colls, maps and etc.)

```clojure
(shrink (consume-http "https://stackoverflow.com/feeds/tag?tagnames=clojure"))
=>
{:info {:description "most recent 30 from stackoverflow.com",
        :feed-type "atom_1.0",
        :published-date #inst"2018-08-20T08:03:33.000-00:00",
        :title "Active questions tagged clojure - Stack Overflow",
        :link "https://stackoverflow.com/questions/tagged/?tagnames=clojure&sort=active",
        :uri "https://stackoverflow.com/feeds/tag?tagnames=clojure",
        :links [{:href "https://stackoverflow.com/questions/tagged/?tagnames=clojure&sort=active",
                 :type "text/html",
                 :rel "alternate",
                 :length 0}, ...]},
 :entries [{:description {:type "html", :value "<p>..."},
            :updated-date #inst"2018-08-20T06:16:12.000-00:00",
            :foreign-markup [...],
            :published-date #inst"2018-08-20T05:54:39.000-00:00",
            :title "Clojure evaluate lazy sequence",
            :author "Constantine",
            :categories [{:name "clojure", :taxonomy-uri "https://stackoverflow.com/tags"}, ...],
            :link "https://stackoverflow.com/questions/51924808/clojure-evaluate-lazy-sequence",
            :uri "https://stackoverflow.com/q/51924808",
            :authors [{:name "Constantine", :uri "https://stackoverflow.com/users/4201205"}],
            :links [{:href "https://stackoverflow.com/questions/51924808/clojure-evaluate-lazy-sequence",
                     :rel "alternate",
                     :length 0}]}, ...],
 :foreign-markup [...]}
```
### Supported Formats
      
| Format   | Parse | Generate | Notes        |
|----------|-------|----------|--------------|
| Atom 1.0 |   ✅  | ✅       | Full support |
| Atom 0.3 |   ✅  | ✅       | Legacy       |
| RSS 2.0  |   ✅  | ✅       | Most common  |
| RSS 1.0  |   ✅  | ✅       | RDF-based    |
| RSS 0.9x |   ✅  | ✅       | Various variants |
| RSS 0.9  |   ✅  | ✅       | Original     |

### Basic API Reference
#### `consume`
Parse a feed from string, file, reader, or other sources.

````clojure
;; Shortcut
(consume "<?xml version=\"1.0\"?><feed>...</feed>")

;; With options
(consume {:from             (java.io.File. "/path/to/feed.xml")
                                        ; String (raw XML), File, Reader, InputStream, W3C DOM document, JDOM document, W3C SAX InputSource, or fn returning one
          :validate         false       ; Indicates if the input should be validated
          :locale           (Locale/US) ; java.util.Locale
          :xml-healer-on    true        ; Healing trims leading chars from the stream (empty spaces and comments) until the XML prolog.
                                        ; Healing resolves HTML entities (from literal to code number) in the reader.
                                        ; The healing is done only with the File and Reader.
          :allow-doctypes   false       ; You should only activate it when the feeds that you process are absolutely trustful
          :throw-exception  false       ; false - return map with an exception, throw an exception otherwise
         })
````
| Option | Type | Default | Description |
|--------|------|---------|-------------|
| `:from` | String, File, Reader, InputStream, W3C DOM, JDOM, SAX InputSource, fn | **required** | Source to parse (`String` is raw XML, not a path) |
| `:validate` | boolean | `false` | Validate XML against DTD/schema |
| `:locale` | `java.util.Locale` | `(Locale/US)` | Locale for parsing |
| `:xml-healer-on` | boolean | `true` | Trim whitespace/comments before XML prolog; resolve HTML entities (File and Reader sources only) |
| `:allow-doctypes` | boolean | `false` | Allow DOCTYPE declarations (⚠️ security risk - only for trusted sources) |
| `:throw-exception` | boolean | `false` | If `false`, return `{:message string :error Throwable}` on error; if `true`, throw exception |

#### `consume-http`
Fetch and parse a feed over HTTP.

````clojure
;; Shortcut
(consume-http "https://example.com/feed.xml")

;; With options
(consume-http {:from             "https://stackoverflow.com/feeds/tag?tagnames=clojure" 
                                                      ; <http url string>, URL, File, InputStream
               :headers          {"X-Header" "Value"} ; Request's HTTP headers map
               :lenient          true                 ; Indicates if the charset encoding detection should be relaxed
               :default-encoding "US-ASCII"           ; Supports: UTF-8, UTF-16, UTF-16BE, UTF-16LE, CP1047, US-ASCII
               :content-type     "application/atom+xml; charset=UTF-8" ; InputStream Content-Type override (optional)
               ... 
               + All options applied to a (consume) call.
              })
````

| Option | Type | Default | Description |
|--------|------|---------|-------------|
| `:from` | String URL, `java.net.URL`, File, InputStream | **required** | URL or source to fetch |
| `:headers` | map | `{}` | HTTP headers; `User-Agent: buran` is sent by default and entries here (e.g., `{"User-Agent" "MyApp"}`) override defaults; for `InputStream`, a case-insensitive `:content-type` / `"Content-Type"` / `"content-type"` entry supplies the content type |
| `:lenient` | boolean | `true` | Relaxed charset encoding detection |
| `:default-encoding` | String | `"US-ASCII"` | Fallback encoding: `UTF-8`, `UTF-16`, `UTF-16BE`, `UTF-16LE`, `CP1047`, `US-ASCII` |
| `:content-type` | String | `nil` | Content-Type override for InputStream sources (takes precedence over `:headers`) |

*Beware!* ```consume-http``` from either http url string or URL is rudimentary and works only for simplest cases. It uses `java.net.URLConnection` with default connection behavior: same-protocol redirects are followed automatically, while cross-protocol redirects may not be, and non-2xx responses fail.
Please consider using a separate library like [clj-http](https://github.com/dakrone/clj-http) or [http-kit](http://www.http-kit.org/client.html) for fetching the feed.



#### `produce`
Generate RSS/Atom feed as string, file, or DOM.

````clojure
(produce {:feed            {:info {:feed-type "atom_1.0" ; Supports: atom_1.0, atom_0.3, rss_2.0, 
                                                         ; rss_1.0, rss_0.94, rss_0.93, rss_0.92, 
                                                         ; rss_0.91U (Userland), rss_0.91N (Netscape), 
                                                         ; rss_0.9
                                   :title "Feed title"}
                            :entries [{:title       "Entry 1 title"
                                       :description {:value "entry description"}}]
                            :foreign-markup nil}

          :to              :string ; <file path string>, :string, :w3cdom, :jdom, File, Writer
          :pretty-print    true    ; Pretty-print XML output
          :throw-exception false   ; false - return map with an exception, throw an exception otherwise
         })
````
| Option | Type | Default | Description |
|--------|------|---------|-------------|
| `:feed` | map | `nil` (uses argument as feed) | Feed data structure to generate |
| `:to` | `:string`, `:w3cdom`, `:jdom`, String (file path), File, Writer | `:string` | Output destination |
| `:pretty-print` | boolean | `true` | Pretty-print XML output |
| `:throw-exception` | boolean | `false` | If `false`, return `{:message string :error Throwable}` on error; if `true`, throw exception |

#### `shrink`
Remove `nil` values, empty strings, and empty collections (maps, sequences/vectors, and sets) from feed data. `false` values are kept.
```clojure
(shrink feed)
```

### Feed helpers

Buran includes helpers that operate on feed data structures:

- `(combine-feeds feed & feeds)` — combines entries from all feeds into the first feed.
- `(filter-entries pred feed)` — keeps only entries for which `(pred entry)` is truthy.
- `(sort-entries-by keyfn feed)` / `(sort-entries-by keyfn comp feed)` — sorts entries by `keyfn`, optionally using comparator `comp`.

```clojure
(-> feed
    (filter-entries #(= "Clojure" (:author %)))
    (sort-entries-by :published-date))

(combine-feeds feed-a feed-b)
```

### Foreign markup

Non-standard feed and entry elements are exposed as `:foreign-markup`, a vector of Hiccup forms `[tag attrs & children]` (or `nil` when there is no foreign markup).

**Breaking change in 0.2.0:** `:foreign-markup` replaced the previous raw list of Rome/JDOM elements with Hiccup data as described below.

```clojure
[:dc/creator {:xmlns/dc "http://purl.org/dc/elements/1.1/"} "Author"]
```

- Element text, including whitespace, and child order are preserved; CDATA is returned as plain text.
- Comments are represented as `[:!-- "comment"]`.
- Prefixed tags and attributes use qualified keywords (`:dc/creator`, `:xlink/href`), while namespace declarations are ordinary attributes (`:xmlns "uri"`, `:xmlns/dc "uri"`).
- `produce` accepts the same shape back (a vector of forms or `nil`; `[]` means no foreign markup).
- Processing instructions and entity references are not preserved.

## CLI (native binary)

Buran also ships as a standalone native executable (`buran`) built with GraalVM Native Image. It starts in a few milliseconds and needs no JVM at runtime, while producing the same output as the Clojure library.

### Install

#### Homebrew 
Supported on macOS/Linux (amd64/arm64).

```bash
brew tap alekseysotnikov/buran https://github.com/alekseysotnikov/buran
brew trust alekseysotnikov/buran   # Homebrew 7+: trust the third-party tap
brew install buran
```

#### Download from GitHub
Download the archive for your platform from [GitHub Releases](https://github.com/alekseysotnikov/buran/releases):

- `buran-<version>-linux-amd64.tar.gz`
- `buran-<version>-linux-arm64.tar.gz`
- `buran-<version>-macos-amd64.tar.gz`
- `buran-<version>-macos-arm64.tar.gz`
- `buran-<version>.jar` — library jar (also on [Clojars](https://clojars.org/buran))

Extract it and put `buran` on your `PATH`:

```bash
tar -xzf buran-0.3.0-macos-arm64.tar.gz
sudo mv buran /usr/local/bin/
buran --version
```

#### Windows 
There is no native Windows build; on Windows use WSL2 with the Linux amd64 archive. With the JVM you can run the same CLI from a checkout with `lein run -- <args>`.

### Commands

```
Usage:
  buran consume [SOURCE] [--full] [--json]
  buran produce [SOURCE] [--to FILE] [--pretty|--compact]
  buran convert [SOURCE] [--type FORMAT] [--to FILE] [--pretty|--compact]
  buran --help | --version
```

`SOURCE` is:

- omitted or `-` — read from stdin
- `http(s)://...` — fetch over HTTP
- anything else — read from a file

| Command | Description |
|---------|-------------|
| `consume` | Parse a feed and print it as EDN (shrunk with `shrink` by default) |
| `produce` | Read an EDN feed map from `SOURCE` (stdin, URL or file) and print XML |
| `convert` | Parse a feed and re-emit it in another format |

| Option | Description |
|--------|-------------|
| `--full` | `consume`: do not shrink empty values |
| `--json` | `consume`: print JSON instead of EDN (keyword keys become strings, `#inst` dates become ISO-8601 strings) |
| `--to FILE` | `produce`/`convert`: write XML to `FILE` instead of stdout |
| `--type FORMAT` | `convert`: output feed type: `atom_1.0`, `atom_0.3`, `rss_2.0`, `rss_1.0`, `rss_0.94`, `rss_0.93`, `rss_0.92`, `rss_0.91U`, `rss_0.91N`, `rss_0.9` |
| `--pretty` | Pretty-print XML (default) |
| `--compact` | Do not pretty-print XML |
| `-H`, `--header 'Name: Value'` | `consume`/`convert` over HTTP: add a request header (repeatable) |
| `--lenient` | `consume`/`convert` over HTTP: lenient charset detection (default) |
| `--strict` | `consume`/`convert` over HTTP: strict charset detection |
| `--default-encoding ENC` | `consume`/`convert` over HTTP: fallback encoding |
| `--debug` | Show stack traces on errors (or set `BURAN_DEBUG=1`) |
| `-h`, `--help` | Show help |
| `--version` | Show version |

Exit codes: `0` on success, `1` for data/runtime errors (a single `buran: <message>` line on stderr), `2` for usage errors.

### Examples

```bash
# Parse a local feed as EDN
buran consume feed.xml

# Read a feed from stdin and print JSON
cat feed.xml | buran consume --json

# Read an EDN feed map and write compact XML to a file
buran produce feed.edn --compact --to out.xml

# Convert Atom to RSS 2.0
buran convert atom.xml --type rss_2.0

# Fetch a URL with a custom header and convert it
buran convert https://example.com/feed.xml -H 'Authorization: Bearer token' --type atom_1.0
```

### `consume-http` caveat

URL sources use Buran's `consume-http`, which opens the URL with `java.net.URLConnection` and parses the response with Buran's native XML parser. Non-2xx responses fail with exit code `1`, same-protocol redirects are followed by the default `URLConnection` behavior (cross-protocol redirects may not be), and request headers can be added with `-H`. Charset detection defaults to lenient mode; use `--strict` or `--default-encoding ENC` to control it. As with the library, only fetch feeds you trust.

### Building from source

Native builds use Leiningen only (no extra build tooling). The build is pinned to **Oracle GraalVM 25.0.1**; `script/build-native.sh` refuses to run with any other GraalVM version and checks for PGO support (`--pgo-instrument`), which is not available in GraalVM Community Edition.

```bash
script/build-native.sh          # release build, PGO, outputs target/native/buran
script/build-native-quick.sh    # optional dev quick build (-Ob, no PGO), outputs target/native/buran-quick
script/native-smoke-test.sh     # diffs native vs JVM over the full corpus
script/gen-native-metadata.sh   # regenerates reachability metadata
```

- `script/build-native-quick.sh` is a dev-only iteration path: it compiles the same native profile with `-Ob` and no PGO, producing `target/native/buran-quick` instead of the release binary. It finishes much faster than the release build at the cost of runtime optimization; use `BURAN_NATIVE_BIN=target/native/buran-quick script/native-smoke-test.sh` to check behavior. Release builds and the default smoke-test binary remain `script/build-native.sh` / `target/native/buran`.

- `script/build-native.sh` AOT-compiles `buran.cli` (`lein with-profile +native compile`) and runs `native-image` with `--no-fallback --initialize-at-build-time --enable-url-protocols=http,https -H:+AddAllCharsets -H:+ReportExceptionStackTraces -march=compatibility -Dburan.version=<version>`. It first builds an instrumented image (`--pgo-instrument`), profiles 42 CLI runs, and builds the final binary with `--pgo=<profiles>` (see [Native profile-guided optimization](#native-profile-guided-optimization)). The version in `buran --version` is read from `project.clj` and embedded at build time.
- Reachability metadata for JDOM2 and Clojure reflection is committed at `resources/META-INF/native-image/buran/buran/reachability-metadata.json` and picked up automatically from the classpath. Regenerate it with `script/gen-native-metadata.sh` whenever code paths that touch reflection or resources change.
- `script/native-smoke-test.sh` compares the native binary against the JVM CLI over all fixtures × all 10 feed types × every command, file/stdin/stdout, HTTP cases served by a local `com.sun.net.httpserver.HttpServer` (no external network), and error paths, including exit codes and streams.
- CircleCI runs the native build and smoke test on `container-registry.oracle.com/graalvm/native-image:25.0.1` and stores the binary as an artifact.
- [Release workflow](.github/workflows/release.yml) (`<version>` tags or `workflow_dispatch`) builds Linux/macOS amd64/arm64 archives with Oracle GraalVM 25.0.1, publishes the GitHub Release, and updates `Formula/buran.rb` on `master`. [Clojars workflow](.github/workflows/clojars.yml) deploys the jar using `CLOJARS_USERNAME` and `CLOJARS_TOKEN` secrets.

### Native security note

GraalVM's native-image security report says **"Binary includes Java deserialization."** Build-report and analysis call-tree tracing show this reachability comes from the JDK HTTPS trust-store initialization path: `sun.security.ssl.SSLContextImpl$DefaultManagersHolder` initializes `TrustStoreManager`, which calls `KeyStore.load` and `JceKeyStore.engineLoad`, which constructs `java.io.ObjectInputStream`. Buran's own source has no serialization API calls, and feed bytes, URLs, headers, files, and CLI arguments never reach `ObjectInputStream.readObject`. The deserialization warning is therefore accepted for the enabled JDK HTTPS support: there is no CLI-controlled input path to Java deserialization.

### Native heap configuration

Buran keeps the GraalVM default maximum heap: 80% of physical RAM (`-R:MaximumHeapSizePercent=80`). `script/build-native.sh` does not set an explicit `-R:MaximumHeapSizePercent` or `-R:MaxHeapSize`; this heap value is an upper bound and does not preallocate memory.

On a macOS arm64 host with 8 GiB RAM and GraalVM 25.0.1, `/usr/bin/time -l` measured these native peak RSS values across three runs: `--version` 10.2-10.8 MiB, `--help` 8.7-8.9 MiB, `consume nasa --full` 32.1-32.4 MiB, `consume stackoverflow --full` 26.4-26.9 MiB, synthetic 1 MB atom/rss `consume --full` 85.4-94.0 MiB, synthetic 10 MB atom/rss `consume --full` 225.6-257.0 MiB, `convert` atom-10mb to compact RSS 257.5-297.2 MiB, and `produce` nasa/stackoverflow compact 20.5-26.0 MiB. The largest observed peak (297 MiB) is far below the 6.4 GiB default cap (80% of 8 GiB). An explicit fixed cap would be host-dependent and a lower limit would risk OOM on large feeds, so the default is retained.

### Native profile-guided optimization

`script/build-native.sh` builds a PGO-optimized binary by default. It first builds an instrumented image with `--pgo-instrument`, runs 42/42 representative CLI profile runs over the committed fixture corpus (`--version`, `--help`, `consume` over all eight fixtures in default and `--full` modes, `convert` over four representative fixtures across RSS 2.0/Atom 1.0 and pretty/compact output, and `produce` over all eight fixture EDN inputs), and then builds `target/native/buran` with `--pgo=<comma-separated profile files>`.

Each instrumented run writes `default.iprof` in its own temporary directory created with `mktemp -d`. The script collects those profiles for `--pgo=`, removes the temporary directory with a `trap` on exit, and never commits, stages, or ships profile files; rebuilding from the tracked fixtures regenerates them. The instrumented binary is temporary and is not shipped.

On a macOS arm64 host with 8 GiB RAM and Oracle GraalVM 25.0.1, comparing non-PGO and PGO builds of the same source over 42 measured CLI scenarios gave:

- Binary size: 50,544,792 bytes -> 39,350,840 bytes (-22.1%).
- Wall-time median improvement: -10.5%, ranging from -1.6% to -35.5%; no scenario regressed. Category medians: consume -12.9%, convert -8.7%, produce -7.8%, startup -3.6%, synthetic 1 MB/10 MB consume -28.3%.
- Peak resident memory was lower in every measured scenario, with reductions from 1.7% to 16.2%.
- `script/native-smoke-test.sh`: 175/175 cases matched between JVM and native binaries.
- Build cost: `script/build-native.sh` took 7m28s total with PGO (instrumented build 4m16s, optimized build 2m41s, plus the profile runs and setup) versus a 3m19s non-PGO `native-image` build, roughly doubling native build time.

The throughput, startup, memory, and size improvements are consistent across every scenario measured, so PGO is adopted in `script/build-native.sh`. PGO (`--pgo-instrument`/`--pgo`) is available in Oracle GraalVM and is not available in GraalVM Community Edition, so `script/build-native.sh` checks `native-image --help` for `--pgo-instrument` and requires Oracle GraalVM 25.0.1. CI and release native jobs therefore use Oracle GraalVM 25.0.1: `container-registry.oracle.com/graalvm/native-image:25.0.1` in containers and `distribution: 'graalvm'` in `graalvm/setup-graalvm`. CI impact: each native job compiles twice (instrumented and optimized) and runs the 42 profile cases, roughly doubling clean native build time.

## Feed behavior notes

Buran's public feed data structure and `buran.core` signatures are unchanged, with these behavior and migration notes:

- Atom 1.0 `:info :link` keeps the legacy semantics: it is the first `rel="alternate"` link (or a link with omitted/blank `rel`), not the first `rel="self"` link. `:info :links` still contains all links.
- Each parsed document is limited to 100 distinct namespace prefix/URI declarations by default. Repeated declarations of the same prefix/URI pair count once, and the count resets for every parse. To raise or disable this limit (a negative value disables it), add a `rome.properties` file to the classpath with `xml.namespaces.max=<n>`; when multiple `rome.properties` resources are present, the last one wins. A non-integer value throws `IllegalStateException` with the message `Invalid value '<value>' for xml.namespaces.max in rome.properties, an integer is required`.
- Buran parses compact numeric timezone offsets (for example `+0230`), falls back to the US locale when parsing RFC 822 dates with English names under a non-US `:locale`, and decodes Atom 0.3 `mode="base64"` content containing line breaks or indentation.
- Other parsing and generation behavior includes XML-healer DoS protection, isolated parser features for `:allow-doctypes` (including on Java 25), date parsing corrections, skipping empty RSS 0.92 categories, stylesheet processing instructions, and `length="0"` for zero-length RSS enclosures. `:style-sheet` is emitted when producing feeds.
- `consume-http` sends `User-Agent: buran` by default; entries in `:headers` are applied afterward, so a custom `User-Agent` or other header overrides the default.
- 0.3.0 removed ROME as a runtime dependency and replaced it with a native Clojure implementation on JDOM2. The `buran.data` ROME/Synd* interop functions (such as `feed->clj`, `clj->feed`, `enclosure->clj`, and `clj->enclosure`) were removed. The retained `buran.data` helpers are `foreign-markup->hiccup`, `foreign-markup->jdom2`, `legacy-atom-link`, and `rss-description`.
- The `{:message string :error Throwable}` error shape, error messages, and `:throw-exception` behavior are unchanged, but exception classes changed: ROME's `FeedException` and `ParsingFeedException` are no longer used. Failures now throw JDK exceptions (`IOException`, `IllegalArgumentException`, `IllegalStateException`) or Clojure `ExceptionInfo` created with `ex-info`; Buran-categorized exceptions carry `:type` `:buran/parse-error`, `:buran/generate-error`, or `:buran.data/invalid-hiccup`.
- The supported public API is `buran.core`, the `buran.cli` entrypoint, and the retained `buran.data` helpers listed above. Other namespaces are internal implementation details, not part of the supported API.

## Integration tests

Roundtrip tests use offline snapshots of real RSS/Atom feeds in `test/buran/fixtures`.

`lein test` and `lein test :all` both run the full suite, including integration tests; CI uses `lein test :all`. Run only the integration tests with `lein integration-test`.

## License

Copyright © 2018-2027 Aleksei Sotnikov

Distributed under the MIT License
