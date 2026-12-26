#!/usr/bin/env bash
# Build the standalone native CLI binary at target/native/buran.
# Requires Oracle GraalVM 25.0.1 (native-image with PGO support on PATH).
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$ROOT_DIR"

REQUIRED_GRAALVM="25.0.1"

if ! command -v native-image >/dev/null 2>&1; then
  echo "error: native-image not found in PATH (GraalVM ${REQUIRED_GRAALVM} is required)" >&2
  exit 1
fi

NATIVE_IMAGE_VERSION="$(native-image --version 2>&1 | head -n 1)"
if ! printf '%s\n' "$NATIVE_IMAGE_VERSION" | grep -Eq "(^|[^0-9.])${REQUIRED_GRAALVM//./\\.}([^0-9.]|$)"; then
  echo "error: GraalVM ${REQUIRED_GRAALVM} is required, found: ${NATIVE_IMAGE_VERSION}" >&2
  echo "Install GraalVM ${REQUIRED_GRAALVM} and put its bin directory first on PATH." >&2
  exit 1
fi

if ! native-image --help 2>&1 | grep -- '--pgo-instrument' >/dev/null; then
  echo "error: Oracle GraalVM with PGO support is required (--pgo-instrument/--pgo); PGO is not available in GraalVM Community Edition" >&2
  exit 1
fi

VERSION="$(sed -nE 's/^\(defproject[[:space:]]+buran[[:space:]]+"([^"]+)".*/\1/p' project.clj | head -n 1)"
if [[ -z "$VERSION" ]]; then
  echo "error: could not read version from project.clj" >&2
  exit 1
fi

echo "Building buran ${VERSION} with ${NATIVE_IMAGE_VERSION}"

lein with-profile +native compile
CP="$(lein with-profile +native classpath)"

mkdir -p target/native-build/classes target/native
printf '%s' "$VERSION" > target/native-build/classes/buran-version.txt

NATIVE_IMAGE_ARGS=(
  --no-fallback
  --initialize-at-build-time
  --enable-url-protocols=http,https
  -H:+AddAllCharsets
  -H:+ReportExceptionStackTraces
  -march=compatibility
)
if [[ "$(uname -s)" == "Darwin" ]]; then
  NATIVE_IMAGE_ARGS+=("-H:NativeLinkerOption=-mmacosx-version-min=14.0")
fi

WORK_DIR="$(mktemp -d "${TMPDIR:-/tmp}/buran-native-pgo.XXXXXX")"
cleanup() {
  rm -rf "$WORK_DIR"
}
trap cleanup EXIT

INSTRUMENTED_BIN="$WORK_DIR/buran-instrumented"
echo "Building instrumented native image for PGO profiling"
native-image \
  "${NATIVE_IMAGE_ARGS[@]}" \
  --pgo-instrument \
  -Dburan.version="$VERSION" \
  -cp "$CP" \
  buran.cli \
  -o "$INSTRUMENTED_BIN"

PGO_PROFILES=()
profile_run() {
  local run_dir="$WORK_DIR/profile-run-$(printf '%02d' $(( ${#PGO_PROFILES[@]} + 1 )))"
  mkdir -p "$run_dir"
  (cd "$run_dir" && "$INSTRUMENTED_BIN" "$@" >/dev/null)
  local profile_file="$run_dir/default.iprof"
  if [[ ! -s "$profile_file" ]]; then
    echo "error: instrumented binary did not write $profile_file for: $*" >&2
    exit 1
  fi
  PGO_PROFILES+=("$profile_file")
}

FIXTURE_DIR="$ROOT_DIR/test/buran/fixtures"
EDN_DIR="$WORK_DIR/fixture-edn"
mkdir -p "$EDN_DIR"
BURAN_FIXTURE_DIR="$FIXTURE_DIR" BURAN_EDN_DIR="$EDN_DIR" java -cp "$CP" clojure.main -e '
(require (quote [buran.core :as buran]) (quote [clojure.java.io :as io]))
(let [fixture-dir (io/file (System/getenv "BURAN_FIXTURE_DIR"))
      edn-dir (io/file (System/getenv "BURAN_EDN_DIR"))]
  (doseq [fixture (sort-by #(.getName %) (.listFiles fixture-dir))]
    (when (and (.isFile fixture) (.endsWith (.getName fixture) ".xml"))
      (let [name (.getName fixture)
            base (.substring name 0 (- (count name) 4))]
        (spit (io/file edn-dir (str base ".edn"))
              (str (pr-str (buran/consume {:from fixture})) "\n")
              :encoding "UTF-8")))))
'

profile_run --version
profile_run --help
for fixture in "$FIXTURE_DIR"/*.xml; do
  profile_run consume "$fixture"
  profile_run consume "$fixture" --full
done
for name in hn-rss nasa rdf-slashdot stackoverflow; do
  fixture="$FIXTURE_DIR/$name.xml"
  for type in rss_2.0 atom_1.0; do
    profile_run convert "$fixture" --type "$type"
    profile_run convert "$fixture" --type "$type" --compact
  done
done
for edn in "$EDN_DIR"/*.edn; do
  profile_run produce "$edn"
done

if [[ "${#PGO_PROFILES[@]}" -ne 42 ]]; then
  echo "error: expected 42 PGO profile runs, got ${#PGO_PROFILES[@]}" >&2
  exit 1
fi

PGO_LIST="$(IFS=,; echo "${PGO_PROFILES[*]}")"
echo "Building profile-guided native image (${#PGO_PROFILES[@]} profiles)"
native-image \
  "${NATIVE_IMAGE_ARGS[@]}" \
  --pgo="$PGO_LIST" \
  -Dburan.version="$VERSION" \
  -cp "$CP" \
  buran.cli \
  -o target/native/buran

echo "Native binary: target/native/buran"
BUILT_VERSION="$(cd /tmp && "$ROOT_DIR/target/native/buran" --version)"
echo "$BUILT_VERSION"
if [[ "$BUILT_VERSION" != "buran $VERSION" ]]; then
  echo "error: expected 'buran $VERSION' from target/native/buran --version, got: $BUILT_VERSION" >&2
  exit 1
fi
