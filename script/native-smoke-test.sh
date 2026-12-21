#!/usr/bin/env bash
# Compare the native binary against the JVM CLI over the shared corpus:
# fixtures x feed types x commands, stdin/stdout/file, HTTP via a local server,
# and error paths. Requires target/native/buran (run script/build-native.sh).
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$ROOT_DIR"

NATIVE_BIN="${BURAN_NATIVE_BIN:-$ROOT_DIR/target/native/buran}"

if [[ ! -x "$NATIVE_BIN" ]]; then
  echo "error: native binary not found at $NATIVE_BIN (run script/build-native.sh first)" >&2
  exit 1
fi

lein with-profile +native compile
CP="$(lein with-profile +native classpath)"

java -cp "$CP" clojure.main script/native_corpus.clj \
  --repo-root "$ROOT_DIR" \
  --classpath "$CP" \
  --native-bin "$NATIVE_BIN"
