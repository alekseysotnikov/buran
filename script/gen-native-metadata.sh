#!/usr/bin/env bash
# Regenerate resources/META-INF/native-image/buran/buran/reachability-metadata.json
# by running the full CLI corpus under -agentlib:native-image-agent.
# Requires GraalVM 25.0.1 (agent + native-image on PATH).
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$ROOT_DIR"

REQUIRED_GRAALVM="25.0.1"
METADATA_DIR="resources/META-INF/native-image/buran/buran"

if ! command -v native-image >/dev/null 2>&1; then
  echo "error: native-image not found in PATH (GraalVM ${REQUIRED_GRAALVM} is required)" >&2
  exit 1
fi

NATIVE_IMAGE_VERSION="$(native-image --version 2>&1 | head -n 1)"
if ! printf '%s\n' "$NATIVE_IMAGE_VERSION" | grep -Eq "(^|[^0-9.])${REQUIRED_GRAALVM//./\\.}([^0-9.]|$)"; then
  echo "error: GraalVM ${REQUIRED_GRAALVM} is required, found: ${NATIVE_IMAGE_VERSION}" >&2
  exit 1
fi

rm -rf "$METADATA_DIR"
mkdir -p "$METADATA_DIR"

VERSION="$(sed -nE 's/^\(defproject[[:space:]]+buran[[:space:]]+"([^"]+)".*/\1/p' project.clj | head -n 1)"
if [[ -z "$VERSION" ]]; then
  echo "error: could not read version from project.clj" >&2
  exit 1
fi

lein with-profile +native compile
CP="$(lein with-profile +native classpath)"
mkdir -p target/native-build/classes
printf '%s' "$VERSION" > target/native-build/classes/buran-version.txt

java -cp "$CP" clojure.main script/native_corpus.clj \
  --repo-root "$ROOT_DIR" \
  --classpath "$CP" \
  --metadata-dir "$METADATA_DIR"

echo "Wrote $METADATA_DIR/reachability-metadata.json"
