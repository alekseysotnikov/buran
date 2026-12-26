#!/usr/bin/env bash
# Build an unoptimized native dev binary at target/native/buran-quick.
# Dev-only quick iteration path; release builds stay in script/build-native.sh.
# Requires Oracle GraalVM 25.0.1.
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

VERSION="$(sed -nE 's/^\(defproject[[:space:]]+buran[[:space:]]+"([^"]+)".*/\1/p' project.clj | head -n 1)"
if [[ -z "$VERSION" ]]; then
  echo "error: could not read version from project.clj" >&2
  exit 1
fi

echo "Building quick dev buran ${VERSION} with ${NATIVE_IMAGE_VERSION}"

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
  -Ob
)
if [[ "$(uname -s)" == "Darwin" ]]; then
  NATIVE_IMAGE_ARGS+=("-H:NativeLinkerOption=-mmacosx-version-min=14.0")
fi

native-image \
  "${NATIVE_IMAGE_ARGS[@]}" \
  -Dburan.version="$VERSION" \
  -cp "$CP" \
  buran.cli \
  -o target/native/buran-quick

echo "Native quick dev binary: target/native/buran-quick"
BUILT_VERSION="$(cd /tmp && "$ROOT_DIR/target/native/buran-quick" --version)"
echo "$BUILT_VERSION"
if [[ "$BUILT_VERSION" != "buran $VERSION" ]]; then
  echo "error: expected 'buran $VERSION' from target/native/buran-quick --version, got: $BUILT_VERSION" >&2
  exit 1
fi
