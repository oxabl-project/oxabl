#!/usr/bin/env bash
#
# Package the extension as a VSIX and write its SHA-256. CI and the release
# workflow both call this, so a release ships what CI built.
#
#   bash clients/vscode/scripts/package-vsix.sh <out-dir>
#   bash clients/vscode/scripts/package-vsix.sh <out-dir> \
#     --target <linux-x64|alpine-x64|win32-x64> --binary <file> \
#     [--sha256 <file>] [--expect-version <X.Y.Z>]
#
# With no option it writes the universal VSIX, which has no binary:
#   <out-dir>/oxabl-vscode-<version>.vsix
# With --target it writes a platform-specific VSIX that carries the binary as
# server/oxabl (linux-x64, alpine-x64) or server/oxabl.exe (win32-x64), and the
# target name in server/target (the extension reads it to keep the target on an
# update):
#   <out-dir>/oxabl-vscode-<version>-<target>.vsix
# --binary is the binary itself, or for win32-x64 also the release zip
# (oxabl-x86_64-pc-windows-msvc.zip), from which oxabl.exe is taken.
# --sha256 is a sha256sum file for --binary; the script stops when the digest
# or the file name in it differs.
# --expect-version is for linux-x64 and alpine-x64. The script runs the staged
# server/oxabl with --version and stops unless it prints exactly
# "oxabl <X.Y.Z>". It runs before the extension is built. The win32-x64 binary
# cannot run on this host, so --expect-version is refused for it: the proof
# there is --sha256, the checksum of the released zip, which the script checks
# before it takes oxabl.exe out of the zip. The same goes for a universal VSIX,
# which has no binary.
#
# Each VSIX gets <vsix>.sha256 (sha256sum format). The committed
# schemas/oxabl.schema.json is packaged as is: CI's schema-drift job keeps it
# current. The script fails when the VSIX misses a file the extension loads,
# or carries one it must not ship. The staged server/ directory is removed on
# every exit, so the working tree is never left dirty.

set -euo pipefail

usage() {
  echo "usage: $0 <out-dir> [--target <linux-x64|alpine-x64|win32-x64> --binary <file> [--sha256 <file>] [--expect-version <X.Y.Z>]]" >&2
  exit 2
}

[[ $# -ge 1 ]] || usage
OUT_ARG="$1"
shift

TARGET=""
BINARY=""
SHA_FILE=""
EXPECT_VERSION=""
while [[ $# -gt 0 ]]; do
  [[ $# -ge 2 ]] || usage
  case "$1" in
    --target) TARGET="$2" ;;
    --binary) BINARY="$2" ;;
    --sha256) SHA_FILE="$2" ;;
    --expect-version) EXPECT_VERSION="$2" ;;
    *) usage ;;
  esac
  shift 2
done

SERVER_NAME=""
case "$TARGET" in
  "") ;;
  linux-x64 | alpine-x64) SERVER_NAME="oxabl" ;;
  win32-x64) SERVER_NAME="oxabl.exe" ;;
  *) echo "unknown --target $TARGET (linux-x64, alpine-x64 or win32-x64)" >&2; exit 2 ;;
esac
if [[ -z "$TARGET" && ( -n "$BINARY" || -n "$SHA_FILE" || -n "$EXPECT_VERSION" ) ]]; then
  echo "--binary, --sha256 and --expect-version need --target" >&2
  exit 2
fi
if [[ "$TARGET" == "win32-x64" && -n "$EXPECT_VERSION" ]]; then
  echo "--expect-version cannot be checked for win32-x64: the binary does not run on this host; use --sha256 of the release zip" >&2
  exit 2
fi
if [[ -n "$EXPECT_VERSION" && ! "$EXPECT_VERSION" =~ ^[0-9]+\.[0-9]+\.[0-9]+$ ]]; then
  echo "--expect-version must look like 5.2.0, not $EXPECT_VERSION" >&2
  exit 2
fi
if [[ -n "$TARGET" && -z "$BINARY" ]]; then
  echo "--target needs --binary" >&2
  exit 2
fi
if [[ -n "$BINARY" && ! -f "$BINARY" ]]; then
  echo "!! --binary $BINARY is not a file" >&2
  exit 1
fi
if [[ -n "$SHA_FILE" && ! -f "$SHA_FILE" ]]; then
  echo "!! --sha256 $SHA_FILE is not a file" >&2
  exit 1
fi

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
EXT_DIR="$(dirname "$SCRIPT_DIR")"
mkdir -p "$OUT_ARG"
OUT_DIR="$(cd "$OUT_ARG" && pwd)"
if [[ -n "$BINARY" ]]; then
  BINARY="$(cd "$(dirname "$BINARY")" && pwd)/$(basename "$BINARY")"
fi
if [[ -n "$SHA_FILE" ]]; then
  SHA_FILE="$(cd "$(dirname "$SHA_FILE")" && pwd)/$(basename "$SHA_FILE")"
fi

cd "$EXT_DIR"

# The digest of a file, read with the tool the machine has.
digest_of() {
  if command -v sha256sum >/dev/null 2>&1; then
    sha256sum "$1" | cut -d' ' -f1
  else
    shasum -a 256 "$1" | cut -d' ' -f1
  fi
}

# Check --binary against --sha256 before anything is built or staged.
if [[ -n "$SHA_FILE" ]]; then
  read -r expected listed_name _ <"$SHA_FILE" || true
  if [[ ! "$expected" =~ ^[0-9a-fA-F]{64}$ ]]; then
    echo "!! $SHA_FILE is not a sha256sum file" >&2
    exit 1
  fi
  listed_name="${listed_name#\*}"
  if [[ -n "$listed_name" && "$listed_name" != "$(basename "$BINARY")" ]]; then
    echo "!! $SHA_FILE is for $listed_name, not $(basename "$BINARY")" >&2
    exit 1
  fi
  actual="$(digest_of "$BINARY")"
  if [[ "$(tr 'A-F' 'a-f' <<<"$expected")" != "$actual" ]]; then
    echo "!! SHA-256 of $BINARY is $actual, not $expected" >&2
    exit 1
  fi
  echo "==> verified $(basename "$BINARY")"
fi

if [[ -e server ]]; then
  echo "!! $EXT_DIR/server exists; remove it first (the script stages the binary there)" >&2
  exit 1
fi
cleanup() {
  rm -rf "$EXT_DIR/server"
}
trap cleanup EXIT

# Stage the binary and check it before the (slow) build, so a wrong binary
# stops the script at once.
if [[ -n "$TARGET" ]]; then
  mkdir -p server
  if [[ "$BINARY" == *.zip && "$SERVER_NAME" == "oxabl.exe" ]]; then
    node "$SCRIPT_DIR/zip-entries.mjs" "$BINARY" --cat oxabl.exe >"server/$SERVER_NAME"
  else
    cp "$BINARY" "server/$SERVER_NAME"
  fi
  if [[ ! -s "server/$SERVER_NAME" ]]; then
    echo "!! the staged server/$SERVER_NAME is empty" >&2
    exit 1
  fi
  if [[ "$SERVER_NAME" == "oxabl" ]]; then
    chmod +x "server/$SERVER_NAME"
  fi
  # The install records its own target, so an update keeps it (`targetRuleFor`).
  printf '%s\n' "$TARGET" >server/target
fi

# The staged binary must run and name exactly the version that was meant.
if [[ -n "$EXPECT_VERSION" ]]; then
  limit=()
  if command -v timeout >/dev/null 2>&1; then
    limit=(timeout 15)
  fi
  said="$(${limit[@]+"${limit[@]}"} "server/$SERVER_NAME" --version 2>/dev/null)" || {
    echo "!! the staged server/$SERVER_NAME failed on --version" >&2
    exit 1
  }
  if [[ "$said" != "oxabl $EXPECT_VERSION" ]]; then
    echo "!! the staged server/$SERVER_NAME says \"$said\", not \"oxabl $EXPECT_VERSION\"" >&2
    exit 1
  fi
  echo "==> server/$SERVER_NAME is oxabl $EXPECT_VERSION"
fi

pnpm install --frozen-lockfile
pnpm run build

# VS Code's proxy support intercepts the modules `http` and `https` by those
# names; a `node:` import of them bypasses the proxy in some versions.
if grep -oE 'require\("node:https?"\)' out/extension.js >&2; then
  echo "!! out/extension.js imports node:http or node:https (listed above); import http and https" >&2
  exit 1
fi

version="$(node -p "require('./package.json').version")"
if [[ -n "$TARGET" ]]; then
  vsix="oxabl-vscode-$version-$TARGET.vsix"
  pnpm exec vsce package --no-dependencies --target "$TARGET" --out "$OUT_DIR/$vsix"
else
  vsix="oxabl-vscode-$version.vsix"
  pnpm exec vsce package --no-dependencies --out "$OUT_DIR/$vsix"
fi

# Node lists the entries, so the script needs no `unzip`.
entries="$(node "$SCRIPT_DIR/zip-entries.mjs" "$OUT_DIR/$vsix")"
missing=0
for required in \
  extension/package.json \
  extension/out/extension.js \
  extension/language-configuration.json \
  extension/syntaxes/abl.tmLanguage.json \
  extension/syntaxes/abl.markdown.tmLanguage.json \
  extension/snippets/abl.json \
  extension/schemas/oxabl.schema.json; do
  if ! grep -qxF "$required" <<<"$entries"; then
    echo "!! $vsix is missing $required" >&2
    missing=1
  fi
done
if grep -E '^extension/(src|test|node_modules|scripts|\.vscode-test|dist)/' <<<"$entries" >&2; then
  echo "!! $vsix ships development files (listed above)" >&2
  missing=1
fi
# Exactly the binary of the target and its marker are shipped, and nothing under server/ in the
# universal VSIX.
shipped_server="$(grep -E '^extension/server/' <<<"$entries" | sort || true)"
expected_server=""
if [[ -n "$SERVER_NAME" ]]; then
  expected_server="$(printf '%s\n' "extension/server/$SERVER_NAME" extension/server/target | sort)"
fi
if [[ "$shipped_server" != "$expected_server" ]]; then
  echo "!! $vsix has these entries under server/: ${shipped_server:-none}; expected: ${expected_server:-none}" >&2
  missing=1
fi
if [[ "$missing" -ne 0 ]]; then
  exit 1
fi

(cd "$OUT_DIR" && sha256sum "$vsix" >"$vsix.sha256")
echo "==> $OUT_DIR/$vsix"
