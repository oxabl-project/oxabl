#!/usr/bin/env bash
#
# Build the VSIXs of one extension release: the universal VSIX
# (oxabl-vscode-<version>-universal.vsix) and the three platform VSIXs
# (oxabl-vscode-<version>-<target>.vsix for linux-x64, alpine-x64, win32-x64)
# that carry the oxabl binary.
# The release workflow calls this from the checkout of the extension's tag.
#
#   bash clients/vscode/scripts/release-vsix.sh <out-dir>
#
# The binary is the one that the crate release oxabl-v<V> published, where <V>
# is the version in crates/oxabl/Cargo.toml of this checkout. The script asks
# GitHub for that release by its tag, never for the newest one. It downloads
#   oxabl-x86_64-unknown-linux-musl          (linux-x64 and alpine-x64)
#   oxabl-x86_64-pc-windows-msvc.zip         (win32-x64)
# with their .sha256 files, and stops unless each digest matches and each
# .sha256 names its own asset. The binary is never built here.
#
# The release must also have oxabl.schema.json, and the tomlValidation entry of
# package.json must name that asset of that release.
#
# The script stops, and leaves nothing in <out-dir>, when the release is
# missing, a draft or a pre-release, when an asset is missing, when package.json
# names another schema, or when a checksum differs. Each message names the asset.
#
# GH_TOKEN, when set, is sent to the GitHub API (not to the asset downloads).
# OXABL_UPDATE_API_URL replaces the GitHub API for a test, as in
# scripts/install.sh; it is used only for a loopback host.
# OXABL_VSIX_PACKAGER replaces the command that packages one VSIX (default:
# bash package-vsix.sh in this directory); a test uses it to record the calls.

set -euo pipefail

REPO=oxabl-project/oxabl
TAG_PREFIX=oxabl-v
API=https://api.github.com
LINUX_ASSET=oxabl-x86_64-unknown-linux-musl
WINDOWS_ASSET=oxabl-x86_64-pc-windows-msvc.zip
SCHEMA_ASSET=oxabl.schema.json

die() {
  printf 'error: %s\n' "$*" >&2
  exit 1
}

[[ $# -eq 1 ]] || {
  echo "usage: $0 <out-dir>" >&2
  exit 2
}
OUT_ARG="$1"

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
CRATE_TOML="$SCRIPT_DIR/../../../crates/oxabl/Cargo.toml"
[[ -f "$CRATE_TOML" ]] || die "$CRATE_TOML does not exist: run this script from the repository checkout"
command -v curl >/dev/null 2>&1 || die "curl is needed"
command -v sha256sum >/dev/null 2>&1 || die "sha256sum is needed"

# Loopback hosts only, for tests.
loopback() {
  case "$1" in
    http://127.0.0.1 | http://127.0.0.1[:/]* | http://localhost | http://localhost[:/]* | http://\[::1\] | http://\[::1\][:/]*) return 0 ;;
    https://127.0.0.1 | https://127.0.0.1[:/]* | https://localhost | https://localhost[:/]* | https://\[::1\] | https://\[::1\][:/]*) return 0 ;;
  esac
  return 1
}
if [[ -n "${OXABL_UPDATE_API_URL:-}" ]]; then
  if loopback "$OXABL_UPDATE_API_URL"; then
    API="${OXABL_UPDATE_API_URL%/}"
  else
    echo "warning: OXABL_UPDATE_API_URL is not a loopback URL; ignored" >&2
  fi
fi

# The version of the oxabl crate: the first `version` key of [package], which
# must be a plain X.Y.Z string.
line="$(awk '
  /^\[/ { in_package = ($0 == "[package]"); next }
  in_package && /^version[ \t]*=/ { print; exit }
' "$CRATE_TOML")"
if [[ ! "$line" =~ ^version\ =\ \"([0-9]+\.[0-9]+\.[0-9]+)\"$ ]]; then
  die "cannot read a plain X.Y.Z version from [package] of $CRATE_TOML (found: ${line:-none})"
fi
VERSION="${BASH_REMATCH[1]}"
TAG="$TAG_PREFIX$VERSION"

SCHEMA_URL="https://github.com/$REPO/releases/download/$TAG/$SCHEMA_ASSET"
grep -qF "\"url\": \"$SCHEMA_URL\"" "$SCRIPT_DIR/../package.json" ||
  die "package.json has no tomlValidation url $SCHEMA_URL"

mkdir -p "$OUT_ARG"
OUT_DIR="$(cd "$OUT_ARG" && pwd)"
WORK="$(mktemp -d "$OUT_DIR/.release-vsix.XXXXXX")" || die "cannot make a temporary directory in $OUT_DIR"
cleanup() {
  rm -rf "$WORK"
}
trap cleanup EXIT
mkdir "$WORK/dl" "$WORK/out"

# fetch URL FILE [auth]: https, or http to a loopback host. Only a call with
# `auth` sends the token.
fetch() {
  case "$1" in
    https://*) ;;
    *) loopback "$1" || die "refusing $1: not https" ;;
  esac
  local auth=()
  if [[ "${3:-}" == auth && -n "${GH_TOKEN:-}" ]]; then
    auth=(-H "Authorization: Bearer $GH_TOKEN")
  fi
  curl -fsSL --retry 3 --proto '=http,https' --proto-redir '=https' --connect-timeout 15 --max-time 600 \
    ${auth[@]+"${auth[@]}"} -o "$2" "$1"
}

# The release is asked for by its tag. It must be final.
release="$WORK/release.json"
fetch "$API/repos/$REPO/releases/tags/$TAG" "$release" auth ||
  die "cannot read the release $TAG of $REPO"
grep -Eq '"draft": *false' "$release" || die "the release $TAG is not marked as a final release (draft)"
grep -Eq '"prerelease": *false' "$release" || die "the release $TAG is not marked as a final release (pre-release)"
if grep -Eq '"(draft|prerelease)": *true' "$release"; then
  die "the release $TAG is a draft or a pre-release"
fi

asset_url() {
  grep -o "\"browser_download_url\": *\"[^\"]*/$1\"" "$release" | head -n 1 | sed 's/^[^:]*: *"//; s/"$//' || true
}

# download NAME: the asset and its .sha256 into dl/, checked against each other.
download() {
  local name="$1" url sum_url expected listed actual
  url="$(asset_url "$name")"
  sum_url="$(asset_url "$name.sha256")"
  [[ -n "$url" ]] || die "the release $TAG has no asset $name"
  [[ -n "$sum_url" ]] || die "the release $TAG has no asset $name.sha256"
  fetch "$sum_url" "$WORK/dl/$name.sha256" || die "cannot download $name.sha256"
  fetch "$url" "$WORK/dl/$name" || die "cannot download $name"
  read -r expected listed _ <"$WORK/dl/$name.sha256" || true
  [[ "$expected" =~ ^[0-9a-fA-F]{64}$ ]] || die "$name.sha256 holds no SHA-256 digest"
  listed="${listed#\*}"
  [[ "$listed" == "$name" ]] || die "$name.sha256 is for \"${listed:-no name}\", not $name"
  actual="$(sha256sum "$WORK/dl/$name" | cut -d' ' -f1)"
  [[ "$(tr 'A-F' 'a-f' <<<"$expected")" == "$actual" ]] ||
    die "the SHA-256 of $name is $actual, not $expected"
  echo "==> verified $name"
}

[[ -n "$(asset_url "$SCHEMA_ASSET")" ]] || die "the release $TAG has no asset $SCHEMA_ASSET"
download "$LINUX_ASSET"
download "$WINDOWS_ASSET"

if [[ -n "${OXABL_VSIX_PACKAGER:-}" ]]; then
  read -r -a packager <<<"$OXABL_VSIX_PACKAGER"
else
  packager=(bash "$SCRIPT_DIR/package-vsix.sh")
fi

for target in linux-x64 alpine-x64; do
  "${packager[@]}" "$WORK/out" --target "$target" \
    --binary "$WORK/dl/$LINUX_ASSET" --sha256 "$WORK/dl/$LINUX_ASSET.sha256" \
    --expect-version "$VERSION"
done
# The Windows binary does not run here: its proof is the checksum of the zip.
"${packager[@]}" "$WORK/out" --target win32-x64 \
  --binary "$WORK/dl/$WINDOWS_ASSET" --sha256 "$WORK/dl/$WINDOWS_ASSET.sha256"
"${packager[@]}" "$WORK/out"

# Exactly four VSIXs of one version, one for each target and the universal one,
# each with its checksum, or nothing reaches <out-dir>. The universal VSIX is
# oxabl-vscode-<version>-universal.vsix: a VSIX named oxabl-vscode-<version>.vsix
# is refused, because extension 0.16.0 and older install a release asset of
# that name.
shopt -s nullglob
vsix=("$WORK"/out/*.vsix)
sums=("$WORK"/out/*.vsix.sha256)
[[ ${#vsix[@]} -eq 4 && ${#sums[@]} -eq 4 ]] ||
  die "expected 4 VSIXs with a checksum each, found ${#vsix[@]} and ${#sums[@]}"
ext_version=""
for file in "${vsix[@]}"; do
  name="$(basename "$file")"
  [[ "$name" =~ ^oxabl-vscode-([0-9]+\.[0-9]+\.[0-9]+)-(linux-x64|alpine-x64|win32-x64|universal)\.vsix$ ]] ||
    die "$name is not oxabl-vscode-<version>-<linux-x64|alpine-x64|win32-x64|universal>.vsix"
  [[ -z "$ext_version" || "$ext_version" == "${BASH_REMATCH[1]}" ]] ||
    die "the VSIXs name two versions: $ext_version and ${BASH_REMATCH[1]}"
  ext_version="${BASH_REMATCH[1]}"
done
for suffix in linux-x64 alpine-x64 win32-x64 universal; do
  [[ -f "$WORK/out/oxabl-vscode-$ext_version-$suffix.vsix" ]] || die "no VSIX for $suffix"
done
for file in "${vsix[@]}"; do
  [[ -f "$file.sha256" ]] || die "no checksum for $(basename "$file")"
done
mv "${vsix[@]}" "${sums[@]}" "$OUT_DIR/"
for file in "${vsix[@]}"; do
  echo "==> $OUT_DIR/$(basename "$file")"
done
