#!/usr/bin/env bash
# Builds the static oxabl binary with the remote cache and self-update, for
# x86_64-unknown-linux-musl, in a rust:alpine container. It writes
# oxabl-x86_64-unknown-linux-musl and its .sha256 file into <out dir>. The binary
# does not need glibc, so it starts in any Linux image.
#
# OXABL_MUSL_CACHE names a directory for the cargo registry and the target
# directory between runs. It defaults to <out dir>/.cache.
#
# OXABL_PROFILE names the cargo profile. It defaults to dist, the profile of a
# release (fat LTO); the CI check of a pull request builds with release, which
# links in a fraction of the time.
#
# OXABL_PGO=1 builds the profile-guided binary (docs/performance.md,
# "Profile-guided build"): `xtask build-pgo` runs in the same container, with the
# llvm-profdata of its compiler, and also writes the merged profile to
# <out dir>/<name>.profdata. It always builds with the dist profile.
#
# OXABL_PGO_PROFDATA names the .profdata file of a release: with OXABL_PGO=1 the
# build uses it and trains nothing, and so gives the bytes of that release.
set -euo pipefail

root=$(cd "$(dirname "$0")/.." && pwd)
out=${1:?usage: build-musl.sh <out dir>}
mkdir -p "$out"
out=$(cd "$out" && pwd)
cache=${OXABL_MUSL_CACHE:-$out/.cache}
mkdir -p "$cache/registry" "$cache/target"
name=oxabl-x86_64-unknown-linux-musl
profile=${OXABL_PROFILE:-dist}
pgo=${OXABL_PGO:-0}
if [ "$pgo" = 1 ] && [ "$profile" != dist ]; then
  echo "OXABL_PGO builds with the dist profile only, not $profile" >&2
  exit 2
fi
given=${OXABL_PGO_PROFDATA:-}
profile_mount=()
if [ -n "$given" ]; then
  if [ "$pgo" != 1 ] || [ ! -f "$given" ]; then
    echo "OXABL_PGO_PROFDATA needs OXABL_PGO=1 and an existing file: $given" >&2
    exit 2
  fi
  profile_mount=(-v "$(cd "$(dirname "$given")" && pwd)/$(basename "$given"):/given.profdata:ro")
fi

# musl-dev, perl, make and cmake build jemalloc and the crypto crates. The
# container user is root, so the script gives the files back at the end.
docker run --rm \
  -v "$root:/src:ro" \
  -v "$cache/registry:/usr/local/cargo/registry" \
  -v "$cache/target:/target" \
  -v "$out:/out" \
  "${profile_mount[@]}" \
  -e CARGO_TARGET_DIR=/target \
  -e CARGO_BUILD_JOBS="${CARGO_BUILD_JOBS:-8}" \
  -e CARGO_TERM_COLOR=always \
  -e "OWNER=$(id -u):$(id -g)" \
  -e "NAME=$name" \
  -e "PROFILE=$profile" \
  -e "PGO=$pgo" \
  -e "GIVEN=${given:+1}" \
  -w /src \
  rust:1.100.1-alpine \
  sh -euc '
    apk add --no-cache musl-dev perl make cmake
    if [ "$PGO" = 1 ]; then
      # python3 drives the training session; llvm-tools has the llvm-profdata of this rustc.
      apk add --no-cache python3
      rustup component add llvm-tools
      # Unquoted, so that an unset GIVEN gives no argument.
      cargo run --locked -p xtask -- build-pgo --out /target/pgo \
        ${GIVEN:+--use-profile /given.profdata}
      cp /target/pgo/oxabl-pgo "/out/$NAME"
      cp /target/pgo/merged.profdata "/out/$NAME.profdata"
    else
      cargo build --profile "$PROFILE" --locked -p oxabl --features remote-cache,self-update
      cp "/target/$PROFILE/oxabl" "/out/$NAME"
    fi
    chown -R "$OWNER" /out /target /usr/local/cargo/registry
  '

(cd "$out" && sha256sum "$name" >"$name.sha256")
"$out/$name" --version
