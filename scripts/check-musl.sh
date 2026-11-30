#!/usr/bin/env bash
# Starts a binary from build-musl.sh in an ubuntu:22.04 container (glibc 2.35, the
# usual OpenEdge image) and checks that it is static. Fails when the binary does not
# start, when `oxabl build` or `oxabl self-update` is missing, or when it links a
# shared library.
set -euo pipefail

bin=${1:?usage: check-musl.sh <binary>}
bin=$(cd "$(dirname "$bin")" && pwd)/$(basename "$bin")

here=$(cd "$(dirname "$0")" && pwd)

# The image needs no package: a gate must not depend on a mirror.
docker run --rm -v "$bin:/oxabl:ro" -v "$here/elf-is-static.sh:/elf-is-static.sh:ro" ubuntu:22.04 bash -euc '
  /oxabl --version
  /oxabl build --help >/dev/null
  /oxabl self-update --help | grep -q -- --check
  # The release binary has the self-update feature: against a closed loopback
  # port the check is "not established" (3). Without the feature the command
  # exits 2. No network is used.
  code=0
  OXABL_UPDATE_API_URL=http://127.0.0.1:9 /oxabl self-update --check >/dev/null 2>&1 || code=$?
  [ "$code" -eq 3 ]
  # A static binary, PIE or not, has no PT_INTERP program header.
  /elf-is-static.sh /oxabl
  # The check must be able to fail: a dynamic binary of the image has one.
  dynamic=0
  /elf-is-static.sh /bin/ls 2>/dev/null || dynamic=$?
  [ "$dynamic" -eq 1 ]
  # A static-pie file makes ldd print "statically linked"; a plain static one
  # makes it exit with "not a dynamic executable".
  ldd /oxabl 2>&1 | grep -Eq "statically linked|not a dynamic executable"
'
