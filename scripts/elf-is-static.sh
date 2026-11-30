#!/usr/bin/env bash
# Exits 0 when an ELF64 little-endian file has no PT_INTERP program header (no
# dynamic loader: it is static), 1 when it has one, 2 when it is not such an ELF.
# It needs only bash and od, so it runs in a bare image with no package download.
set -euo pipefail

file=${1:?usage: elf-is-static.sh <file>}
PT_INTERP=3

# field <offset> <size>: an unsigned little-endian integer of the file.
field() {
  od --endian=little -An -tu"$2" -j "$1" -N "$2" "$file" | tr -d ' '
}

# The ELF magic, then class 2 (64-bit) and data 1 (little endian).
header=$(od -An -tx1 -N 6 "$file" | tr -d ' \n')
[ "$header" = "7f454c460201" ] || { echo "$file is not a 64-bit little-endian ELF" >&2; exit 2; }

phoff=$(field 32 8)
phentsize=$(field 54 2)
phnum=$(field 56 2)
[ "$phnum" -gt 0 ] && [ "$phentsize" -ge 4 ] || { echo "$file has no program headers" >&2; exit 2; }

for ((i = 0; i < phnum; i++)); do
  if [ "$(field $((phoff + i * phentsize)) 4)" -eq "$PT_INTERP" ]; then
    echo "$file asks for a dynamic loader (PT_INTERP)" >&2
    exit 1
  fi
done
echo "$file has no PT_INTERP: static"
