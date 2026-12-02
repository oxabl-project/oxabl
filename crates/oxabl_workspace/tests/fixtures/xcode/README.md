# XCODE test fixtures

Synthetic ABL sources in `src/`, encrypted with `$DLC/bin/xcode` on OpenEdge 12.8. The file `plain.i` is not encrypted: it stays plain text.

The commands: `xcode -d enc-default src/*` (default key) and `xcode -k <key> -d <dir> src/*` for keys `alpha`, `k2-longer-key-123` and `Z`.
