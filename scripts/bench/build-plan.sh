#!/usr/bin/env bash
# Measure `oxabl build --plan` on a generated workspace with a settled store:
# a plan with no change, and plans after an edit of the hot include
# `inc/hot/h0.i`, which thousands of units include.
#
# Usage: scripts/bench/build-plan.sh [--preset ci|medium|erp] [--oxabl PATH]
#                                    [--runs N] [--out DIR] [--only NAME[,NAME...]]
#
# Cases (NAME):
#   noop         a plan with no change
#   hot-comment  a plan after a comment line is added to inc/hot/h0.i: no
#                includer is analysed again (the token hash of the file is equal)
#   hot-token    a plan after a statement is added to inc/hot/h0.i: every
#                includer is analysed again
#
# The workers are the fake AVM (crates/oxabl_fake_avm), through a
# --config-overlay outside the workspace; the first build compiles every unit
# with it, so the plans decide over a store with a result for each unit. The
# workspace and the store are kept below --out for each binary (the hash of the
# executable is in the analysis identity, so two binaries never share a store).
# Wall times come from hyperfine; a missing hyperfine is taken from nixpkgs
# through `nix shell`. Compare two commits on an idle machine, or count
# instructions with `perf stat -e instructions:u` on the same commands.

set -euo pipefail

repo=$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)
preset=erp
oxabl=
runs=10
out=$repo/target/bench-build-plan
only=noop,hot-comment,hot-token

while [ $# -gt 0 ]; do
    case $1 in
        --preset) preset=$2; shift 2 ;;
        --oxabl) oxabl=$2; shift 2 ;;
        --runs) runs=$2; shift 2 ;;
        --out) out=$2; shift 2 ;;
        --only) only=$2; shift 2 ;;
        -h | --help) sed -n '2,24p' "$0" | sed 's/^# \{0,1\}//'; exit 0 ;;
        *) echo "build-plan.sh: unknown argument $1" >&2; exit 2 ;;
    esac
done

if ! command -v hyperfine >/dev/null; then
    if [ -n "${OXABL_BUILD_PLAN_NIX:-}" ] || ! command -v nix >/dev/null; then
        echo "build-plan.sh: hyperfine is missing (install it or put nix on PATH)" >&2
        exit 2
    fi
    export OXABL_BUILD_PLAN_NIX=1
    exec nix shell nixpkgs#hyperfine --command "$0" --preset "$preset" --oxabl "$oxabl" \
        --runs "$runs" --out "$out" --only "$only"
fi

mkdir -p "$out"
out=$(cd "$out" && pwd)
if [ -z "$oxabl" ]; then
    cargo build --release --manifest-path "$repo/Cargo.toml" -p oxabl --bin oxabl >&2
    oxabl=$repo/target/release/oxabl
fi
cargo build --release --manifest-path "$repo/Cargo.toml" -p oxabl_fake_avm >&2
cp "$repo/target/release/oxabl_fake_avm" "$out/fake_avm"
cp "$oxabl" "$out/oxabl"
oxabl=$out/oxabl

ws=$out/ws-$preset-$(sha256sum "$oxabl" | cut -c1-12)
if [ ! -d "$ws" ]; then
    "$repo/scripts/bench/gen-workspace" --preset "$preset" "$ws.tmp" >/dev/null
    mv "$ws.tmp" "$ws"
fi
cat > "$out/env.json" <<'EOF'
{"dlc_dir":"dlc","env":{"dlc":"/usr/dlc","dlc_version":"OpenEdge Release 12.8.9"},
 "databases":[{"ldb":"app","aliases":["dictdb"],
   "schema":[["db","_db-coll-name=ICU-UCA","_db-type=PROGRESS","_db-xl-name=UTF-8"]]}]}
EOF
cat > "$out/overlay.toml" <<EOF
[workspace.preprocessor]
proversion = "12.8"

[build]
output = "build/r"

[build.workers]
command = ["$out/fake_avm", "{program}", "--env", "$out/env.json"]
count = 8
EOF
mkdir -p "$ws/dlc"
plan=("$oxabl" build --root "$ws" --config-overlay "$out/overlay.toml" --plan)
# Settle the store: compile every unit once, and plan until nothing changes.
"$oxabl" build --root "$ws" --config-overlay "$out/overlay.toml" >/dev/null
"${plan[@]}" >/dev/null

hot=$ws/inc/hot/h0.i
cat > "$out/edit-comment.sh" <<EOF
#!/usr/bin/env bash
printf '/* edit %s */\n' "\$(date +%s%N)" >> "$hot"
EOF
cat > "$out/edit-token.sh" <<EOF
#!/usr/bin/env bash
printf 'h0-i = %s.\n' "\$(date +%N)" >> "$hot"
EOF
cases=(
    "noop|true"
    "hot-comment|bash $out/edit-comment.sh"
    "hot-token|bash $out/edit-token.sh"
)
for entry in "${cases[@]}"; do
    IFS='|' read -r name prepare <<< "$entry"
    case ",$only," in *",$name,"*) ;; *) continue ;; esac
    hyperfine -N --warmup 1 --runs "$runs" --prepare "$prepare" \
        --export-json "$out/$name.json" --command-name "$name" "${plan[*]}"
done
