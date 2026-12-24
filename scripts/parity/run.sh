#!/usr/bin/env bash
# Run every scenario in scripts/parity/scenarios on a copy of the synthetic
# corpus and compare oxabl's plan with the scenario's expected.txt.
#
#   OXABL=target/debug/oxabl scripts/parity/run.sh [scenario...]
#
# `OXABL_PARITY_CORPUS` names another corpus directory (a test of this script
# uses it).
#
# A scenario directory holds `edit.sh` (run in the corpus copy after a first
# build) and `expected.txt` (the paths another tool rebuilds for that edit).
# An optional `reasons.txt` has lines `<path> <reason kind>`: the plan must give
# that unit a reason of that kind, so a scenario cannot pass on a reason that
# the edit did not cause (`failed` from the baseline, for example).
# The first build needs a worker: the corpus sets none, so give one with
# `OXABL_BUILD_OVERLAY=<file>` (an overlay with `[build].output` and
# `[build.workers]`). A plan lists a unit that no build compiled as `new`, so a
# plan after a plan is not a baseline. The baseline must leave only the unit
# that fails on purpose in the plan, as `failed`.
# Exit 1 when any scenario misses a path or a reason; 2 on a usage error.
set -euo pipefail

here=$(cd "$(dirname "$0")" && pwd)
oxabl=${OXABL:-oxabl}
parity=$here/../plan-parity.sh

if [ "$#" -gt 0 ]; then
    scenarios=("$@")
else
    scenarios=()
    for dir in "$here"/scenarios/*/; do
        scenarios+=("$(basename "$dir")")
    done
fi

work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
failed=0

for name in "${scenarios[@]}"; do
    dir=$here/scenarios/$name
    [ -f "$dir/edit.sh" ] && [ -f "$dir/expected.txt" ] || { echo "run.sh: no scenario $name" >&2; exit 2; }
    root=$work/$name
    cp -r "${OXABL_PARITY_CORPUS:-$here/corpus}" "$root"
    # Exit 1 is a unit that failed to compile: the corpus has one on purpose,
    # a unit that includes a file that the `include-appears` scenario adds.
    (cd "$root" && { "$oxabl" build --root "$root" >/dev/null || [ "$?" -eq 1 ]; })
    (cd "$root" && "$oxabl" build --plan --json --root "$root" >"$work/$name.baseline.json")
    baseline=$(jq -r '[.units[] | select(.action == "rebuild") | "\(.path) \(.reasons[0].kind)"] | join(",")' "$work/$name.baseline.json")
    if [ "$baseline" != "src/late-user.p failed" ]; then
        echo "run.sh: $name: the baseline build left: ${baseline:-nothing}; expected only src/late-user.p failed" >&2
        exit 2
    fi
    (cd "$root" && bash "$dir/edit.sh")
    (cd "$root" && "$oxabl" build --plan --json --root "$root" >"$work/$name.json")
    echo "== $name"
    bash "$parity" "$work/$name.json" "$dir/expected.txt" || failed=1
    if [ -f "$dir/reasons.txt" ]; then
        while read -r path kind; do
            [ -n "$path" ] || continue
            if jq -e --arg p "$path" --arg k "$kind" \
                '.units[] | select(.path == $p) | .reasons | any(.kind == $k)' "$work/$name.json" >/dev/null; then
                echo "reason ok: $path $kind"
            else
                echo "reason missed: $path $kind"
                failed=1
            fi
        done <"$dir/reasons.txt"
    fi
done

exit "$failed"
