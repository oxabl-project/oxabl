#!/usr/bin/env python3
"""Compare two oxabl binaries (a dist build and a profile-guided one) on the command line.

Usage: scripts/bench/pgo-compare.py <base binary> <other binary> <work dir> [--runs N]

<work dir> holds the workspaces of `cargo xtask build-pgo` (target/pgo/work: `clean`, `findings`
and `build`) and a `big.p`. The script adds `strict`, a copy of `clean` with more rules on. Needs `perf` and `hyperfine` on PATH (`nix shell nixpkgs#perf
nixpkgs#hyperfine`). For each surface it prints the user-space instructions, IPC, branch misses and
cache misses of `perf stat` (mean of N runs) and the median wall time of `hyperfine` (2.0 or later), for both
binaries, and the ratio other/base: a ratio below 1 means that the other binary is faster. The
surfaces marked T are in the training list of `docs/performance.md`, "Profile-guided build"; the
others are not. perf_event_paranoid 2 gives user-space counts only, so the events are `:u`.
"""

import json
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
EVENTS = "instructions:u,cycles:u,branch-misses:u,cache-misses:u"

# name, trained, directory key, arguments
SURFACES = [
    ("check-j1", True, "clean", ["check", "-j", "1", "src"]),
    ("check-threads", True, "clean", ["check", "src"]),
    ("check-findings-j1", True, "findings", ["check", "-j", "1", "--include-findings", "src"]),
    ("check-findings-threads", True, "findings", ["check", "--include-findings", "src"]),
    ("check-file", True, "repo", ["check", "resources/lsp_bench.p", "-I", "resources"]),
    ("format-check-j1", True, "clean", ["format", "--check", "-j", "1", "src"]),
    ("format-check-threads", True, "clean", ["format", "--check", "src"]),
    ("format-check-file", True, "repo", ["format", "--check", "resources/lsp_bench.p"]),
    ("build-plan", True, "build", ["build", "--plan", "--probe", "--json", "--all"]),
    ("explain-file", False, "repo", ["explain", "resources/lsp_bench.p", "-I", "resources"]),
    ("conformance-big", False, "big", ["conformance", "-j", "1", "big.p"]),
    ("check-big", False, "big", ["check", "big.p"]),
    ("check-strict-j1", False, "strict", ["check", "-j", "1", "src"]),
    ("check-strict-threads", False, "strict", ["check", "src"]),
    ("check-df", False, "strict", ["check", "schema/app.df"]),
    ("format-check-df", False, "strict", ["format", "--check", "schema/app.df"]),
    ("doc-json", False, "clean", ["doc", "--json", "src"]),
    ("effects-index", False, "clean", ["effects", "--index-report", "src"]),
    ("effects-relations", False, "clean", ["effects", "--relations", "--json", "src"]),
    ("db-diff", False, "strict", ["db", "diff", "--format", "df", "empty.df", "schema/app.df"]),
]


def strict_workspace(work):
    """A copy of the clean workspace with the `strict` and `schema` rules on, and an empty .df."""
    place = work / "strict"
    if not place.is_dir():
        shutil.copytree(work / "clean", place)
        with (place / "oxabl.toml").open("a") as config:
            config.write('\n[workspace.lint]\nenable = ["strict", "schema"]\n')
        (place / "empty.df").write_text("")
    return place


def perf_stat(binary, directory, args, runs):
    """Mean of each counter over `runs` runs of one command."""
    with tempfile.NamedTemporaryFile("r") as out:
        subprocess.run(
            ["perf", "stat", "-r", str(runs), "-x", ",", "-o", out.name, "-e", EVENTS,
             str(binary), *args],
            cwd=directory, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL, check=False)
        counts = {}
        for line in Path(out.name).read_text().splitlines():
            fields = line.split(",")
            if len(fields) > 2 and fields[0].replace(".", "").isdigit():
                counts[fields[2].split(":")[0]] = float(fields[0])
    return counts


def wall(binaries, directory, args, runs):
    """Median wall time in seconds of each binary, run one after the other by hyperfine."""
    with tempfile.NamedTemporaryFile("r") as out:
        command = ["hyperfine", "-N", "-i", "--warmup", "2", "--runs", str(runs),
                   "--export-json", out.name]
        for binary in binaries:
            command.append(" ".join([str(binary), *args]))
        subprocess.run(command, cwd=directory, stdout=subprocess.DEVNULL,
                       stderr=subprocess.DEVNULL, check=False)
        results = json.loads(Path(out.name).read_text())["results"]
    return [r["summary"]["time_wall_clock"]["median"] for r in results]


def main():
    arguments = sys.argv[1:]
    runs = 15
    if "--runs" in arguments:
        at = arguments.index("--runs")
        runs = int(arguments[at + 1])
        del arguments[at : at + 2]
    base, other, work = (Path(a).resolve() for a in arguments[:3])
    places = {"clean": work / "clean", "findings": work / "findings", "build": work / "build",
              "repo": REPO, "big": work, "strict": strict_workspace(work)}
    for name, place in places.items():
        if not place.is_dir():
            sys.exit(f"pgo-compare: no {name} directory {place}")
    print(f"base  {base} {base.stat().st_size} bytes")
    print(f"other {other} {other.stat().st_size} bytes")
    print(f"{'surface':24} T {'instr base':>11} {'ratio':>6} {'IPC b':>6} {'IPC o':>6} "
          f"{'brmiss':>6} {'cmiss':>6} {'wall b ms':>9} {'wall o ms':>9} {'ratio':>6}")
    for name, trained, key, args in SURFACES:
        directory = places[key]
        b, o = (perf_stat(binary, directory, args, runs) for binary in (base, other))
        wall_b, wall_o = wall([base, other], directory, args, runs)

        def ratio(event):
            return o.get(event, 0) / b[event] if b.get(event) else float("nan")

        def ipc(c):
            return c["instructions"] / c["cycles"] if c.get("cycles") else float("nan")

        print(f"{name:24} {'y' if trained else 'n'} {b.get('instructions', 0):11.4g} "
              f"{ratio('instructions'):6.3f} {ipc(b):6.2f} {ipc(o):6.2f} "
              f"{ratio('branch-misses'):6.3f} {ratio('cache-misses'):6.3f} "
              f"{wall_b * 1000:9.1f} {wall_o * 1000:9.1f} {wall_o / wall_b:6.3f}", flush=True)


if __name__ == "__main__":
    main()
