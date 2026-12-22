#!/usr/bin/env python3
"""Compare the instructions of each benchmark between a base commit and this checkout.

Usage: scripts/bench/instructions.py [--base REF] [--limit PERCENT] [--jobs N] [PACKAGE...]

CodSpeed runs on master, so it shows a slower benchmark after the merge. This
script shows it before: it builds the benches of the packages twice with
`cargo codspeed build`, runs each one under callgrind, which is what CodSpeed's
simulation counts, and prints a row for each benchmark that changed by one
percent or more. It exits with 1 when a benchmark is slower than the base by
more than the limit (5 percent), or is gone.

The base is the merge base with REF (default `origin/master`). Its files go to
`target/bench-base/src`, so the checkout stays as it is. The outputs go to
`target/bench-base/<base|head>`. The counts of the base are kept in
`target/bench-base/base.json`, so a second run with the same base and packages
measures the checkout only.

Needs `cargo-codspeed` and `valgrind` on PATH. Standard library only.
"""

import argparse
import concurrent.futures
import json
import os
import re
import shutil
import subprocess
import sys
from pathlib import Path

PACKAGES = [
    "oxabl_lexer",
    "oxabl_preprocessor",
    "oxabl_parser",
    "oxabl_semantic",
    "oxabl_lint",
    "oxabl_formatter",
    "oxabl_pipeline",
    "oxabl_bench",
]
# One benchmark of a dump: its name and its instructions. The name of a base
# benchmark starts with the place of the base files, which is not part of it.
NAME = re.compile(r"^desc: Trigger: Client Request: (?!Metadata)(?:\S*?/)??(crates/.+)$", re.MULTILINE)
TOTAL = re.compile(r"^totals: (\d+)", re.MULTILINE)


def git(*arguments: str) -> str:
    return subprocess.run(["git", *arguments], check=True, capture_output=True, text=True).stdout.strip()


def unpack(commit: str, source: Path) -> None:
    """Put the files of `commit` in `source`, which keeps its target directory."""
    if source.is_dir():
        for entry in source.iterdir():
            if entry.name == "target":
                continue
            if entry.is_dir() and not entry.is_symlink():
                shutil.rmtree(entry)
            else:
                entry.unlink()
    source.mkdir(parents=True, exist_ok=True)
    archive = subprocess.Popen(["git", "archive", commit], stdout=subprocess.PIPE)
    subprocess.run(["tar", "-x", "-m", "-C", str(source)], stdin=archive.stdout, check=True)
    if archive.wait() != 0:
        sys.exit(f"git archive {commit} failed")


def build(root: Path, packages: list[str]) -> list[tuple[Path, Path]]:
    """Build the benches and give each binary with the directory of its crate."""
    present = [name for name in packages if (root / "crates" / name / "benches").is_dir()]
    built = root / "target" / "codspeed"
    if built.is_dir():
        shutil.rmtree(built)
    flags = [flag for name in present for flag in ("-p", name)]
    done = subprocess.run(["cargo", "codspeed", "build", *flags], cwd=root, capture_output=True, text=True)
    if done.returncode != 0:
        sys.exit(f"the benches of {root} do not build:\n{done.stderr[-4000:]}")
    return [
        (path, root / "crates" / path.parent.name)
        for path in sorted(built.rglob("*"))
        if path.is_file() and os.access(path, os.X_OK) and path.parent.name in present
    ]


def count(root: Path, binary: Path, crate: Path, out: Path) -> dict[str, int]:
    """Run one bench binary under callgrind and read its dumps."""
    prefix = f"{crate.name}.{binary.name}"
    environment = dict(os.environ, CODSPEED_ENV="local", CODSPEED_CARGO_WORKSPACE_ROOT=str(root))
    command = ["valgrind", "--tool=callgrind", "--instr-atstart=no", f"--callgrind-out-file={out / prefix}.%p", str(binary)]
    done = subprocess.run(command, cwd=crate, env=environment, capture_output=True, text=True)
    if done.returncode != 0:
        sys.exit(f"{prefix} failed:\n{done.stderr[-2000:]}")
    counts = {}
    for dump in out.glob(f"{prefix}.*"):
        text = dump.read_text(errors="replace")
        name, total = NAME.search(text), TOTAL.search(text)
        if name and total:
            counts[name.group(1)] = int(total.group(1))
    if not counts:
        sys.exit(f"{prefix} gave no benchmark")
    return counts


def measure(root: Path, packages: list[str], out: Path, jobs: int) -> dict[str, int]:
    if out.is_dir():
        shutil.rmtree(out)
    out.mkdir(parents=True)
    counts = {}
    with concurrent.futures.ThreadPoolExecutor(jobs) as pool:
        for part in pool.map(lambda bench: count(root, *bench, out), build(root, packages)):
            counts.update(part)
    return counts


def measure_base(commit: str, packages: list[str], work: Path, jobs: int) -> dict[str, int]:
    kept = work / "base.json"
    if kept.is_file():
        last = json.loads(kept.read_text())
        if last["commit"] == commit and last["packages"] == packages:
            return last["counts"]
    unpack(commit, work / "src")
    counts = measure(work / "src", packages, work / "base", jobs)
    kept.write_text(json.dumps({"commit": commit, "packages": packages, "counts": counts}))
    return counts


def report(base: dict[str, int], head: dict[str, int], limit: float) -> int:
    slower = 0
    for name in sorted(base.keys() | head.keys()):
        before, after = base.get(name), head.get(name)
        if before is None:
            print(f"      new  {after:>13,}  {name}")
        elif after is None:
            slower += 1
            print(f"     GONE  {before:>13,}  {name}")
        else:
            change = 100 * (after - before) / before
            slower += change > limit
            if abs(change) >= 1:
                mark = "SLOWER" if change > limit else ""
                print(f"{change:>+8.1f}%  {before:>13,} -> {after:>13,}  {name}  {mark}")
    print(f"{len(head)} benchmarks, {slower} slower than the base by more than {limit:g}% or gone")
    return 1 if slower else 0


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--base", default="origin/master")
    parser.add_argument("--limit", type=float, default=5.0)
    parser.add_argument("--jobs", type=int, default=6, help="bench binaries that run at a time")
    parser.add_argument("packages", nargs="*", default=PACKAGES)
    options = parser.parse_args()
    for tool in ("cargo-codspeed", "valgrind"):
        if shutil.which(tool) is None:
            sys.exit(f"{tool} is not on PATH")
    root = Path(git("rev-parse", "--show-toplevel"))
    os.chdir(root)
    work = root / "target" / "bench-base"
    base = measure_base(git("merge-base", options.base, "HEAD"), options.packages, work, options.jobs)
    head = measure(root, options.packages, work / "head", options.jobs)
    return report(base, head, options.limit)


if __name__ == "__main__":
    sys.exit(main())
