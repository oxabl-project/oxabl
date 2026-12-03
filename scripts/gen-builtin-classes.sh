#!/bin/sh
# Reflect the built-in classes of a live OpenEdge installation and write the
# catalog of their members (resources/progress_builtin_reflected.json).
# Requires an installation with a licence that permits running _progres: the
# runtime is the only source of these facts, which is why the result is
# checked in. See docs/design/builtin-catalog.md, "The reflection".
#
#   DLC=/path/to/dlc scripts/gen-builtin-classes.sh
#
# Where OpenEdge runs in a container (or on another host), name the prefix that
# runs a command there instead of DLC, as the real-AVM tests do
# (docs/overview.md, "Testing against a real AVM"). The program, the name list
# and the dump move through the standard input and output of that prefix, so no
# directory has to be shared:
#
#   OXABL_OPENEDGE_EXEC='["docker","exec","-i","-w","{root}","<container>"]' \
#   OXABL_OPENEDGE_SCRATCH=/tmp \
#     scripts/gen-builtin-classes.sh
#
#   OXABL_OPENEDGE_EXEC     the prefix, a JSON array; {root} is the directory
#                           that the command starts in
#   OXABL_OPENEDGE_SCRATCH  a directory there that exists; the script makes a
#                           directory of its own in it and removes it again
#   OXABL_OPENEDGE_DLC      the installation there (default /psc/dlc)
#
# Options:
#
#   --dump FILE   keep the dump of the runtime in FILE
#   --dump-only   stop after the dump: run no import
#   --out FILE    write the catalog to FILE (default: the committed path)
#
# The script needs python3 (it reads JSON), as scripts/gen-metaschema-df.sh does.
set -eu

# The procedure libraries under $DLC/tty that hold the r-code of OpenEdge.*,
# Ccs.* or Progress.* classes, and so go on the PROPATH. The default PROPATH of
# the batch client lacks netlib, messaging and rules. The script fails when a
# library of the installation holds such r-code and is not in this list, or
# when a library in this list is not there: a type would not load without it.
libraries="OpenEdge.BusinessLogic.pl OpenEdge.Core.pl OpenEdge.ServerAdmin.pl ablunit.pl dataadmin.pl messaging/OpenEdge.Messaging.pl netlib/OpenEdge.Net.pl rules/OpenEdge.BusinessRules.pl"

fail() {
  printf 'gen-builtin-classes: %s\n' "$*" >&2
  exit 1
}

dump_keep=""
dump_only=""
out=""
while [ $# -gt 0 ]; do
  case $1 in
    --dump)
      [ $# -ge 2 ] || fail "--dump needs a file"
      dump_keep=$2
      shift 2
      ;;
    --dump-only)
      dump_only=1
      shift
      ;;
    --out)
      [ $# -ge 2 ] || fail "--out needs a file"
      out=$2
      shift 2
      ;;
    *)
      fail "unknown argument: $1"
      ;;
  esac
done
if [ -n "$dump_only" ] && [ -z "$dump_keep" ]; then
  fail "--dump-only needs --dump FILE"
fi

repo_root=$(cd "$(dirname "$0")/.." && pwd)
# The script changes directory: make the paths of the options absolute first.
case $dump_keep in
  '' | /*) ;;
  *) dump_keep=$PWD/$dump_keep ;;
esac
case $out in
  '' | /*) ;;
  *) out=$PWD/$out ;;
esac
command -v python3 >/dev/null 2>&1 || fail "python3 is not on the PATH"

mode=local
if [ -n "${OXABL_OPENEDGE_EXEC:-}" ]; then
  mode=remote
  dlc=${OXABL_OPENEDGE_DLC:-/psc/dlc}
  scratch=${OXABL_OPENEDGE_SCRATCH:-}
  [ -n "$scratch" ] || fail "set OXABL_OPENEDGE_SCRATCH to a directory where OpenEdge runs"
else
  dlc=${DLC:-}
  [ -n "$dlc" ] || fail "set DLC to an OpenEdge installation directory, or OXABL_OPENEDGE_EXEC"
fi

tmp=$(mktemp -d)
work=""
made_work=""
cleanup() {
  status=$?
  trap - EXIT
  if [ -n "$made_work" ]; then
    # Each file by name, then the directory: nothing else is removed.
    for name in dump-builtin-classes.p list.txt dump.txt; do
      oe_in "$work" rm -f -- "$work/$name" || true
    done
    oe_in "$work" rmdir -- "$work" || printf 'gen-builtin-classes: could not remove %s\n' "$work" >&2
  fi
  rm -rf "$tmp"
  exit "$status"
}

# Run a command where OpenEdge is, starting in the directory $1.
exec_py='
import json, os, sys
argv = json.loads(os.environ["OXABL_OPENEDGE_EXEC"])
if not (isinstance(argv, list) and argv and all(isinstance(a, str) for a in argv)):
    sys.exit("OXABL_OPENEDGE_EXEC must be a JSON array of strings")
argv = [a.replace("{root}", sys.argv[1]) for a in argv]
os.execvp(argv[0], argv + sys.argv[2:])
'
oe_in() {
  root=$1
  shift
  if [ "$mode" = remote ]; then
    python3 -I -c "$exec_py" "$root" "$@"
  else
    (cd "$root" && "$@")
  fi
}
oe() {
  oe_in "$work" "$@"
}

trap cleanup EXIT
trap 'exit 130' INT
trap 'exit 143' TERM HUP

if [ "$mode" = remote ]; then
  work="$scratch/oxabl-reflect.$$"
  oe_in / mkdir -- "$work" || fail "could not make $work"
else
  work="$tmp/work"
  mkdir "$work"
fi
made_work=1

# The names of the documented types, from the crawl.
python3 -I - "$repo_root/resources/progress_builtin_classes.json" >"$tmp/list.txt" <<'PY'
import json, re, sys
with open(sys.argv[1], encoding="utf-8") as f:
    names = list(json.load(f)["types"])
if not names:
    sys.exit("the crawl lists no type")
shape = re.compile(r"^[A-Za-z0-9_.-]+(<[A-Za-z0-9_.-]+(,[A-Za-z0-9_.-]+){0,7}>)?$")
bad = [n for n in names if not shape.match(n)]
if bad:
    sys.exit("a type name has an unexpected form: " + bad[0])
print("\n".join(names))
PY

# The libraries that hold class r-code. The listing of a library prints the
# names of its units with `/` or `\` between the parts of a package.
found=$(oe sh -s -- "$dlc" <<'SH'
dlc=$1
cd "$dlc/tty" || exit 2
find . -type f -name '*.pl' | sed 's|^\./||' | sort | while read -r lib; do
  if PROMSGS="$dlc/promsgs" "$dlc/bin/prolib" "$lib" -list 2>/dev/null |
    tr '\\' / | grep -q -E '^(OpenEdge|Ccs|Progress)/'; then
    printf '%s\n' "$lib"
  fi
done
SH
) || fail "could not list the procedure libraries under $dlc/tty"

for lib in $found; do
  case " $libraries " in
    *" $lib "*) ;;
    *) fail "the library $dlc/tty/$lib holds OpenEdge, Ccs or Progress r-code and is not in the library list of this script" ;;
  esac
done
propath="$dlc/tty"
for lib in $libraries; do
  printf '%s\n' "$found" | grep -F -x -q -- "$lib" ||
    fail "the library $dlc/tty/$lib is in the library list and is not in the installation"
  propath="$propath,$dlc/tty/$lib"
done

oe tee -- "$work/dump-builtin-classes.p" <"$repo_root/scripts/dump-builtin-classes.p" >/dev/null
oe tee -- "$work/list.txt" <"$tmp/list.txt" >/dev/null

# `QUIT` has no exit code, so the program signals a failure by writing no END
# line and removing its dump. The check below is the real gate.
run_status=0
oe env \
  DLC="$dlc" \
  PROPATH="$propath" \
  PROCFG="$dlc/progress.cfg" \
  PROMSGS="$dlc/promsgs" \
  PROTERMCAP="$dlc/protermcap" \
  OXABL_REFLECT_LIST="$work/list.txt" \
  OXABL_REFLECT_OUT="$work/dump.txt" \
  "$dlc/bin/_progres" -b -p "$work/dump-builtin-classes.p" >"$tmp/avm.log" 2>&1 || run_status=$?

dump_failed() {
  printf 'gen-builtin-classes: %s\n' "$*" >&2
  sed 's/^/  avm: /' "$tmp/avm.log" >&2
  exit 1
}

[ "$run_status" -eq 0 ] || dump_failed "the batch client exited with status $run_status"
oe cat -- "$work/dump.txt" >"$tmp/dump.txt" 2>>"$tmp/avm.log" ||
  dump_failed "the program wrote no dump"

# A dump cut short by an error has no END line. The count must be the number of
# TYPE lines.
[ "$(tail -n 1 "$tmp/dump.txt" | cut -f1)" = END ] || dump_failed "the dump has no END line"
awk -F '\t' '
  $1 == "TYPE" { types++ }
  $1 == "END" { ends++; count = $2 }
  END { exit !(ends == 1 && count == types) }
' "$tmp/dump.txt" || dump_failed "the END line does not give the number of TYPE lines"

dump=$tmp/dump.txt
if [ -n "$dump_keep" ]; then
  cp -- "$tmp/dump.txt" "$dump_keep.partial.$$"
  mv -- "$dump_keep.partial.$$" "$dump_keep"
  dump=$dump_keep
  printf 'gen-builtin-classes: wrote %s (%s)\n' "$dump_keep" "$(tail -n 1 "$tmp/dump.txt" | tr '\t' ' ')"
fi
[ -z "$dump_only" ] || exit 0

cd "$repo_root"
if [ -n "$out" ]; then
  cargo run -q -p oxabl_codegen -- builtin-catalog "$dump" --out "$out"
else
  cargo run -q -p oxabl_codegen -- builtin-catalog "$dump"
fi
