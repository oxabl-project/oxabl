#!/usr/bin/env bash
# Seeds every target's corpus with the ABL files of the repository that fit the
# input limit. Run from anywhere; the corpus lands in fuzz/corpus/<target>.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/.." && pwd)
max=${MAX_LEN:-65536}
for target in lex preprocess_parse lint format outline navigate; do
  dest="$here/corpus/$target"
  mkdir -p "$dest"
  find "$root/resources" "$root/crates" -type f \
    \( -name '*.p' -o -name '*.w' -o -name '*.cls' -o -name '*.i' -o -name '*.v' -o -name '*.abl' \) \
    -not -path '*/target/*' -size -"${max}"c -print0 |
    while IFS= read -r -d '' f; do
      cp -n "$f" "$dest/$(sha1sum "$f" | cut -c1-16)"
    done
done

# Deep and exponential shapes a coverage-guided run does not reach by itself.
python3 - "$here/corpus" <<'PY'
import sys
from pathlib import Path

shapes = {
    "parens": "x = " + "(" * 3000 + "1" + ")" * 3000 + ".\n",
    "do-nest": "DO:\n" * 2000 + "END.\n" * 2000,
    "if-nest": "IF TRUE THEN " * 1500 + "MESSAGE 1.\n",
    "else-if-chain": "IF a THEN x = 1.\n" + "ELSE IF a THEN x = 1.\n" * 3000,
    "braces": "{" * 5000,
    "macro-doubling": "&SCOPED-DEFINE a0 x\n"
    + "".join(f"&SCOPED-DEFINE a{i + 1} {{&a{i}}}{{&a{i}}}\n" for i in range(24))
    + "{&a24}\n",
}
for target in ("lex", "preprocess_parse", "lint", "format", "outline"):
    for name, text in shapes.items():
        (Path(sys.argv[1]) / target / f"shape-{name}").write_text(text)

# navigate: `source \0 schema \0 include`. Names a table and its field share,
# names that are keywords, hyphens, digits, non-ASCII and very long names, a
# table in two `ADD TABLE`s, abbreviations, and broken `.df` text.
names = ["company", "warehouse", "cust-num", "for", "each", "Größe", "x" * 300,
         "a#b", "pct%", "amp&", "_file", "t1", "T1", "name", "nam"]
df = "".join(f'ADD TABLE "{n}"\n  AREA "Data"\n\n' + "".join(
    f'ADD FIELD "{f}" OF "{n}" AS character\n  FORMAT "x(8)"\n\n' for f in names[:6] + [n])
    for n in names)
uses = "".join(
    f"FIND FIRST {n} NO-LOCK NO-ERROR.\nDISPLAY {n}.{n} {n}.name {n}.nam.\n"
    f"DEFINE TEMP-TABLE tt{i} NO-UNDO FIELD {n} LIKE {n}.{n} FIELD y LIKE {n}.nosuch.\n"
    f"DEFINE BUFFER b{i} FOR {n}.\nFOR EACH {n}: DISPLAY b{i}.{n} tt{i}.{n}. END.\n"
    for i, n in enumerate(names))
nav = Path(sys.argv[1]) / "navigate"
nav.mkdir(parents=True, exist_ok=True)
(nav / "shape-names").write_text(uses + "\0" + df + "\0" + uses)
(nav / "shape-calls").write_text(
    "USING app.*.\nUSING app.C.\n{inc.i}\n{inc.i &a=1 2}\nDEFINE VARIABLE o AS CLASS app.C NO-UNDO.\n"
    "o = NEW app.C().\no:M().\no:N().\nRUN p.p.\nRUN p.\nRUN two.p.\nRUN \"p.p\".\nRUN VALUE(\"p\").\n"
    "RUN Local.\nPROCEDURE Local:\nEND PROCEDURE.\n"
    "\0" + df + "\0DEFINE VARIABLE fromInc AS INTEGER NO-UNDO.\nfromInc = 1.\n")
(nav / "shape-broken-df").write_text(
    "FIND FIRST company.\nDISPLAY company.company.\n\0ADD TABLE \"company\nADD FIELD \"company\" OF\n\0")

# reply: one control byte (code page in the low bit, piece size in the rest), then a stream of
# NUL-terminated frames of the observed protocol, with strings that hold `;`, `~n` and a long
# value that the AVM cuts with line feeds.
reply = Path(sys.argv[1]) / "reply"
reply.mkdir(parents=True, exist_ok=True)
long_text = "a" * 399 + ";" + "b" * 600
long_wire = "\n".join(long_text[i:i + 400] for i in range(0, len(long_text), 400))
streams = {
    "start": ["MSG_DISPLAY", "MSG_ENTER;",
              "MSG_LISTING;/work/t.p;t.p (LOCAL);/work/t.p;44151;2;36;36;2;44;3",
              "MSG_STATUS;\nStopped at 36 in t.p. (3061)\n"],
    "stack": ["STACK-IDE;\nN;5;*LOCAL*;N;/w/wrap.p;/w/wrap.p;*NO_LABEL*;/w/wrap.p;5;\n"
              "Y;45;*LOCAL*;N;/w/t.p;/w/t.p;*NO_LABEL*;/w/i.i;2;\n\n"],
    "values": ["MSG_VARIABLES;\ncSemi;CHARACTER;?;V;0;RW;\x1211\"a;b~nc~rd\";\n"
               f"cLong;CHARACTER;?;V;0;RW;\x121002\"{long_wire}\";\n"
               "l;LONGCHAR;?;V;0;R;\x1215(9) \"long text\";\no;Progress.Lang.Object;C;V;0;R;"
               "1003  (Class C);\n"],
    "tables": ["MSG_BUFFERS;\nbFile;EXPLICIT (for _File);\n", "MSG_FIELDS;tt;\nn;INTEGER;RW;2;\n",
               "MSG_ARRAY;a;\n1;W;\x126\"t;wo\";\n", "MSG_WATCHPOINTS;\n1;i;INTEGER;0;RW;2;\n",
               "MSG_CLASSINFO;1;o;B;Y;P;P;N;CHARACTER;1;RW;\x125\"abc\";\n"],
    "errors": ["MSG_ERROR;\nInvalid debugger command: x (2986)\n", "Command may not begin (3116)\n",
               "MSG_FIELDS_ERR;n is an invalid buffer reference\n", "MSG_EXIT;"],
}
for name, texts in streams.items():
    for control in (0x41, 0x04):
        body = b"".join(t.encode("utf-8") + b"\0" for t in texts)
        (reply / f"seed-{name}-{control:02x}").write_bytes(bytes([control]) + body)

# dap: one control byte (piece size), then DAP messages: valid requests, a request with the wrong
# types, two messages in one stream, and header damage.
dap = Path(sys.argv[1]) / "dap"
dap.mkdir(parents=True, exist_ok=True)
import json
def message(body):
    raw = body if isinstance(body, bytes) else json.dumps(body).encode()
    return b"Content-Length: %d\r\n\r\n" % len(raw) + raw
requests = [
    {"seq": 1, "type": "request", "command": "initialize", "arguments": {"adapterID": "oxabl"}},
    {"seq": 2, "type": "request", "command": "launch", "arguments": {
        "command": ["_progres", "-b", "-p", "{wrapper}"], "program": "/w/a.p", "propath": ["/w"],
        "env": {"A": "b"}, "stopOnEntry": True, "port": 4000, "encoding": "latin1"}},
    {"seq": 3, "type": "request", "command": "attach", "arguments": {"host": "h", "port": 70000}},
    {"seq": 4, "type": "request", "command": "setBreakpoints", "arguments": {
        "source": {"path": "/w/a.p"}, "breakpoints": [{"line": 3}, {"line": -1}], "lines": [1]}},
    {"seq": 5, "type": "request", "command": "stackTrace", "arguments": {"threadId": 1, "levels": "x"}},
    {"seq": 6, "type": "response"},
    {"seq": "7", "type": "request", "command": 8},
]
for n, req in enumerate(requests):
    (dap / f"seed-request-{n}").write_bytes(bytes([0x07]) + message(req))
(dap / "seed-two").write_bytes(bytes([0x01]) + message(requests[0]) + message(requests[3]))
(dap / "seed-not-json").write_bytes(bytes([0x03]) + message(b"{not json"))
(dap / "seed-no-length").write_bytes(bytes([0x03]) + b"Content-Type: x\r\n\r\n{}")
(dap / "seed-huge-length").write_bytes(bytes([0x03]) + b"Content-Length: 99999999999\r\n\r\n")
PY
