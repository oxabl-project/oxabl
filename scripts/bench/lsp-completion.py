#!/usr/bin/env python3
"""Measure the wall time of `textDocument/completion` through `oxabl lsp` and
its daemon, on a large file of a generated workspace.

Usage: scripts/bench/lsp-completion.py <oxabl binary> <workspace> <runtime dir>
                                       [<file> [<requests>]]

Environment: COMPLETION_SETTLE is the seconds to wait after the document opens
and before its first request (default 1.0, enough for the daemon's background
base; 0 asks at once, as a person who types a character right after the open).

The workspace is one that `scripts/bench/gen-workspace --preset erp` wrote. The
runtime directory must be short (the daemon socket is in it) and is used only
by this run. `<file>` is relative to the workspace (`src/app/m17/p1792.p`, a
file of about 18,000 lines, by default). For each context the script appends
the context's line to the file, opens it, asks once (the request that makes the
base, not counted in the series) and then asks `<requests>` times (30 by
default) at the same cursor. It prints the p50 and p95 of two series:

  fresh  the text does not change between requests
  stale  a one-character edit in the first line comes before each request, so
         the base is older than the text
"""

import json
import os
import statistics
import subprocess
import sys
import time
from pathlib import Path

CONTEXTS = [
    ("statement", "FI"),
    ("expression", "r-total = r-t"),
    ("find_first", "FIND FIRST tbl00"),
    ("qualified", "DISPLAY tbl0001."),
    ("where", "FIND FIRST tbl0001 WHERE tbl0001.fld01 = "),
    ("run", "RUN src/app/m1"),
    ("type", "DEFINE VARIABLE o AS cls.pk3.C1"),
    ("define", "DEFINE "),
]


class Client:
    def __init__(self, binary, root, runtime):
        env = dict(os.environ, XDG_RUNTIME_DIR=runtime, XDG_CACHE_HOME=runtime, HOME=runtime)
        self.proc = subprocess.Popen(
            [binary, "lsp"], stdin=subprocess.PIPE, stdout=subprocess.PIPE,
            stderr=open(os.environ.get("LSP_STDERR", os.devnull), "w"), env=env,
        )
        self.next_id = 1
        self.runtime = runtime
        self.request("initialize", {
            "processId": None, "rootUri": Path(root).as_uri(),
            "capabilities": {"textDocument": {"completion": {"completionItem": {
                "snippetSupport": True, "insertReplaceSupport": True,
                "labelDetailsSupport": True,
                "resolveSupport": {"properties": ["documentation", "detail"]}}}}},
            "initializationOptions": {"referenceLenses": {"enable": False}},
        })
        self.notify("initialized", {})

    def send(self, message):
        body = json.dumps(message).encode()
        self.proc.stdin.write(b"Content-Length: %d\r\n\r\n" % len(body) + body)
        self.proc.stdin.flush()

    def read(self):
        length = None
        while True:
            line = self.proc.stdout.readline()
            if line in (b"\r\n", b""):
                break
            if line.lower().startswith(b"content-length:"):
                length = int(line.split(b":")[1])
        return json.loads(self.proc.stdout.read(length))

    def notify(self, method, params):
        self.send({"jsonrpc": "2.0", "method": method, "params": params})

    def request(self, method, params):
        ident = self.next_id
        self.next_id += 1
        self.send({"jsonrpc": "2.0", "id": ident, "method": method, "params": params})
        while True:
            message = self.read()
            if message.get("id") == ident and "method" not in message:
                return message
            if "method" in message and "id" in message:
                self.send({"jsonrpc": "2.0", "id": message["id"], "result": None})

    def daemon_pid(self):
        for path in Path(self.runtime).rglob("*.json"):
            try:
                return json.loads(path.read_text())["pid"]
            except (ValueError, KeyError):
                continue
        return None


def percentile(values, fraction):
    ordered = sorted(values)
    return ordered[min(len(ordered) - 1, int(fraction * len(ordered)))]


def main():
    binary, root, runtime = sys.argv[1:4]
    root = Path(root).resolve()
    path = root / (sys.argv[4] if len(sys.argv) > 4 else "src/app/m17/p1792.p")
    requests = int(sys.argv[5]) if len(sys.argv) > 5 else 30
    settle = float(os.environ.get("COMPLETION_SETTLE", "1.0"))
    original = path.read_text()
    lines = original.count("\n") + 1
    client = Client(binary, str(root), runtime)
    uri = path.as_uri()
    print(f"{path.relative_to(root)}: {lines} lines, {requests} requests per series, "
          f"first request {settle} s after the open")
    print(f"{'context':<12} {'items':>5} {'first':>8} {'fresh p50':>10} {'fresh p95':>10} "
          f"{'stale p50':>10} {'stale p95':>10}   (ms)")
    for version, (name, snippet) in enumerate(CONTEXTS, start=1):
        text = original + "\n" + snippet
        params = {
            "textDocument": {"uri": uri},
            "position": {"line": lines, "character": len(snippet)},
            "context": {"triggerKind": 1},
        }
        client.notify("textDocument/didClose", {"textDocument": {"uri": uri}})
        client.notify("textDocument/didOpen", {"textDocument": {
            "uri": uri, "languageId": "abl", "version": version * 1000, "text": text}})

        def ask():
            started = time.monotonic()
            answer = client.request("textDocument/completion", params)
            return (time.monotonic() - started) * 1000, answer

        time.sleep(settle)
        first, _ = ask()
        fresh = []
        for _ in range(requests):
            took, answer = ask()
            fresh.append(took)
        result = answer.get("result")
        items = len(result["items"]) if isinstance(result, dict) else len(result or [])
        stale = []
        for step in range(requests):
            client.notify("textDocument/didChange", {
                "textDocument": {"uri": uri, "version": version * 1000 + step + 1},
                "contentChanges": [{
                    "range": {"start": {"line": 0, "character": 10},
                              "end": {"line": 0, "character": 10}},
                    "text": " "}]})
            stale.append(ask()[0])
        print(f"{name:<12} {items:>5} {first:>8.1f} {statistics.median(fresh):>10.2f} "
              f"{percentile(fresh, 0.95):>10.2f} {statistics.median(stale):>10.2f} "
              f"{percentile(stale, 0.95):>10.2f}", flush=True)
    client.proc.stdin.close()
    client.proc.terminate()
    pid = client.daemon_pid()
    if pid:
        os.kill(pid, 15)


if __name__ == "__main__":
    main()
