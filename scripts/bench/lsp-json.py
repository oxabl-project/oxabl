#!/usr/bin/env python3
"""Drive the big answers of `oxabl lsp` (and `oxabl mcp`) many times, so a
profiler can say what share of them goes to JSON.

Usage: scripts/bench/lsp-json.py <oxabl binary> <workspace> <runtime dir>
                                 <kind> [<requests> [<file>]]

kind is one of: tokens, symbols, completion, diagnostics, wsymbol, mcp.
The runtime directory must be short (the daemon socket is in it).
Prints a `pids:` line (the lsp process and its daemon) after the first answer,
so `perf record -p` can attach: set JSON_WAIT=<seconds> to pause there. Then it
prints the p50 wall time and the size of the last answer in bytes.
"""
import json
import os
import statistics
import subprocess
import sys
import time
from pathlib import Path


class Client:
    def __init__(self, argv, root, runtime, lines=False):
        self.lines = lines
        env = dict(os.environ, XDG_RUNTIME_DIR=runtime, XDG_CACHE_HOME=runtime, HOME=runtime)
        self.proc = subprocess.Popen(argv, stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                                     stderr=subprocess.DEVNULL, env=env, cwd=root)
        self.next_id = 1
        self.runtime = runtime
        self.size = 0

    def send(self, message):
        body = json.dumps(message).encode()
        if self.lines:
            self.proc.stdin.write(body + b"\n")
        else:
            self.proc.stdin.write(b"Content-Length: %d\r\n\r\n" % len(body) + body)
        self.proc.stdin.flush()

    def read(self):
        if self.lines:
            raw = self.proc.stdout.readline()
            self.size = len(raw)
            return json.loads(raw)
        length = None
        while True:
            line = self.proc.stdout.readline()
            if line in (b"\r\n", b""):
                break
            if line.lower().startswith(b"content-length:"):
                length = int(line.split(b":")[1])
        raw = self.proc.stdout.read(length)
        self.size = length
        return json.loads(raw)

    def notify(self, method, params):
        self.send({"jsonrpc": "2.0", "method": method, "params": params})

    def request(self, method, params):
        ident = self.next_id
        self.next_id += 1
        self.send({"jsonrpc": "2.0", "id": ident, "method": method, "params": params})
        while True:
            m = self.read()
            if m.get("id") == ident and "method" not in m:
                return m
            if "method" in m and "id" in m:
                self.send({"jsonrpc": "2.0", "id": m["id"], "result": None})

    def daemon_pid(self):
        for path in Path(self.runtime).rglob("*.json"):
            try:
                return json.loads(path.read_text())["pid"]
            except (ValueError, KeyError):
                continue
        return None


def main():
    binary, root, runtime, kind = sys.argv[1:5]
    n = int(sys.argv[5]) if len(sys.argv) > 5 else 50
    rel = sys.argv[6] if len(sys.argv) > 6 else "src/app/m17/p1792.p"
    root = str(Path(root).resolve())
    path = Path(root) / rel
    text = path.read_text()
    uri = path.as_uri()
    lines = text.count("\n") + 1
    argv = [binary, "mcp", "--root", root] if kind == "mcp" else [binary, "lsp"]
    c = Client(argv, root, runtime, lines=kind == "mcp")
    if kind == "mcp":
        c.request("initialize", {"protocolVersion": "2025-06-18", "capabilities": {},
                                 "clientInfo": {"name": "bench", "version": "0"}})
        c.notify("notifications/initialized", {})

        def call():
            return c.request("tools/call", {"name": "workspace_symbols",
                                            "arguments": {"query": "tbl", "limit": 300}})
    else:
        c.request("initialize", {"processId": None, "rootUri": Path(root).as_uri(),
            "capabilities": {"textDocument": {"completion": {"completionItem": {
                "snippetSupport": True, "insertReplaceSupport": True,
                "labelDetailsSupport": True}},
                "documentSymbol": {"hierarchicalDocumentSymbolSupport": True},
                "semanticTokens": {"requests": {"full": {"delta": True}, "range": True},
                                   "tokenTypes": [], "tokenModifiers": [],
                                   "formats": ["relative"]}}},
            "initializationOptions": {"referenceLenses": {"enable": False}}})
        c.notify("initialized", {})
        doc = {"uri": uri}
        if kind == "completion":
            text += "\nFI"

        def open_doc():
            c.notify("textDocument/didOpen", {"textDocument": {
                "uri": uri, "languageId": "abl", "version": 1, "text": text}})

        open_doc()
        if kind == "diagnostics":
            def call():
                c.notify("textDocument/didClose", {"textDocument": doc})
                open_doc()
                while True:
                    m = c.read()
                    if m.get("method") == "textDocument/publishDiagnostics" \
                            and m["params"].get("diagnostics"):
                        return m
        else:
            req = {
                "tokens": ("textDocument/semanticTokens/full", {"textDocument": doc}),
                "symbols": ("textDocument/documentSymbol", {"textDocument": doc}),
                "completion": ("textDocument/completion", {"textDocument": doc,
                    "position": {"line": lines, "character": 2}, "context": {"triggerKind": 1}}),
                "wsymbol": ("workspace/symbol", {"query": "tbl"}),
            }[kind]

            def call():
                return c.request(*req)
        time.sleep(2.0)
    call()
    time.sleep(0.5)
    print(f"pids: {c.proc.pid} {c.daemon_pid()}", flush=True)
    time.sleep(float(os.environ.get("JSON_WAIT", "0")))
    times = []
    for _ in range(n):
        t = time.monotonic()
        call()
        times.append((time.monotonic() - t) * 1000)
    print(f"{kind}: p50 {statistics.median(times):.2f} ms, last answer {c.size} bytes, n={n}")
    c.proc.stdin.close()
    c.proc.terminate()
    pid = c.daemon_pid()
    if pid:
        os.kill(pid, 15)


if __name__ == "__main__":
    main()
