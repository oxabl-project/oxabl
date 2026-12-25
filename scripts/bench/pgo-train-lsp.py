#!/usr/bin/env python3
"""Run one scripted language server session, to train a profile-guided build.

Usage: scripts/bench/pgo-train-lsp.py [--transcript <file>] <oxabl binary>
                                      <workspace> <runtime dir> [<files>]

The workspace is one that `scripts/bench/gen-workspace` wrote. The runtime
directory must be short (the daemon socket is in it) and is used only by this
run. The script opens `<files>` programs and classes of `src` (8 by default),
asks each of them the common requests (outline, semantic tokens, hover,
definition, completion, references, formatting, code actions, document links),
edits one of them, and then ends the session. It waits for the diagnostics of
each open and each edit, so that two runs do the same work and record the same.

The daemon exits by itself one second after the client has gone, so that it
writes its profile (a daemon that a signal kills writes none). The script waits
for that exit and fails when the daemon is still there after 60 s.

`--transcript` writes the answer to each request and the last diagnostics of
each document, one JSON value on a line, for `cargo xtask compare-binaries`.
"""

import json
import os
import subprocess
import sys
import threading
import time
from pathlib import Path

REQUESTS = [
    ("textDocument/documentSymbol", lambda uri, pos: {"textDocument": {"uri": uri}}),
    ("textDocument/semanticTokens/full", lambda uri, pos: {"textDocument": {"uri": uri}}),
    ("textDocument/foldingRange", lambda uri, pos: {"textDocument": {"uri": uri}}),
    ("textDocument/documentLink", lambda uri, pos: {"textDocument": {"uri": uri}}),
    ("textDocument/inlayHint", lambda uri, pos: {
        "textDocument": {"uri": uri},
        "range": {"start": {"line": 0, "character": 0}, "end": {"line": 200, "character": 0}}}),
    ("textDocument/hover", lambda uri, pos: {"textDocument": {"uri": uri}, "position": pos}),
    ("textDocument/definition", lambda uri, pos: {"textDocument": {"uri": uri}, "position": pos}),
    ("textDocument/completion", lambda uri, pos: {
        "textDocument": {"uri": uri}, "position": pos, "context": {"triggerKind": 1}}),
    ("textDocument/references", lambda uri, pos: {
        "textDocument": {"uri": uri}, "position": pos, "context": {"includeDeclaration": True}}),
    ("textDocument/formatting", lambda uri, pos: {
        "textDocument": {"uri": uri}, "options": {"tabSize": 4, "insertSpaces": True}}),
    ("textDocument/codeAction", lambda uri, pos: {
        "textDocument": {"uri": uri}, "range": {"start": pos, "end": pos},
        "context": {"diagnostics": []}}),
]


class Client:
    def __init__(self, binary, root, runtime):
        env = dict(os.environ, XDG_RUNTIME_DIR=runtime, XDG_CACHE_HOME=runtime, HOME=runtime,
                   OXABL_DAEMON_IDLE_TIMEOUT="1s")
        self.proc = subprocess.Popen(
            [binary, "lsp"], stdin=subprocess.PIPE, stdout=subprocess.PIPE,
            stderr=subprocess.DEVNULL, env=env)
        self.next_id = 1
        self.runtime = runtime
        self.answers = []
        self.diagnostics = {}
        self.request("initialize", {
            "processId": None, "rootUri": Path(root).as_uri(),
            "capabilities": {"textDocument": {"completion": {"completionItem": {
                "snippetSupport": True}}}},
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
        if length is None:
            sys.exit("pgo-train-lsp: the server closed its output")
        message = json.loads(self.proc.stdout.read(length))
        if message.get("method") == "textDocument/publishDiagnostics":
            params = message["params"]
            self.diagnostics[params["uri"]] = params
        elif "method" in message and "id" in message:
            self.send({"jsonrpc": "2.0", "id": message["id"], "result": None})
        return message

    def await_diagnostics(self, uri, version):
        """Read until the server has published the diagnostics of this version."""
        # A server that publishes nothing must fail the run, not hang it.
        watchdog = threading.Timer(120, self.proc.kill)
        watchdog.start()
        while self.diagnostics.get(uri, {}).get("version") != version:
            self.read()
        watchdog.cancel()

    def notify(self, method, params):
        self.send({"jsonrpc": "2.0", "method": method, "params": params})

    def request(self, method, params):
        ident = self.next_id
        self.next_id += 1
        self.send({"jsonrpc": "2.0", "id": ident, "method": method, "params": params})
        while True:
            message = self.read()
            if message.get("id") == ident and "method" not in message:
                self.answers.append({"method": method, "params": params, "answer": message})
                return message

    def daemon_pids(self):
        pids = []
        for path in Path(self.runtime).rglob("*.json"):
            try:
                pids.append(json.loads(path.read_text())["pid"])
            except (ValueError, KeyError, OSError):
                continue
        return pids


def alive(pid):
    try:
        os.kill(pid, 0)
    except ProcessLookupError:
        return False
    return Path(f"/proc/{pid}/stat").read_text().rsplit(")", 1)[1].split()[0] != "Z"


def main():
    args = sys.argv[1:]
    transcript = None
    if args and args[0] == "--transcript":
        transcript, args = args[1], args[2:]
    binary, root, runtime = args[:3]
    count = int(args[3]) if len(args) > 3 else 8
    root = Path(root).resolve()
    files = sorted(p for p in (root / "src").rglob("*") if p.suffix in (".p", ".cls"))
    step = max(1, len(files) // count)
    files = files[::step][:count]
    if not files:
        sys.exit(f"pgo-train-lsp: no program in {root}/src")
    client = Client(binary, str(root), runtime)
    answered = failed = 0
    for version, path in enumerate(files, start=1):
        text = path.read_text(errors="replace")
        uri = path.as_uri()
        client.notify("textDocument/didOpen", {"textDocument": {
            "uri": uri, "languageId": "abl", "version": version, "text": text}})
        client.await_diagnostics(uri, version)
        lines = text.count("\n")
        pos = {"line": min(lines, 12), "character": 8}
        for method, params in REQUESTS:
            if "error" in client.request(method, params(uri, pos)):
                failed += 1
            else:
                answered += 1
        client.notify("textDocument/didChange", {
            "textDocument": {"uri": uri, "version": version + 100},
            "contentChanges": [{"range": {"start": {"line": 0, "character": 0},
                                          "end": {"line": 0, "character": 0}}, "text": " "}]})
        client.request("textDocument/documentSymbol", {"textDocument": {"uri": uri}})
        client.await_diagnostics(uri, version + 100)
    if answered == 0 or failed > answered:
        sys.exit(f"pgo-train-lsp: {failed} requests failed, {answered} answered")
    client.request("workspace/symbol", {"query": "p1"})
    client.request("shutdown", None)
    client.notify("exit", None)
    client.proc.stdin.close()
    client.proc.wait(timeout=60)
    pids = client.daemon_pids()
    deadline = time.monotonic() + 60
    while any(alive(pid) for pid in pids):
        if time.monotonic() > deadline:
            sys.exit("pgo-train-lsp: the daemon did not exit")
        time.sleep(0.2)
    if transcript:
        lines = client.answers + [client.diagnostics[uri] for uri in sorted(client.diagnostics)]
        Path(transcript).write_text("".join(json.dumps(line, sort_keys=True) + "\n" for line in lines))
    print(f"pgo-train-lsp: {len(files)} files, {answered} answers, {failed} errors, daemon pids {pids} ended")


if __name__ == "__main__":
    main()
