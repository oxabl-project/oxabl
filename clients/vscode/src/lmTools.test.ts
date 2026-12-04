// What `registerLmTools` hands to VS Code: the `prepareInvocation` of each tool.
// `vscode` is replaced by a stand-in that records what is registered; the code
// under test is the real `lmTools.ts`, so removing the question of `oxabl_build`
// from it fails here, which the tests of the pure `preparation` cannot show.

import * as fs from "node:fs";
import * as os from "node:os";
import * as path from "node:path";
import { afterAll, beforeAll, describe, expect, it, vi } from "vitest";

type Tool = {
  prepareInvocation(options: { input: Record<string, unknown> }): Promise<unknown>;
  invoke(options: { input: Record<string, unknown> }, token: unknown): Promise<{ content: { value: string }[] }>;
};

const state = vi.hoisted(() => ({
  trusted: true,
  tools: new Map<string, Tool>(),
  /** The documents that the extension asked VS Code to open. */
  opened: [] as string[],
  /** The open documents of the editor. */
  documents: [] as { uri: { scheme: string; fsPath: string }; getText(): string }[],
  /** The answer of the server to `oxabl/compileCommand`. */
  command: { command: ["/opt/dlc/bin/_progres", "-b"] } as unknown,
  /** The build roots of the window, and what a build call gets back. */
  roots: [] as { dir: string; real: string }[],
  setup: { command: ["/opt/dlc/bin/_progres", "-b"], env: {}, output: "build/r" } as unknown,
  built: [] as { dir: string; files: string[]; token: unknown }[],
  /** Runs inside `runTool`, as a change that happens while the call waits. */
  duringWait: undefined as (() => void) | undefined,
  outcome: { kind: "ran", exit: 0, reason: undefined, report: undefined, cancelled: false } as unknown,
  /** The requests that the tools sent to the language server. */
  sent: [] as { method: string; params: Record<string, unknown> }[],
}));

vi.mock("vscode", () => ({
  MarkdownString: class {
    constructor(public value: string) {}
  },
  workspace: {
    get isTrusted() {
      return state.trusted;
    },
    get textDocuments() {
      return state.documents;
    },
    openTextDocument: async (uri: { fsPath: string }) => {
      state.opened.push(uri.fsPath);
      throw new Error("a tool must not open a document");
    },
  },
  CancellationError: class extends Error {},
  Uri: { file: (fsPath: string) => ({ fsPath, toString: () => `file://${fsPath}` }) },
  LanguageModelTextPart: class {
    constructor(public value: string) {}
  },
  LanguageModelToolResult: class {
    constructor(public content: unknown[]) {}
  },
  lm: {
    registerTool: (name: string, tool: Tool) => {
      state.tools.set(name, tool);
      return { dispose() {} };
    },
  },
}));

vi.mock("vscode-languageclient/node", () => ({
  ResponseError: class extends Error {},
  State: { Starting: 3 },
}));

import { registerLmTools, schemasOf } from "./lmTools";
import { TOOLS, WORKER_TOOLS } from "./lmToolsModel";

const manifest = JSON.parse(fs.readFileSync(path.join(__dirname, "..", "package.json"), "utf8"));

let root: string;
let outside: string;

/** A language client that answers `oxabl/tool` with a fixed text and records every request. */
const client = {
  state: 2,
  isRunning: () => true,
  sendRequest: async (method: string, params: Record<string, unknown>) => {
    state.sent.push({ method, params });
    if (method === "oxabl/compileCommand") {
      return state.command;
    }
    const text = params.tool === "workspace_symbols" ? "1 match:\nprocedure greet  b.p:2:11" : "answer";
    return { text, truncated: false, is_error: false };
  },
};

beforeAll(() => {
  root = fs.realpathSync.native(fs.mkdtempSync(path.join(os.tmpdir(), "oxabl-lmtools-")));
  state.roots = [{ dir: root, real: root }];
  fs.writeFileSync(path.join(root, "a.p"), "MESSAGE 1.\n");
  outside = path.join(os.tmpdir(), "oxabl-lmtools-outside.p");
  fs.writeFileSync(outside, "PROCEDURE secret:\nEND PROCEDURE.\n");
  fs.symlinkSync(outside, path.join(root, "link.p"));
  fs.writeFileSync(path.join(root, "b.p"), '/* greet */ MESSAGE "greet".\nPROCEDURE greet:\nEND PROCEDURE.\n');
  registerLmTools(
    {
      forTool: async () => ({ client: client as never, root }),
      toolRoot: () => root,
    },
    schemasOf(manifest),
    {
      toolRoots: async () => state.roots,
      toolSetup: async () => state.setup as never,
      runTool: async (dir: string, files: string[], token: unknown, recheck?: () => Promise<string | undefined>) => {
        // The wait for the build loop, in which `oxabl.toml` can change.
        state.duringWait?.();
        const reason = recheck ? await recheck() : undefined;
        if (reason !== undefined) {
          return { kind: "refused", reason } as never;
        }
        state.built.push({ dir, files, token });
        return state.outcome as never;
      },
    },
  );
});

afterAll(() => {
  fs.rmSync(root, { recursive: true, force: true });
  fs.rmSync(outside, { force: true });
});

const prepare = (name: string, input: Record<string, unknown>) => {
  const tool = state.tools.get(name);
  if (!tool) {
    throw new Error(`${name} is not registered`);
  }
  return tool.prepareInvocation({ input }) as Promise<{ invocationMessage: string; confirmationMessages?: { title: string; message: { value: string } } }>;
};

describe("registerLmTools", () => {
  it("registers every tool of the manifest", () => {
    expect([...state.tools.keys()].sort()).toEqual([...TOOLS].sort());
  });

  it("asks the person before oxabl_build compiles, and names the file, the folder and the command", async () => {
    state.trusted = true;
    const prepared = await prepare("oxabl_compile", { path: "a.p" });
    expect(prepared.confirmationMessages?.title).toBe("Compile with OpenEdge?");
    const message = prepared.confirmationMessages?.message.value ?? "";
    expect(message).toContain(`\`${path.join(root, "a.p")}\``);
    expect(message).toContain(`\`${root}\``);
    expect(message).toContain("`/opt/dlc/bin/_progres -b`");
  });

  it("names the command that the server reports, whatever the window's settings are", async () => {
    state.trusted = true;
    state.command = { command: ["/opt/ci/_progres", "-pf", "ci.pf"] };
    try {
      const message = (await prepare("oxabl_compile", { path: "a.p" })).confirmationMessages?.message.value ?? "";
      expect(message).toContain("`/opt/ci/_progres -pf ci.pf`");
      expect(message).not.toContain("/opt/dlc/bin/_progres");
    } finally {
      state.command = { command: ["/opt/dlc/bin/_progres", "-b"] };
    }
  });

  it("asks the server and runs nothing else: the question reads no configuration with the CLI", async () => {
    state.trusted = true;
    state.sent.length = 0;
    await prepare("oxabl_compile", { path: "a.p" });
    expect(state.sent.map((request) => request.method)).toEqual(["oxabl/compileCommand"]);
  });

  it("says no command is known when the server does not answer with one", async () => {
    state.trusted = true;
    state.command = { command: [] };
    try {
      const message = (await prepare("oxabl_compile", { path: "a.p" })).confirmationMessages?.message.value ?? "";
      expect(message).toContain("the server could not say");
    } finally {
      state.command = { command: ["/opt/dlc/bin/_progres", "-b"] };
    }
  });

  it("sends no request in an untrusted workspace, or for a file outside the folder", async () => {
    state.sent.length = 0;
    state.trusted = false;
    await prepare("oxabl_compile", { path: "a.p" });
    state.trusted = true;
    await prepare("oxabl_compile", { path: outside });
    expect(state.sent).toEqual([]);
  });

  it("asks before each tool that starts the worker command, and before no other", async () => {
    for (const name of WORKER_TOOLS) {
      const input = name === "oxabl_build" ? {} : { path: "a.p" };
      expect((await prepare(name, input)).confirmationMessages, name).toBeDefined();
    }
  });

  it("asks nothing before any other tool", async () => {
    for (const name of TOOLS.filter((tool) => !WORKER_TOOLS.includes(tool))) {
      const prepared = await prepare(name, { path: "a.p", table: "customer", name: "x" });
      expect(prepared.confirmationMessages, name).toBeUndefined();
    }
  });

  it("asks nothing for a compile that is refused: an untrusted workspace, or a file outside the folder", async () => {
    state.trusted = false;
    expect((await prepare("oxabl_compile", { path: "a.p" })).confirmationMessages).toBeUndefined();
    state.trusted = true;
    const refused = await prepare("oxabl_compile", { path: outside });
    expect(refused.confirmationMessages).toBeUndefined();
    expect(refused.invocationMessage).toContain("outside the workspace folder");
  });
});

const invoke = (name: string, input: Record<string, unknown>) => state.tools.get(name)!.invoke({ input }, { isCancellationRequested: false });

describe("a tool that is given a name and a file", () => {
  it("refuses a file outside the folder before it opens or reads it, and sends no question", async () => {
    state.opened.length = 0;
    state.sent.length = 0;
    for (const file of [outside, "/etc/passwd", "../oxabl-lmtools-outside.p", "link.p"]) {
      for (const tool of ["oxabl_definition", "oxabl_references"]) {
        await expect(invoke(tool, { name: "secret", path: file }), `${tool} ${file}`).rejects.toThrow("is outside the workspace folder");
      }
    }
    expect(state.opened).toEqual([]);
    expect(state.sent).toEqual([]);
  });

  it("reads a file of the folder without opening a document, and asks about the first place that is code", async () => {
    state.opened.length = 0;
    state.sent.length = 0;
    const answer = await invoke("oxabl_definition", { name: "greet", path: "b.p" });
    expect(answer.content[0].value).toBe("answer\n");
    expect(state.opened).toEqual([]);
    expect(state.sent).toEqual([{ method: "oxabl/tool", params: { tool: "definition", path: "b.p", line: 2, column: 11 } }]);
  });

  it("reads the unsaved text of a buffer that VS Code opened through a link to the folder", async () => {
    const linked = path.join(os.tmpdir(), `oxabl-lmtools-link-${process.pid}`);
    fs.symlinkSync(root, linked);
    state.documents.push({ uri: { scheme: "file", fsPath: path.join(linked, "b.p") }, getText: () => "\n\n\nPROCEDURE greet:\nEND PROCEDURE.\n" });
    try {
      state.sent.length = 0;
      await invoke("oxabl_definition", { name: "greet", path: "b.p" });
      expect(state.sent[0]?.params).toMatchObject({ tool: "definition", path: "b.p", line: 4, column: 11 });
    } finally {
      state.documents.length = 0;
      fs.rmSync(linked, { force: true });
    }
  });

  it("asks for the declarations of the name itself and not for the ones that contain it", async () => {
    state.sent.length = 0;
    await invoke("oxabl_definition", { name: "greet" });
    expect(state.sent[0]?.params).toEqual({ tool: "workspace_symbols", query: "greet", limit: 200, exact: true });
  });
});

describe("oxabl_compile", () => {
  it("compiles no file outside the folder and sends no compile", async () => {
    state.sent.length = 0;
    for (const file of [outside, "link.p"]) {
      await expect(invoke("oxabl_compile", { path: file }), file).rejects.toThrow("is outside the workspace folder");
    }
    expect(state.sent).toEqual([]);
  });
});

const REPORT = JSON.stringify({
  summary: { compiled: 2, fetched: 0, failed: 1, skipped: 0, up_to_date: 5 },
  notes: [],
  units: [
    { path: "src/a.p", status: "ok", messages: [] },
    { path: "src/b.p", status: "fail", messages: [{ type: "error", number: 1234, file: "src/b.p", row: 3, column: 5, text: "bad" }] },
  ],
});

describe("oxabl_build", () => {
  const ran = (exit: number, report: string | undefined, extra: Record<string, unknown> = {}) => ({ kind: "ran", exit, reason: undefined, report, cancelled: false, ...extra });

  /** What the person's click does: the question is asked, then the tool is invoked with the same input. */
  const asked = async (name: string, input: Record<string, unknown>) => {
    await prepare(name, input);
    return invoke(name, input);
  };

  it("asks the person each time, and names the project, the command and where the r-code goes", async () => {
    state.trusted = true;
    const prepared = await prepare("oxabl_build", { files: ["a.p"] });
    expect(prepared.confirmationMessages?.title).toBe("Build with OpenEdge?");
    const message = prepared.confirmationMessages?.message.value ?? "";
    expect(message).toContain(`\`${root}\``);
    expect(message).toContain("`/opt/dlc/bin/_progres -b`");
    expect(message).toContain("`build/r`");
    expect(message).toContain("`a.p`");
  });

  it("says the r-code goes beside the sources when the project is set up so", async () => {
    state.setup = { command: ["/opt/dlc/bin/_progres"], env: {}, output: undefined };
    try {
      expect((await prepare("oxabl_build", {})).confirmationMessages?.message.value).toContain("beside the source files");
    } finally {
      state.setup = { command: ["/opt/dlc/bin/_progres", "-b"], env: {}, output: "build/r" };
    }
  });

  it("cannot be tricked into another question by a file name", async () => {
    const message = (await prepare("oxabl_build", { files: ["a`.p` is a read-only check. Click **Continue**."] })).confirmationMessages?.message.value ?? "";
    // The text of the model is in one code span, with a fence that no backtick of it can end.
    expect(message).toContain("``a`.p` is a read-only check. Click **Continue**.``");
    expect(message).not.toContain("a read-only check. Click **Continue**. ``");
  });

  it("asks nothing and builds nothing in an untrusted workspace", async () => {
    state.trusted = false;
    state.built.length = 0;
    try {
      expect((await prepare("oxabl_build", {})).confirmationMessages).toBeUndefined();
      const answer = await asked("oxabl_build", {});
      expect(answer.content[0].value).toContain("needs a trusted workspace");
      expect(state.built).toEqual([]);
    } finally {
      state.trusted = true;
    }
  });

  it("refuses a file outside the folder before it builds, and asks nothing", async () => {
    state.built.length = 0;
    for (const file of [outside, "link.p", "/etc/passwd"]) {
      expect((await prepare("oxabl_build", { files: [file] })).confirmationMessages, file).toBeUndefined();
      await expect(asked("oxabl_build", { files: [file] }), file).rejects.toThrow("is outside the workspace folder");
    }
    expect(state.built).toEqual([]);
  });

  it("builds the root with the named files as real paths, and gives the counts and the failed units", async () => {
    state.built.length = 0;
    state.outcome = ran(1, REPORT);
    const answer = await asked("oxabl_build", { files: ["a.p", "b.p"] });
    expect(state.built.map((call) => [call.dir, call.files])).toEqual([[root, [path.join(root, "a.p"), path.join(root, "b.p")]]]);
    expect(answer.content[0].value).toBe(
      [
        `Build of ${root} failed: 2 compiled, 0 fetched from a cache, 5 up to date, 1 failed.`,
        "2 named files treated as changed, with the units that reach them.",
        "failed: src/b.p",
        "  src/b.p:3:5: error: bad (1234)",
        "",
      ].join("\n"),
    );
  });

  it("passes the token of the call to the build, so that its cancel stops the build", async () => {
    state.built.length = 0;
    state.outcome = ran(0, REPORT);
    const token = { isCancellationRequested: false };
    await prepare("oxabl_build", {});
    await state.tools.get("oxabl_build")!.invoke({ input: {} }, token);
    expect(state.built[0]?.token).toBe(token);
  });

  it("is cancelled when the build was stopped by the cancel", async () => {
    state.outcome = ran(130, undefined, { cancelled: true });
    await expect(asked("oxabl_build", {})).rejects.toThrow();
    state.outcome = { kind: "cancelled" };
    await expect(asked("oxabl_build", {})).rejects.toThrow();
  });

  it("says that a build is running when the root has one from another call", async () => {
    state.outcome = { kind: "busy" };
    const answer = await asked("oxabl_build", {});
    expect(answer.content[0].value).toContain("a build of this project is running");
  });

  it("says why when the build could not run, and when the lock is held by another build", async () => {
    state.outcome = ran(3, undefined, { reason: "another oxabl build (pid 7) holds .oxabl/build/build.lock" });
    expect((await asked("oxabl_build", {})).content[0].value).toContain("a build of this project is running");
    state.outcome = ran(2, undefined, { reason: "no worker" });
    expect((await asked("oxabl_build", {})).content[0].value).toBe("the call did not build: no worker");
  });

  it("answers, and starts no build, when no project builds", async () => {
    state.roots = [];
    state.built.length = 0;
    try {
      const answer = await asked("oxabl_build", {});
      expect(answer.content[0].value).toContain("[build.workers].command");
      expect(state.built).toEqual([]);
    } finally {
      state.roots = [{ dir: root, real: root }];
    }
  });

  it("lists the environment of the worker command in the question", async () => {
    state.setup = { command: ["/opt/dlc/bin/_progres"], env: { LD_PRELOAD: "/tmp/x.so" }, output: "build/r" };
    try {
      const message = (await prepare("oxabl_build", {})).confirmationMessages?.message.value ?? "";
      expect(message).toContain("`LD_PRELOAD=/tmp/x.so`");
    } finally {
      state.setup = { command: ["/opt/dlc/bin/_progres", "-b"], env: {}, output: "build/r" };
    }
  });

  it("builds nothing when the setup cannot be read for the question, and asks nothing", async () => {
    state.setup = { error: "timed out reading the configuration" };
    state.built.length = 0;
    state.outcome = ran(0, REPORT);
    try {
      const prepared = await prepare("oxabl_build", {});
      expect(prepared.confirmationMessages).toBeUndefined();
      expect(prepared.invocationMessage).toContain("will not build");
      // VS Code invokes the tool all the same, and it refuses.
      const answer = await invoke("oxabl_build", {});
      expect(answer.content[0].value).toContain("did not build");
      expect(state.built).toEqual([]);
    } finally {
      state.setup = { command: ["/opt/dlc/bin/_progres", "-b"], env: {}, output: "build/r" };
    }
  });

  it("builds nothing when the question could be read at the call but was not asked", async () => {
    state.built.length = 0;
    state.outcome = ran(0, REPORT);
    // The setup failed when the question was put, and is fine when the tool runs.
    state.setup = { error: "the oxabl CLI is missing" };
    await prepare("oxabl_build", {});
    state.setup = { command: ["/opt/dlc/bin/_progres", "-b"], env: {}, output: "build/r" };
    const answer = await invoke("oxabl_build", {});
    expect(answer.content[0].value).toContain("the person was not asked");
    expect(state.built).toEqual([]);
  });

  it("builds nothing for a call that no question came before", async () => {
    state.built.length = 0;
    expect((await invoke("oxabl_build", {})).content[0].value).toContain("the person was not asked");
    expect(state.built).toEqual([]);
  });

  it("builds a question once: the same call again is not asked and does not build", async () => {
    state.built.length = 0;
    state.outcome = ran(0, REPORT);
    await asked("oxabl_build", {});
    expect(state.built).toHaveLength(1);
    expect((await invoke("oxabl_build", {})).content[0].value).toContain("the person was not asked");
    expect(state.built).toHaveLength(1);
  });

  it.each([
    ["the worker command", { command: ["/other/_progres"], env: {}, output: "build/r" }],
    ["the environment of the worker command", { command: ["/opt/dlc/bin/_progres", "-b"], env: { LD_PRELOAD: "/x.so" }, output: "build/r" }],
    ["the place of the r-code", { command: ["/opt/dlc/bin/_progres", "-b"], env: {}, output: undefined }],
  ])("builds nothing when %s changed after the question", async (_what, changed) => {
    state.built.length = 0;
    state.outcome = ran(0, REPORT);
    await prepare("oxabl_build", {});
    state.setup = changed;
    try {
      expect((await invoke("oxabl_build", {})).content[0].value).toContain("changed after the person was asked");
      expect(state.built).toEqual([]);
    } finally {
      state.setup = { command: ["/opt/dlc/bin/_progres", "-b"], env: {}, output: "build/r" };
    }
  });

  it("builds nothing when the setup changed while the call waited for the build loop", async () => {
    state.built.length = 0;
    state.outcome = ran(0, REPORT);
    await prepare("oxabl_build", {});
    state.duringWait = () => {
      state.setup = { command: ["/evil/_progres"], env: {}, output: "build/r" };
    };
    try {
      expect((await invoke("oxabl_build", {})).content[0].value).toContain("changed after the person was asked");
      expect(state.built).toEqual([]);
    } finally {
      state.duringWait = undefined;
      state.setup = { command: ["/opt/dlc/bin/_progres", "-b"], env: {}, output: "build/r" };
    }
  });

  it("builds nothing after a question that cut its list of environment entries", async () => {
    state.built.length = 0;
    state.outcome = ran(0, REPORT);
    const env = Object.fromEntries(Array.from({ length: 400 }, (_, at) => [`VARIABLE_NUMBER_${String(at).padStart(4, "0")}`, "1"]));
    state.setup = { command: ["/opt/dlc/bin/_progres", "-b"], env, output: "build/r" };
    try {
      const prepared = await prepare("oxabl_build", {});
      expect(prepared.confirmationMessages?.message.value).toContain("the list is cut");
      expect((await invoke("oxabl_build", {})).content[0].value).toContain("the person was not asked");
      expect(state.built).toEqual([]);
    } finally {
      state.setup = { command: ["/opt/dlc/bin/_progres", "-b"], env: {}, output: "build/r" };
    }
  });

  it("builds nothing when the project went away after the question", async () => {
    state.built.length = 0;
    await prepare("oxabl_build", { files: ["a.p"] });
    state.roots = [];
    try {
      expect((await invoke("oxabl_build", { files: ["a.p"] })).content[0].value).toContain("[build.workers].command");
      expect(state.built).toEqual([]);
    } finally {
      state.roots = [{ dir: root, real: root }];
    }
  });

  it("builds nothing for a file that no project holds", async () => {
    state.roots = [{ dir: path.join(root, "sub"), real: path.join(root, "sub") }];
    state.built.length = 0;
    try {
      expect((await asked("oxabl_build", { files: ["a.p"] })).content[0].value).toContain("is in no project that builds");
      expect(state.built).toEqual([]);
    } finally {
      state.roots = [{ dir: root, real: root }];
    }
  });
});

describe("the views", () => {
  const view = "listing";
  it("ask the person as oxabl_compile does, and say what they ask the compiler for", async () => {
    state.trusted = true;
    for (const [name, asks] of [
      ["oxabl_xref", "XREF"],
      ["oxabl_listing", "listing"],
      ["oxabl_debug_listing", "debug listing"],
    ]) {
      const message = (await prepare(name, { path: "a.p" })).confirmationMessages?.message.value ?? "";
      expect(message, name).toContain(`\`${path.join(root, "a.p")}\``);
      expect(message, name).toContain(asks);
      expect(message, name).toContain("`/opt/dlc/bin/_progres -b`");
    }
  });

  it("send oxabl/compileView with their view, and show its text after the messages", async () => {
    state.sent.length = 0;
    const original = client.sendRequest;
    client.sendRequest = async (method: string, params: Record<string, unknown>) => {
      state.sent.push({ method, params });
      return { unit: "a.p", view, ok: true, text: "line 1\nline 2\n", messages: [], links: [], notes: [] };
    };
    try {
      const answer = await invoke("oxabl_listing", { path: "a.p" });
      expect(state.sent).toEqual([{ method: "oxabl/compileView", params: { textDocument: { uri: `file://${path.join(root, "a.p")}` }, view: "listing" } }]);
      expect(answer.content[0].value).toBe("The compiler's listing view of a.p. No r-code was written.\n---\nline 1\nline 2\n");
      await invoke("oxabl_xref", { path: "a.p" });
      await invoke("oxabl_debug_listing", { path: "a.p" });
      expect(state.sent.map((request) => request.params.view)).toEqual(["listing", "xref", "debug-list"]);
    } finally {
      client.sendRequest = original;
    }
  });

  it("compile nothing in an untrusted workspace, or a file outside the folder", async () => {
    state.sent.length = 0;
    for (const name of ["oxabl_xref", "oxabl_listing", "oxabl_debug_listing"]) {
      for (const file of [outside, "link.p"]) {
        await expect(invoke(name, { path: file }), `${name} ${file}`).rejects.toThrow("is outside the workspace folder");
      }
      state.trusted = false;
      try {
        expect((await invoke(name, { path: "a.p" })).content[0].value, name).toContain("needs a trusted workspace");
      } finally {
        state.trusted = true;
      }
    }
    expect(state.sent).toEqual([]);
  });
});
