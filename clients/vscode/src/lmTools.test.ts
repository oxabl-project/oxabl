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
import { TOOLS } from "./lmToolsModel";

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
  root = fs.realpathSync(fs.mkdtempSync(path.join(os.tmpdir(), "oxabl-lmtools-")));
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
    const prepared = await prepare("oxabl_build", { path: "a.p" });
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
      const message = (await prepare("oxabl_build", { path: "a.p" })).confirmationMessages?.message.value ?? "";
      expect(message).toContain("`/opt/ci/_progres -pf ci.pf`");
      expect(message).not.toContain("/opt/dlc/bin/_progres");
    } finally {
      state.command = { command: ["/opt/dlc/bin/_progres", "-b"] };
    }
  });

  it("asks the server and runs nothing else: the question reads no configuration with the CLI", async () => {
    state.trusted = true;
    state.sent.length = 0;
    await prepare("oxabl_build", { path: "a.p" });
    expect(state.sent.map((request) => request.method)).toEqual(["oxabl/compileCommand"]);
  });

  it("says no command is known when the server does not answer with one", async () => {
    state.trusted = true;
    state.command = { command: [] };
    try {
      const message = (await prepare("oxabl_build", { path: "a.p" })).confirmationMessages?.message.value ?? "";
      expect(message).toContain("the server could not say");
    } finally {
      state.command = { command: ["/opt/dlc/bin/_progres", "-b"] };
    }
  });

  it("sends no request in an untrusted workspace, or for a file outside the folder", async () => {
    state.sent.length = 0;
    state.trusted = false;
    await prepare("oxabl_build", { path: "a.p" });
    state.trusted = true;
    await prepare("oxabl_build", { path: outside });
    expect(state.sent).toEqual([]);
  });

  it("asks nothing before any other tool", async () => {
    for (const name of TOOLS.filter((tool) => tool !== "oxabl_build")) {
      const prepared = await prepare(name, { path: "a.p", table: "customer", name: "x" });
      expect(prepared.confirmationMessages, name).toBeUndefined();
    }
  });

  it("asks nothing for a compile that is refused: an untrusted workspace, or a file outside the folder", async () => {
    state.trusted = false;
    expect((await prepare("oxabl_build", { path: "a.p" })).confirmationMessages).toBeUndefined();
    state.trusted = true;
    const refused = await prepare("oxabl_build", { path: outside });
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

describe("oxabl_build", () => {
  it("compiles no file outside the folder and sends no compile", async () => {
    state.sent.length = 0;
    for (const file of [outside, "link.p"]) {
      await expect(invoke("oxabl_build", { path: file }), file).rejects.toThrow("is outside the workspace folder");
    }
    expect(state.sent).toEqual([]);
  });
});
