// What `TransactionView` leaves on screen. `vscode` is replaced by a stand-in
// that records the decorations and the status bar; the code under test is the
// real `transactionView.ts`.

import { describe, expect, it, vi } from "vitest";

const state = vi.hoisted(() => ({
  closed: [] as ((document: unknown) => void)[],
  editors: [] as unknown[],
  status: false,
  commands: new Map<string, () => Promise<void>>(),
  messages: [] as string[],
  shown: [] as [string, { line: number; character: number }][],
  diagnostics: [] as ((event: unknown) => void)[],
  selections: [] as ((event: unknown) => void)[],
  edits: [] as ((event: unknown) => void)[],
  saves: [] as ((event: unknown) => void)[],
}));

vi.mock("vscode", () => {
  const disposable = { dispose() {} };
  const ignored = () => disposable;
  const heard = (listeners: ((event: unknown) => void)[]) => (listener: (event: unknown) => void) => {
    listeners.push(listener);
    return disposable;
  };
  return {
    Range: class {
      constructor(public start: unknown) {}
    },
    Position: class {
      constructor(
        public line: number,
        public character: number,
      ) {}
    },
    TextEditorRevealType: {},
    MarkdownString: class {
      constructor(public value: string) {}
    },
    ThemeColor: class {},
    ThemeIcon: class {},
    EventEmitter: class {
      event = ignored;
      fire() {}
      dispose() {}
    },
    Uri: { parse: (value: string) => ({ toString: () => value }) },
    StatusBarAlignment: { Right: 2 },
    TextDocumentSaveReason: { Manual: 1, AfterDelay: 2 },
    OverviewRulerLane: { Left: 1 },
    TreeItemCollapsibleState: {},
    commands: {
      registerCommand: (name: string, run: () => Promise<void>) => {
        state.commands.set(name, run);
        return disposable;
      },
      executeCommand: async () => {},
    },
    languages: { onDidChangeDiagnostics: heard(state.diagnostics) },
    window: {
      get visibleTextEditors() {
        return state.editors;
      },
      get activeTextEditor() {
        return state.editors[0];
      },
      createTextEditorDecorationType: (options: unknown) => ({ options, dispose() {} }),
      createStatusBarItem: () => ({
        show: () => (state.status = true),
        hide: () => (state.status = false),
        dispose() {},
      }),
      createTreeView: () => ({ dispose() {} }),
      showInformationMessage: async (message: string) => void state.messages.push(message),
      showTextDocument: async (
        uri: { toString(): string },
        options: { selection: { start: { line: number; character: number } } },
      ) => {
        const { line, character } = options.selection.start;
        state.shown.push([uri.toString(), { line, character }]);
        return { selection: options.selection, revealRange() {} };
      },
      onDidChangeActiveTextEditor: ignored,
      onDidChangeVisibleTextEditors: ignored,
      onDidChangeTextEditorSelection: heard(state.selections),
    },
    workspace: {
      getConfiguration: () => ({ get: (_: string, fallback: unknown) => fallback }),
      onDidChangeConfiguration: ignored,
      onDidChangeTextDocument: heard(state.edits),
      onWillSaveTextDocument: heard(state.saves),
      onDidCloseTextDocument: (listener: (document: unknown) => void) => {
        state.closed.push(listener);
        return disposable;
      },
    },
  };
});

import { TransactionView } from "./transactionView";

const at = (line: number, character: number) => ({ line, character });
const lines = { start: at(0, 0), end: at(2, 4) };

const answer = {
  blocks: [
    {
      kind: "explicit",
      range: lines,
      headRange: { start: at(0, 0), end: at(0, 15) },
      excludedRanges: [],
      label: "DO TRANSACTION",
      reason: "",
      inTransaction: true,
      causeRange: null,
      parent: null,
      locks: [],
      buffer: null,
      table: null,
    },
  ],
  unknownScopes: [],
  incomplete: null,
};

const client = {
  isRunning: () => true,
  code2ProtocolConverter: { asUri: (uri: { toString(): string }) => uri.toString() },
  sendRequest: async () => answer,
};

describe("TransactionView", () => {
  it("clears its marks and its status when the document of an editor closes", async () => {
    const document = { languageId: "abl", uri: { scheme: "file", toString: () => "file:///a.p" } };
    const painted = new Map<unknown, unknown[]>();
    state.editors = [
      {
        document,
        selection: { active: at(1, 0) },
        setDecorations: (type: unknown, ranges: unknown[]) => painted.set(type, ranges),
      },
    ];
    const marked = () => [...painted.values()].some((ranges) => ranges.length > 0);
    const view = new TransactionView(() => client as never, { debug() {} } as never);

    view.serverStarted();
    await vi.waitFor(() => expect(marked()).toBe(true));
    expect(state.status).toBe(true);

    // A change of the language mode closes the document and keeps its editor.
    for (const close of state.closed) {
      close(document);
    }
    expect(marked()).toBe(false);
    expect(state.status).toBe(false);
  });

  it("opens the include of the cause, and says why when there is no place", async () => {
    const document = { languageId: "abl", uri: { scheme: "file", toString: () => "file:///a.p" } };
    const editor = { document, selection: { active: at(1, 0) }, setDecorations() {} };
    state.editors = [editor];
    const causeFile = { uri: "file:///upd.i", range: { start: at(4, 2), end: at(4, 6) } };
    const block = { ...answer.blocks[0], kind: "implicit", causeFile };
    const sendRequest = async () => ({ ...answer, blocks: [block] });
    state.status = false;
    const view = new TransactionView(() => ({ ...client, sendRequest }) as never, { debug() {} } as never);
    const run = (name: string) => state.commands.get(name)!();

    await run("oxabl.goToTransactionStart");
    expect(state.messages).toEqual(["oxabl has no transaction view of this file."]);

    view.serverStarted();
    await vi.waitFor(() => expect(state.status).toBe(true));
    await run("oxabl.goToTransactionCause");
    await run("oxabl.goToTransactionStart");
    expect(state.shown).toEqual([
      ["file:///upd.i", at(4, 2)],
      ["file:///a.p", at(0, 0)],
    ]);

    editor.selection.active = at(9, 0);
    await run("oxabl.goToTransactionStart");
    expect(state.messages.at(-1)).toContain("No transaction at the cursor.");
    expect(state.shown).toHaveLength(2);
  });

  it("marks the header of a transaction that an edit began, until the cursor leaves or a save", async () => {
    for (const listeners of [state.diagnostics, state.selections, state.edits, state.saves]) {
      listeners.length = 0;
    }
    const uri = { scheme: "file", toString: () => "file:///a.p" };
    const document = { languageId: "abl", uri, version: 1 };
    // The mark of a new transaction is the decoration with a border.
    let marked: unknown[] = [];
    const editor = {
      document,
      selection: { active: at(1, 0) },
      setDecorations: (type: { options: { borderStyle?: string } }, ranges: unknown[]) => {
        if (type.options.borderStyle) {
          marked = ranges;
        }
      },
    };
    state.editors = [editor];
    let blocks: unknown[] = [];
    let waiting = 0;
    let stale = false;
    const sendRequest = async () => {
      waiting++;
      // An edit arrives while the server answers.
      document.version += stale ? 1 : 0;
      return { ...answer, blocks };
    };
    const view = new TransactionView(() => ({ ...client, sendRequest }) as never, { debug() {} } as never);
    const analysed = async () => {
      const asked = waiting;
      state.diagnostics.forEach((listener) => listener({ uris: [uri] }));
      await vi.waitFor(() => expect(waiting).toBeGreaterThan(asked));
      await new Promise((r) => setImmediate(r));
    };
    const type = (line = 1, text = "x") => {
      document.version++;
      const contentChanges = [{ range: { start: at(line, 0), end: at(line, 0) }, text }];
      state.edits.forEach((listener) => listener({ document, contentChanges }));
    };
    const moveTo = (line: number) => {
      editor.selection.active = at(line, 0);
      state.selections.forEach((listener) => listener({ textEditor: editor, selections: [editor.selection] }));
    };
    const save = (reason: number) => state.saves.forEach((listener) => listener({ document, reason }));
    const begin = async () => {
      blocks = [];
      type();
      await analysed();
      blocks = answer.blocks;
      type();
      await analysed();
    };

    await analysed();
    await begin();
    expect(marked).toHaveLength(1);
    moveTo(9);
    expect(marked).toEqual([]);

    moveTo(1);
    await begin();
    save(2);
    expect(marked).toHaveLength(1);
    save(1);
    expect(marked).toEqual([]);

    // A pasted block is new text, not a block that became a transaction.
    blocks = [];
    type();
    await analysed();
    blocks = answer.blocks;
    type(0, "DO TRANSACTION:\n");
    await analysed();
    expect(marked).toEqual([]);

    // An answer that an edit overtook is not compared.
    blocks = [];
    type();
    await analysed();
    blocks = answer.blocks;
    stale = true;
    await analysed();
    expect(marked).toEqual([]);
    view.dispose();
  });
});
