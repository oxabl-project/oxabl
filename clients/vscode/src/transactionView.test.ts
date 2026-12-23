// What `TransactionView` leaves on screen. `vscode` is replaced by a stand-in
// that records the decorations and the status bar; the code under test is the
// real `transactionView.ts`.

import { describe, expect, it, vi } from "vitest";

const state = vi.hoisted(() => ({
  closed: [] as ((document: unknown) => void)[],
  editors: [] as unknown[],
  status: false,
  commands: new Map<string, (...args: unknown[]) => Promise<void>>(),
  messages: [] as string[],
  shown: [] as [string, { line: number; character: number }][],
  documents: [] as unknown[],
  diagnostics: [] as ((event: unknown) => void)[],
  selections: [] as ((event: unknown) => void)[],
  edits: [] as ((event: unknown) => void)[],
  saves: [] as ((event: unknown) => void)[],
  // The marks are off until a person turns them on.
  settings: { marks: "all" } as Record<string, unknown>,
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
      registerCommand: (name: string, run: (...args: unknown[]) => Promise<void>) => {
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
      get textDocuments() {
        return state.documents;
      },
      getConfiguration: () => ({ get: (key: string, fallback: unknown) => state.settings[key] ?? fallback }),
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

/**
 * A view of `a.p` in `count` editors, the first of them active. `server` is
 * what the next request answers.
 */
function harness(count = 1) {
  for (const listeners of [state.diagnostics, state.selections, state.edits, state.saves]) {
    listeners.length = 0;
  }
  state.messages.length = 0;
  state.shown.length = 0;
  state.documents = [];
  const uri = { scheme: "file", toString: () => "file:///a.p" };
  const document = { languageId: "abl", uri, version: 1 };
  const editors = Array.from({ length: count }, () => {
    // The mark of a new transaction is the decoration with a border.
    const editor = {
      document,
      selection: { active: at(1, 0) },
      marked: [] as unknown[],
      setDecorations: (type: { options: { borderStyle?: string } }, ranges: unknown[]) => {
        if (type.options.borderStyle) {
          editor.marked = ranges;
        }
      },
    };
    return editor;
  });
  state.editors = editors;
  const [active] = editors;
  const server = { blocks: [] as unknown[], asked: 0, overtaken: false };
  const sendRequest = async () => {
    server.asked++;
    // An edit arrives while the server answers.
    document.version += server.overtaken ? 1 : 0;
    return { ...answer, blocks: server.blocks };
  };
  const view = new TransactionView(() => ({ ...client, sendRequest }) as never, { debug() {} } as never);
  const analysed = async () => {
    const asked = server.asked;
    state.diagnostics.forEach((listener) => listener({ uris: [uri] }));
    await vi.waitFor(() => expect(server.asked).toBeGreaterThan(asked));
    await new Promise((r) => setImmediate(r));
  };
  const type = (line = 1, text = "x") => {
    document.version++;
    const contentChanges = [{ range: { start: at(line, 0), end: at(line, 0) }, text }];
    state.edits.forEach((listener) => listener({ document, contentChanges }));
  };
  return {
    view,
    uri,
    server,
    editors,
    analysed,
    type,
    marked: (editor = 0) => editors[editor].marked,
    moveTo(line: number) {
      active.selection.active = at(line, 0);
      state.selections.forEach((listener) => listener({ textEditor: active, selections: [active.selection] }));
    },
    save: (reason: number) => state.saves.forEach((listener) => listener({ document, reason })),
    /** An edit after which the block is a transaction that it was not before. */
    async begin() {
      server.blocks = [];
      type();
      await analysed();
      server.blocks = answer.blocks;
      type();
      await analysed();
    },
  };
}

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

  it("draws no mark and keeps the status when no setting turns the marks on", async () => {
    state.settings = {};
    try {
      const document = { languageId: "abl", uri: { scheme: "file", toString: () => "file:///a.p" } };
      const drawn: unknown[][] = [];
      state.editors = [
        {
          document,
          selection: { active: at(1, 0) },
          setDecorations: (_: unknown, ranges: unknown[]) => drawn.push(ranges),
        },
      ];
      state.status = false;
      const view = new TransactionView(() => client as never, { debug() {} } as never);
      view.serverStarted();
      await vi.waitFor(() => expect(state.status).toBe(true));
      expect(drawn.flat()).toEqual([]);
      view.dispose();

      const t = harness();
      await t.analysed();
      await t.begin();
      expect(t.marked()).toEqual([]);
      t.view.dispose();
    } finally {
      state.settings = { marks: "all" };
    }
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
    const t = harness();
    await t.analysed();
    await t.begin();
    expect(t.marked()).toHaveLength(1);
    t.moveTo(9);
    expect(t.marked()).toEqual([]);

    t.moveTo(1);
    await t.begin();
    t.save(2);
    expect(t.marked()).toHaveLength(1);
    t.save(1);
    expect(t.marked()).toEqual([]);

    // A pasted block is new text, not a block that became a transaction.
    t.server.blocks = [];
    t.type();
    await t.analysed();
    t.server.blocks = answer.blocks;
    t.type(0, "DO TRANSACTION:\n");
    await t.analysed();
    expect(t.marked()).toEqual([]);

    // An answer that an edit overtook is not compared.
    t.server.blocks = [];
    t.type();
    await t.analysed();
    t.server.blocks = answer.blocks;
    t.server.overtaken = true;
    await t.analysed();
    expect(t.marked()).toEqual([]);
    t.view.dispose();
  });

  it("removes the mark from every editor of the file when the active cursor leaves the block", async () => {
    const t = harness(2);
    await t.analysed();
    await t.begin();
    expect([t.marked(0).length, t.marked(1).length]).toEqual([1, 1]);
    t.moveTo(9);
    expect([t.marked(0), t.marked(1)]).toEqual([[], []]);
    t.view.dispose();
  });

  it("adds no mark for a transaction of the saved text when the save came before its answer", async () => {
    const t = harness();
    await t.analysed();
    const updateThenSave = async (reason: number) => {
      t.server.blocks = [];
      t.type();
      await t.analysed();
      t.type();
      t.save(reason);
      t.server.blocks = answer.blocks;
      await t.analysed();
    };

    await updateThenSave(1);
    expect(t.marked()).toEqual([]);
    // The saved text is what the next edit is compared with.
    await t.begin();
    expect(t.marked()).toHaveLength(1);

    // An auto save is not the person's.
    await updateThenSave(2);
    expect(t.marked()).toHaveLength(1);
    t.view.dispose();
  });

  it("goes nowhere by the ranges of a text that an edit replaced", async () => {
    const t = harness();
    t.server.blocks = answer.blocks;
    await t.analysed();
    const toStart = () => state.commands.get("oxabl.goToTransactionStart")!();
    // The status bar and the tree go through this command.
    const toHeader = () => state.commands.get("oxabl.transactions.reveal")!(t.uri, at(0, 0));

    t.type(0, "\n\n");
    await toStart();
    await toHeader();
    expect(state.shown).toEqual([]);
    expect(state.messages).toHaveLength(2);
    expect(state.messages[0]).toContain("has not analysed the last edit");

    await t.analysed();
    await toStart();
    await toHeader();
    expect(state.shown).toHaveLength(2);

    // An answer that an edit overtook is of an older text too.
    t.server.overtaken = true;
    await t.analysed();
    await toStart();
    expect(state.shown).toHaveLength(2);
    t.view.dispose();
  });

  it("goes into no include that has unsaved changes", async () => {
    const t = harness();
    const causeFile = { uri: "file:///upd.i", range: { start: at(4, 2), end: at(4, 6) } };
    t.server.blocks = [{ ...answer.blocks[0], kind: "implicit", causeFile }];
    await t.analysed();
    const include = { uri: { toString: () => "file:///upd.i" }, isDirty: true };
    state.documents = [include];
    const toCause = () => state.commands.get("oxabl.goToTransactionCause")!();

    await toCause();
    expect(state.shown).toEqual([]);
    expect(state.messages.at(-1)).toContain("upd.i has unsaved changes");

    include.isDirty = false;
    await toCause();
    expect(state.shown).toEqual([["file:///upd.i", at(4, 2)]]);
    t.view.dispose();
  });
});
