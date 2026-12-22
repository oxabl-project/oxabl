// What `TransactionView` leaves on screen. `vscode` is replaced by a stand-in
// that records the decorations and the status bar; the code under test is the
// real `transactionView.ts`.

import { describe, expect, it, vi } from "vitest";

const state = vi.hoisted(() => ({
  closed: [] as ((document: unknown) => void)[],
  editors: [] as unknown[],
  status: false,
}));

vi.mock("vscode", () => {
  const disposable = { dispose() {} };
  const ignored = () => disposable;
  return {
    Range: class {},
    Position: class {},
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
    OverviewRulerLane: { Left: 1 },
    TreeItemCollapsibleState: {},
    commands: { registerCommand: ignored, executeCommand: async () => {} },
    languages: { onDidChangeDiagnostics: ignored },
    window: {
      get visibleTextEditors() {
        return state.editors;
      },
      get activeTextEditor() {
        return state.editors[0];
      },
      createTextEditorDecorationType: () => ({ dispose() {} }),
      createStatusBarItem: () => ({
        show: () => (state.status = true),
        hide: () => (state.status = false),
        dispose() {},
      }),
      createTreeView: () => ({ dispose() {} }),
      onDidChangeActiveTextEditor: ignored,
      onDidChangeVisibleTextEditors: ignored,
      onDidChangeTextEditorSelection: ignored,
    },
    workspace: {
      getConfiguration: () => ({ get: (_: string, fallback: unknown) => fallback }),
      onDidChangeConfiguration: ignored,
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
});
