import * as vscode from "vscode";
import type { LanguageClient } from "vscode-languageclient/node";

import type { Pos, Region } from "./regionStore";
import { NewTransactions } from "./transactionBeginnings";
import {
  type Answer,
  type BarColor,
  type Destination,
  type Marks,
  type TreeNode,
  barsByLine,
  destinationAt,
  hoversOf,
  statusAt,
  treeOf,
} from "./transactionModel";

const METHOD = "oxabl/transactionBlocks";
const NOT_YET = "oxabl has not analysed the last edit of this file. Run the command again in a moment.";
const VIEW = "oxabl.transactions";
const REVEAL = "oxabl.transactions.reveal";
const GO_TO: Record<Destination, string> = {
  start: "oxabl.goToTransactionStart",
  cause: "oxabl.goToTransactionCause",
};
/** The server's answer for a text that an edit replaced; new diagnostics follow. */
const CONTENT_MODIFIED = -32801;
/** A glyph margin is about one character wide; deeper levels are not drawn. */
const MAX_BARS = 5;

const COLORS: Record<"light" | "dark", Record<BarColor, string>> = {
  light: { transaction: "#b35900", unknown: "#767676", scope: "#0066cc", tempScope: "#267f5e" },
  dark: { transaction: "#d18616", unknown: "#9a9a9a", scope: "#3794ff", tempScope: "#4ec9b0" },
};

const THEME_COLORS: Record<BarColor, string> = {
  transaction: "charts.orange",
  unknown: "disabledForeground",
  scope: "charts.blue",
  tempScope: "charts.green",
};

const settings = () => vscode.workspace.getConfiguration("oxabl.transactionView");
const marks = () => settings().get<Marks>("marks", "off");
const marksNew = () => marks() !== "off" && settings().get("markNewTransactions", true);

const shows = (document: vscode.TextDocument) => document.languageId === "abl" && document.uri.scheme === "file";

const range = (r: Region) => new vscode.Range(r.start.line, r.start.character, r.end.line, r.end.character);

/** One full-height bar for each level, dashed for an unknown block. */
function barsIcon(bars: BarColor[], colors: Record<BarColor, string>): vscode.Uri {
  const marksOfBars = bars.map((bar, level) => {
    const x = 2 + level * 3;
    const dashes = bar === "unknown" ? " stroke-dasharray='4 2'" : "";
    return `<line x1='${x}' y1='0' x2='${x}' y2='16' stroke='${colors[bar]}' stroke-width='2'${dashes}/>`;
  });
  const svg =
    "<svg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 16 16' width='16' height='16' preserveAspectRatio='none'>" +
    `${marksOfBars.join("")}</svg>`;
  return vscode.Uri.parse(`data:image/svg+xml;base64,${Buffer.from(svg).toString("base64")}`);
}

/**
 * The transaction view (docs/design/transaction-view.md): bars in the gutter
 * and marks in the overview ruler, a hover, the transaction at the cursor in
 * the status bar and a tree. Nothing here puts text in a line. The answer of a
 * file is asked for when its diagnostics change and when the person switches
 * to it; a cursor move reads the last one.
 */
export class TransactionView implements vscode.Disposable, vscode.TreeDataProvider<TreeNode> {
  /** The last answer of each open file, by URI. */
  private readonly answers = new Map<string, Answer>();
  /** The files whose last answer is of the text as it is now. */
  private readonly current = new Set<string>();
  /** The newest request of each URI: an older answer that arrives late is dropped. */
  private readonly requested = new Map<string, number>();
  private requests = 0;
  private readonly news = new Map<string, NewTransactions>();
  private readonly begun = vscode.window.createTextEditorDecorationType({
    backgroundColor: new vscode.ThemeColor("editor.wordHighlightStrongBackground"),
    borderColor: new vscode.ThemeColor(THEME_COLORS.transaction),
    borderStyle: "solid",
    borderWidth: "1px",
  });
  private readonly bars = new Map<string, vscode.TextEditorDecorationType>();
  private readonly ruler: Record<"transaction" | "unknown", vscode.TextEditorDecorationType>;
  private readonly hovers = vscode.window.createTextEditorDecorationType({});
  private readonly status: vscode.StatusBarItem;
  private readonly changed = new vscode.EventEmitter<void>();
  readonly onDidChangeTreeData = this.changed.event;
  private readonly tree: vscode.TreeView<TreeNode>;
  private readonly subscriptions: vscode.Disposable[];

  constructor(
    private readonly clientFor: (uri: vscode.Uri) => LanguageClient | undefined,
    private readonly log: vscode.LogOutputChannel,
  ) {
    const ruler = (color: BarColor) =>
      vscode.window.createTextEditorDecorationType({
        overviewRulerColor: new vscode.ThemeColor(THEME_COLORS[color]),
        overviewRulerLane: vscode.OverviewRulerLane.Left,
      });
    this.ruler = { transaction: ruler("transaction"), unknown: ruler("unknown") };
    this.status = vscode.window.createStatusBarItem("oxabl.transaction", vscode.StatusBarAlignment.Right, 100);
    this.status.name = "oxabl: Transaction at the Cursor";
    this.tree = vscode.window.createTreeView(VIEW, { treeDataProvider: this, showCollapseAll: true });
    this.subscriptions = [
      this.ruler.transaction,
      this.ruler.unknown,
      this.hovers,
      this.begun,
      this.status,
      this.changed,
      this.tree,
      // The status bar and the tree.
      vscode.commands.registerCommand(REVEAL, (uri: vscode.Uri, at: Pos) =>
        this.current.has(uri.toString()) ? this.reveal(uri, at) : void vscode.window.showInformationMessage(NOT_YET),
      ),
      vscode.commands.registerCommand(GO_TO.start, () => this.goTo("start")),
      vscode.commands.registerCommand(GO_TO.cause, () => this.goTo("cause")),
      vscode.languages.onDidChangeDiagnostics((event) => {
        const stale = new Set(event.uris.map((uri) => uri.toString()));
        this.refreshVisible((document) => stale.has(document.uri.toString()));
      }),
      vscode.window.onDidChangeActiveTextEditor((editor) => {
        this.showActive();
        if (editor) {
          void this.refresh(editor.document);
        }
      }),
      vscode.window.onDidChangeVisibleTextEditors(() => {
        this.paintAll();
        this.refreshVisible((document) => !this.answers.has(document.uri.toString()));
      }),
      vscode.window.onDidChangeTextEditorSelection((event) => {
        if (event.textEditor === vscode.window.activeTextEditor) {
          this.showStatus();
          const key = event.textEditor.document.uri.toString();
          if (this.news.get(key)?.cursor(event.selections[0].active)) {
            this.paintDocument(key);
          }
        }
      }),
      vscode.workspace.onDidChangeTextDocument(({ document, contentChanges, reason }) => {
        if (contentChanges.length > 0) {
          const key = document.uri.toString();
          this.current.delete(key);
          // A reason is an undo or a redo.
          this.news.get(key)?.edit({ changes: contentChanges, reverts: reason !== undefined });
        }
      }),
      vscode.workspace.onWillSaveTextDocument(({ document, reason }) => {
        const key = document.uri.toString();
        if (reason === vscode.TextDocumentSaveReason.Manual && this.news.get(key)?.save()) {
          this.paintDocument(key);
        }
      }),
      vscode.workspace.onDidCloseTextDocument((document) => {
        this.forget(document.uri.toString());
        // A change of the language mode closes the document and keeps its editor.
        this.paintAll();
        this.showActive();
      }),
      vscode.workspace.onDidChangeConfiguration((event) => {
        if (event.affectsConfiguration("oxabl.transactionView")) {
          this.paintAll();
        }
      }),
    ];
  }

  /** A client started: ask for the files on screen. */
  serverStarted(): void {
    this.refreshVisible(() => true);
  }

  /** Forget the answers of the documents that `serves` accepts: their client stopped. */
  reset(serves: (uri: vscode.Uri) => boolean): void {
    for (const key of [...this.answers.keys(), ...this.requested.keys()]) {
      if (serves(vscode.Uri.parse(key))) {
        this.forget(key);
      }
    }
    this.paintAll();
    this.showActive();
  }

  getTreeItem(node: TreeNode): vscode.TreeItem {
    const state = node.children.length
      ? vscode.TreeItemCollapsibleState.Expanded
      : vscode.TreeItemCollapsibleState.None;
    const item = new vscode.TreeItem(node.label, state);
    item.description = node.description;
    item.tooltip = new vscode.MarkdownString(node.tooltip);
    item.iconPath = new vscode.ThemeIcon("circle-filled", new vscode.ThemeColor(THEME_COLORS[node.color]));
    const uri = vscode.window.activeTextEditor?.document.uri;
    if (node.header && uri) {
      item.command = { command: REVEAL, title: "Go to the Header", arguments: [uri, node.header] };
    }
    return item;
  }

  getChildren(node?: TreeNode): TreeNode[] {
    if (node) {
      return node.children;
    }
    const answer = this.activeAnswer();
    return answer ? treeOf(answer) : [];
  }

  private activeAnswer(): Answer | undefined {
    const document = vscode.window.activeTextEditor?.document;
    return document && this.answers.get(document.uri.toString());
  }

  private forget(key: string): void {
    this.answers.delete(key);
    this.current.delete(key);
    this.requested.delete(key);
    this.news.delete(key);
  }

  private refreshVisible(wanted: (document: vscode.TextDocument) => boolean): void {
    const documents = new Set(vscode.window.visibleTextEditors.map((editor) => editor.document));
    for (const document of documents) {
      if (wanted(document)) {
        void this.refresh(document);
      }
    }
  }

  private async refresh(document: vscode.TextDocument): Promise<void> {
    if (!shows(document)) {
      return;
    }
    const client = this.clientFor(document.uri);
    if (!client?.isRunning()) {
      return;
    }
    const key = document.uri.toString();
    const request = ++this.requests;
    this.requested.set(key, request);
    const { version } = document;
    let answer: Answer | undefined;
    try {
      answer = await client.sendRequest<Answer>(METHOD, {
        textDocument: { uri: client.code2ProtocolConverter.asUri(document.uri) },
      });
    } catch (error) {
      if ((error as { code?: number }).code === CONTENT_MODIFIED) {
        return;
      }
      // Diagnostics are off, or the server is older than the request.
      this.log.debug(`no transaction view for ${key}: ${String(error)}`);
    }
    if (this.requested.get(key) !== request) {
      return;
    }
    if (answer) {
      this.answers.set(key, answer);
      // An answer for an older text places nothing and cannot be compared: another request follows the edit.
      if (document.version === version) {
        this.current.add(key);
        this.compare(document, answer);
      } else {
        this.current.delete(key);
      }
      void vscode.commands.executeCommand("setContext", "oxabl.transactions.available", true);
    } else {
      this.answers.delete(key);
    }
    this.paintDocument(key);
    if (vscode.window.activeTextEditor?.document.uri.toString() === key) {
      this.showActive();
    }
  }

  private compare(document: vscode.TextDocument, answer: Answer): void {
    const key = document.uri.toString();
    let news = this.news.get(key);
    if (!news) {
      news = new NewTransactions();
      this.news.set(key, news);
    }
    const active = vscode.window.activeTextEditor;
    const editor =
      active?.document === document
        ? active
        : vscode.window.visibleTextEditors.find((editor) => editor.document === document);
    news.answer(answer, editor?.selection.active);
  }

  private paintDocument(key: string): void {
    for (const editor of vscode.window.visibleTextEditors) {
      if (editor.document.uri.toString() === key) {
        this.paint(editor);
      }
    }
  }

  /** The status bar and the tree of the active editor. */
  private showActive(): void {
    this.showStatus();
    const answer = this.activeAnswer();
    this.tree.message = !answer
      ? "No view of the active file."
      : answer.incomplete !== null
        ? `Not all transactions are shown: ${answer.incomplete}.`
        : answer.blocks.length === 0 && answer.unknownScopes.length === 0
          ? "No transaction blocks or buffer scopes."
          : undefined;
    this.changed.fire();
  }

  private showStatus(): void {
    const editor = vscode.window.activeTextEditor;
    const answer = this.activeAnswer();
    if (!editor || !answer) {
      this.status.hide();
      return;
    }
    const status = statusAt(answer, editor.selection.active);
    this.status.text = `$(lock) ${status.text}`;
    this.status.tooltip = status.tooltip;
    this.status.command = status.header && {
      command: REVEAL,
      title: "Go to the Header",
      arguments: [editor.document.uri, status.header],
    };
    this.status.show();
  }

  /** Go from the cursor by the last answer, or say why there is no place to go to. */
  private async goTo(to: Destination): Promise<void> {
    const editor = vscode.window.activeTextEditor;
    const answer = this.activeAnswer();
    if (!editor || !answer) {
      void vscode.window.showInformationMessage("oxabl has no transaction view of this file.");
      return;
    }
    if (!this.current.has(editor.document.uri.toString())) {
      void vscode.window.showInformationMessage(NOT_YET);
      return;
    }
    const found = destinationAt(answer, editor.selection.active, to);
    if ("message" in found) {
      void vscode.window.showInformationMessage(found.message);
      return;
    }
    const uri = found.uri ? vscode.Uri.parse(found.uri) : editor.document.uri;
    // The place is one of the saved include.
    const other = found.uri && vscode.workspace.textDocuments.find((doc) => doc.uri.toString() === uri.toString());
    if (other && other.isDirty) {
      const name = uri.toString().split("/").pop();
      void vscode.window.showInformationMessage(
        `${name} has unsaved changes, so the line of the statement is not certain. Save it and run the command again.`,
      );
      return;
    }
    await this.reveal(uri, found.at);
  }

  private async reveal(uri: vscode.Uri, at: Pos): Promise<void> {
    const position = new vscode.Position(at.line, at.character);
    const editor = await vscode.window.showTextDocument(uri, {
      selection: new vscode.Range(position, position),
    });
    editor.revealRange(editor.selection, vscode.TextEditorRevealType.InCenterIfOutsideViewport);
  }

  private barType(bars: BarColor[]): vscode.TextEditorDecorationType {
    const key = bars.join(" ");
    let type = this.bars.get(key);
    if (!type) {
      type = vscode.window.createTextEditorDecorationType({
        gutterIconSize: "100% 100%",
        light: { gutterIconPath: barsIcon(bars, COLORS.light) },
        dark: { gutterIconPath: barsIcon(bars, COLORS.dark) },
      });
      this.bars.set(key, type);
    }
    return type;
  }

  private paintAll(): void {
    for (const editor of vscode.window.visibleTextEditors) {
      this.paint(editor);
    }
  }

  private paint(editor: vscode.TextEditor): void {
    const answer = this.answers.get(editor.document.uri.toString());
    const setting = marks();
    const lines = new Map<vscode.TextEditorDecorationType, vscode.Range[]>();
    const rulers = { transaction: [] as vscode.Range[], unknown: [] as vscode.Range[] };
    for (const [line, bars] of answer ? barsByLine(answer, setting) : []) {
      const at = new vscode.Range(line, 0, line, 0);
      const type = this.barType(bars.slice(0, MAX_BARS));
      const ranges = lines.get(type);
      if (ranges) {
        ranges.push(at);
      } else {
        lines.set(type, [at]);
      }
      if (bars.includes("transaction")) {
        rulers.transaction.push(at);
      } else if (bars.includes("unknown")) {
        rulers.unknown.push(at);
      }
    }
    // Every type, so a combination that is gone is cleared.
    for (const type of this.bars.values()) {
      editor.setDecorations(type, lines.get(type) ?? []);
    }
    editor.setDecorations(this.ruler.transaction, rulers.transaction);
    editor.setDecorations(this.ruler.unknown, rulers.unknown);
    editor.setDecorations(
      this.hovers,
      (answer ? hoversOf(answer, setting) : []).map((hover) => ({
        range: range(hover.range),
        hoverMessage: new vscode.MarkdownString(hover.text),
      })),
    );
    const blocks = (marksNew() && this.news.get(editor.document.uri.toString())?.blocks) || [];
    editor.setDecorations(
      this.begun,
      blocks
        .flatMap((block) => [block.headRange, ...(block.causeRange ? [block.causeRange] : [])])
        .map((region) => ({ range: range(region), hoverMessage: "This transaction began since the last edit." })),
    );
  }

  dispose(): void {
    for (const subscription of [...this.subscriptions, ...this.bars.values()]) {
      subscription.dispose();
    }
  }
}
