import * as vscode from "vscode";
import type { LanguageClient } from "vscode-languageclient/node";

import {
  type CompileAnswer,
  type ViewName,
  VIEWS,
  countsOf,
  isCompileAnswer,
  messageText,
  messagesByFile,
  plan,
  viewName,
} from "./compileViewModel";

export const SCHEME = "oxabl-compile";

/** The source of the diagnostics that the compiler makes, apart from the diagnostics of oxabl. */
const COMPILER_SOURCE = "oxabl-compiler";

interface Shown {
  answer: CompileAnswer;
  /** The file that the view is the compile of. */
  source: vscode.Uri;
}

/**
 * Compile views: the listing, the debug listing, the XREF and the preprocessed
 * source of the active file, made by the worker that `[build.workers]` starts,
 * and "check syntax", which shows the messages of the compiler next to the
 * diagnostics of oxabl. The server compiles the text of the editor, so an
 * unsaved edit is what the compiler reads. A line of an XREF is a link to the
 * source line it is about.
 */
export class CompileViews implements vscode.Disposable, vscode.TextDocumentContentProvider {
  private readonly changed = new vscode.EventEmitter<vscode.Uri>();
  readonly onDidChange = this.changed.event;
  private readonly shown = new Map<string, Shown>();
  private readonly diagnostics = vscode.languages.createDiagnosticCollection(COMPILER_SOURCE);
  /** The files that hold a message of the last check of each source file. */
  private readonly marked = new Map<string, Set<string>>();
  private readonly subscriptions: vscode.Disposable[];

  /** `client` gives the client that serves a document. */
  constructor(private readonly client: (uri: vscode.Uri | undefined) => LanguageClient | undefined) {
    this.subscriptions = [
      this.changed,
      this.diagnostics,
      vscode.workspace.registerTextDocumentContentProvider(SCHEME, this),
      vscode.languages.registerDocumentLinkProvider({ scheme: SCHEME }, { provideDocumentLinks: (document) => this.links(document) }),
      vscode.workspace.onDidCloseTextDocument((document) => {
        if (document.uri.scheme === SCHEME) {
          this.shown.delete(document.uri.toString());
        }
      }),
    ];
  }

  dispose(): void {
    for (const subscription of this.subscriptions) {
      subscription.dispose();
    }
  }

  provideTextDocumentContent(uri: vscode.Uri): string {
    return this.shown.get(uri.toString())?.answer.text ?? "";
  }

  /**
   * The file to compile and the client that serves it, or a message that says
   * why not. The file is the active ABL file; in a view, it is the file that
   * the view is the compile of, so one view leads to the next.
   */
  private async target(): Promise<{ document: vscode.TextDocument; client: LanguageClient } | undefined> {
    const active = vscode.window.activeTextEditor?.document;
    const source = active?.uri.scheme === SCHEME ? this.shown.get(active.uri.toString())?.source : undefined;
    const document = source ? await vscode.workspace.openTextDocument(source) : active;
    if (!document || document.languageId !== "abl" || document.uri.scheme !== "file") {
      void vscode.window.showInformationMessage("oxabl: open an ABL file to compile it.");
      return undefined;
    }
    const client = this.client(document.uri);
    if (!client) {
      void vscode.window.showInformationMessage("oxabl: the language server is not running.");
      return undefined;
    }
    if (!vscode.workspace.isTrusted) {
      void vscode.window.showWarningMessage("oxabl: compiling runs the worker command of oxabl.toml, so it needs a trusted workspace.");
      return undefined;
    }
    return { document, client };
  }

  private async ask(client: LanguageClient, method: string, document: vscode.TextDocument, view?: ViewName): Promise<CompileAnswer | undefined> {
    const params: Record<string, unknown> = { textDocument: { uri: document.uri.toString() } };
    if (view) {
      params.view = view;
    }
    try {
      const answer: unknown = await vscode.window.withProgress(
        { location: vscode.ProgressLocation.Notification, title: `oxabl: compiling ${vscode.workspace.asRelativePath(document.uri)}` },
        () => client.sendRequest(method, params),
      );
      if (!isCompileAnswer(answer)) {
        void vscode.window.showErrorMessage("oxabl: the language server gave no answer. Update oxabl and restart the server.");
        return undefined;
      }
      return answer;
    } catch (err) {
      void vscode.window.showErrorMessage(`oxabl: cannot compile ${vscode.workspace.asRelativePath(document.uri)}: ${err instanceof Error ? err.message : String(err)}`);
      return undefined;
    }
  }

  /** The commands `oxabl.compile.*`: shows one view of the active file. */
  async show(view: ViewName): Promise<void> {
    const target = await this.target();
    if (!target) {
      return;
    }
    const answer = await this.ask(target.client, "oxabl/compileView", target.document, view);
    if (!answer) {
      return;
    }
    this.mark(target.document.uri, answer);
    const result = plan(answer, view);
    for (const warning of result.warnings) {
      void vscode.window.showWarningMessage(`oxabl: ${warning}`);
    }
    if (!result.open) {
      return;
    }
    const uri = vscode.Uri.from({ scheme: SCHEME, path: `/${viewName(answer.unit, view)}`, query: target.document.uri.toString() });
    this.shown.set(uri.toString(), { answer, source: target.document.uri });
    this.changed.fire(uri);
    const shown = await vscode.window.showTextDocument(await vscode.workspace.openTextDocument(uri), {
      viewColumn: vscode.ViewColumn.Beside,
      preview: false,
    });
    await vscode.languages.setTextDocumentLanguage(shown.document, VIEWS[view].language);
  }

  /** Command `oxabl.checkSyntax`: the messages of the compiler for the active file, as diagnostics. */
  async checkSyntax(): Promise<void> {
    const target = await this.target();
    if (!target) {
      return;
    }
    const answer = await this.ask(target.client, "oxabl/checkSyntax", target.document);
    if (!answer) {
      return;
    }
    this.mark(target.document.uri, answer);
    for (const note of answer.notes) {
      void vscode.window.showWarningMessage(`oxabl: ${note}`);
    }
    const counts = countsOf(answer.messages);
    void vscode.window.showInformationMessage(
      answer.messages.length === 0 ? `oxabl: the compiler found nothing in ${answer.unit}.` : `oxabl: the compiler found ${counts} in ${answer.unit}.`,
    );
  }

  /**
   * Puts the messages of an answer in the diagnostics, in the files they are
   * in, and takes away what the last check of the same source file put there.
   */
  private mark(source: vscode.Uri, answer: CompileAnswer): void {
    const key = source.toString();
    const groups = messagesByFile(answer, key);
    for (const old of this.marked.get(key) ?? []) {
      if (!groups.has(old)) {
        this.diagnostics.delete(vscode.Uri.parse(old));
      }
    }
    for (const [file, messages] of groups) {
      this.diagnostics.set(
        vscode.Uri.parse(file),
        messages.map((m) => {
          const range = new vscode.Range(m.range.start.line, m.range.start.character, m.range.end.line, m.range.end.character);
          const diagnostic = new vscode.Diagnostic(
            range,
            messageText(m),
            m.severity === "error" ? vscode.DiagnosticSeverity.Error : vscode.DiagnosticSeverity.Warning,
          );
          diagnostic.source = COMPILER_SOURCE;
          if (m.number > 0) {
            diagnostic.code = m.number;
          }
          return diagnostic;
        }),
      );
    }
    this.marked.set(key, new Set(groups.keys()));
  }

  /** A link on each line of an XREF that names a source line. */
  private links(document: vscode.TextDocument): vscode.DocumentLink[] {
    const answer = this.shown.get(document.uri.toString())?.answer;
    if (!answer) {
      return [];
    }
    const links: vscode.DocumentLink[] = [];
    for (const link of answer.links) {
      if (link.uri === null || link.outputLine >= document.lineCount) {
        continue;
      }
      const line = document.lineAt(link.outputLine);
      const target = vscode.Uri.parse(link.uri).with({ fragment: `L${link.line + 1}` });
      const item = new vscode.DocumentLink(line.range, target);
      item.tooltip = `Go to ${link.file}:${link.line + 1}`;
      links.push(item);
    }
    return links;
  }
}
