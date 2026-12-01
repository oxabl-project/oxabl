import { randomBytes } from "node:crypto";
import { promises as fs } from "node:fs";
import * as path from "node:path";

import * as vscode from "vscode";
import type { LanguageClient } from "vscode-languageclient/node";

import { ProversionCache } from "./docsConfig";
import { describeFromCache, versionForHover } from "./docsHover";
import { DocsCache } from "./docsCache";
import {
  type Action,
  type PageContext,
  panelHtml,
  sanitizePage,
  statusBody,
} from "./docsHtml";
import {
  DOCS_ORIGIN,
  DOC_VERSIONS,
  type DocVersion,
  type PageRef,
  type TocEntry,
  type TocNode,
  bundleOf,
  chooseVersion,
  flattenToc,
  isBundleName,
  isPageName,
  messageNumberOf,
  kindOfBundle,
  versionOfBundle,
  websiteUrl,
} from "./docsModel";
import { type Resolved, type ServerEntry, isServerEntry, offerActions, resolveEntry } from "./docsOpen";
import { SearchIndex } from "./docsSearch";
import { DEFAULT_MAX_AGE_DAYS, DocsService, type PageResult, docsBaseFrom } from "./docsService";

export const COMMANDS = {
  openAtCursor: "oxabl.docs.openAtCursor",
  search: "oxabl.docs.search",
  openMessage: "oxabl.docs.openMessage",
  switchVersion: "oxabl.docs.switchVersion",
  loadContents: "oxabl.docs.loadContents",
  clearCache: "oxabl.docs.clearCache",
  openPage: "oxabl.docs.openPage",
} as const;

const VIEW_TYPE = "oxabl.docs";
const COMPILER_SOURCE = "oxabl-compiler";
const DAY_MS = 24 * 60 * 60 * 1000;

/** What the webview posts. Every field is checked before use: the page cannot post, but the webview is a separate process. */
interface WebviewMessage {
  type?: unknown;
  bundle?: unknown;
  page?: unknown;
  anchor?: unknown;
  url?: unknown;
  query?: unknown;
}

/** What the panel shows now. */
interface Shown {
  ref: PageRef;
  title: string;
  result: PageResult;
  note: string | undefined;
}

class TocItem extends vscode.TreeItem {
  constructor(
    readonly bundle: string,
    readonly node: TocNode,
  ) {
    super(node.title, node.children.length > 0 ? vscode.TreeItemCollapsibleState.Collapsed : vscode.TreeItemCollapsibleState.None);
    if (node.page !== undefined) {
      this.command = { command: COMMANDS.openPage, title: "Open", arguments: [bundle, node.page] };
      this.tooltip = node.title;
    }
  }
}

class GroupItem extends vscode.TreeItem {
  constructor(
    readonly bundle: string,
    readonly nodes: TocNode[],
    label: string,
  ) {
    super(label, vscode.TreeItemCollapsibleState.Expanded);
  }
}

type TreeNode = TocItem | GroupItem;

/**
 * The documentation view: a tree of the table of contents, a panel that shows
 * a page, and the commands that open a page for the name at the cursor, for a
 * message number, and from a search.
 *
 * A request goes out only when a person opens a page, a table of contents or
 * a search. The tree reads the cache and sends nothing.
 */
export class DocsView implements vscode.Disposable, vscode.TreeDataProvider<TreeNode>, vscode.CodeActionProvider {
  private readonly service: DocsService;
  private readonly subscriptions: vscode.Disposable[] = [];
  private readonly changed = new vscode.EventEmitter<void>();
  readonly onDidChangeTreeData = this.changed.event;
  private panel: vscode.WebviewPanel | undefined;
  private history: PageRef[] = [];
  private position = -1;
  private shown: Shown | undefined;
  /** A version that a person chose in this window, over the setting and `PROVERSION`. */
  private override: DocVersion | undefined;
  private readonly indexes = new Map<string, SearchIndex>();
  private readonly proversions = new ProversionCache((file) => fs.readFile(file, "utf8").catch(() => undefined));
  private hosts: ReadonlySet<string>;

  constructor(
    context: vscode.ExtensionContext,
    private readonly log: vscode.LogOutputChannel,
    private readonly clientFor: (uri: vscode.Uri | undefined) => LanguageClient | undefined,
  ) {
    const { apiBase, allowHttp } = docsBaseFrom(process.env.OXABL_DOCS_API_URL, (m) => log.warn(m));
    this.hosts = new Set([new URL(apiBase).host, new URL(DOCS_ORIGIN).host, "docs.progress.com"]);
    this.service = new DocsService({
      cache: new DocsCache(path.join(context.globalStorageUri.fsPath, "docs")),
      apiBase,
      allowHttp,
      extensionVersion: context.extension.packageJSON.version as string,
      maxAgeMs: () => this.cacheDays() * DAY_MS,
      onCacheError: (message) => log.warn(message),
    });
    const tree = vscode.window.createTreeView("oxabl.docs", { treeDataProvider: this });
    const projectFiles = vscode.workspace.createFileSystemWatcher("**/oxabl.toml");
    this.subscriptions.push(
      tree,
      this.changed,
      vscode.commands.registerCommand(COMMANDS.openAtCursor, () => this.openAtCursor()),
      vscode.commands.registerCommand(COMMANDS.search, (query?: unknown) => this.search(typeof query === "string" ? query : undefined)),
      vscode.commands.registerCommand(COMMANDS.openMessage, (value?: unknown) => this.openMessage(value)),
      vscode.commands.registerCommand(COMMANDS.switchVersion, () => this.switchVersion()),
      vscode.commands.registerCommand(COMMANDS.loadContents, () => this.loadContents()),
      vscode.commands.registerCommand(COMMANDS.clearCache, () => this.clearCache()),
      vscode.commands.registerCommand(COMMANDS.openPage, (bundle: unknown, page: unknown) => this.openFromTree(bundle, page)),
      vscode.languages.registerCodeActionsProvider({ language: "abl" }, this, { providedCodeActionKinds: [vscode.CodeActionKind.QuickFix] }),
      projectFiles,
      projectFiles.onDidChange(() => this.proversions.clear()),
      projectFiles.onDidCreate(() => this.proversions.clear()),
      projectFiles.onDidDelete(() => this.proversions.clear()),
      vscode.workspace.onDidChangeConfiguration((event) => {
        if (event.affectsConfiguration("oxabl.docs")) {
          this.setEnabled();
          this.changed.fire();
        }
      }),
    );
    this.setEnabled();
    void this.refreshContext();
  }

  dispose(): void {
    this.panel?.dispose();
    this.subscriptions.forEach((s) => s.dispose());
  }

  private cacheDays(): number {
    const days = vscode.workspace.getConfiguration("oxabl.docs").get<number>("cacheDays", DEFAULT_MAX_AGE_DAYS);
    return Number.isFinite(days) && days >= 1 ? days : DEFAULT_MAX_AGE_DAYS;
  }

  private setEnabled(): void {
    const enabled = vscode.workspace.getConfiguration("oxabl.docs").get<boolean>("enable", true);
    void vscode.commands.executeCommand("setContext", "oxabl.docs.enabled", enabled);
  }

  /** Whether a table of contents of the current version is in the cache, for the welcome text of the tree. */
  private async refreshContext(): Promise<void> {
    const version = await this.version();
    const loaded = (await this.service.cachedToc(version.reference)) !== undefined;
    await vscode.commands.executeCommand("setContext", "oxabl.docs.tocLoaded", loaded);
  }

  /**
   * `markdown`, a hover with a link to a page of the documentation, with the first sentence of
   * that page under its title when the page is in the cache. It reads the cache and sends no
   * request, and gives `markdown` back as it was when the page is not there.
   */
  async describeHover(markdown: string, uri: vscode.Uri): Promise<string> {
    if (!vscode.workspace.getConfiguration("oxabl.docs").get<boolean>("hover", true)) {
      return markdown;
    }
    // The version of the project of the hovered document, not of the active editor.
    const version = await versionForHover({
      override: this.override,
      setting: vscode.workspace.getConfiguration("oxabl.docs").get<string>("version", "auto"),
      docDir: uri.scheme === "file" ? path.dirname(uri.fsPath) : undefined,
      fallbackDir: this.activeDirectory(),
      proversions: this.proversions,
    });
    return describeFromCache(this.service, version, markdown);
  }

  // The version

  /** The directory of the active editor's file, or the first folder. */
  private activeDirectory(): string | undefined {
    const active = vscode.window.activeTextEditor?.document.uri;
    return active?.scheme === "file" ? path.dirname(active.fsPath) : vscode.workspace.workspaceFolders?.[0]?.uri.fsPath;
  }

  private async proversion(): Promise<string | undefined> {
    const dir = this.activeDirectory();
    return dir ? this.proversions.get(dir) : undefined;
  }

  /** The version to show: the person's choice, the setting, or the `PROVERSION` of the project. */
  private async version(): Promise<DocVersion> {
    return (await this.versionChoice()).version;
  }

  private async versionChoice(): Promise<{ version: DocVersion; note: string | undefined }> {
    if (this.override) {
      return { version: this.override, note: undefined };
    }
    const setting = vscode.workspace.getConfiguration("oxabl.docs").get<string>("version", "auto");
    return chooseVersion(await this.proversion(), setting);
  }

  private async switchVersion(): Promise<void> {
    const current = await this.version();
    const picked = await vscode.window.showQuickPick(
      DOC_VERSIONS.map((v) => ({ label: v.label, description: v.id === current.id ? "current" : undefined, version: v })),
      { title: "oxabl: documentation version" },
    );
    if (!picked || picked.version.id === current.id) {
      return;
    }
    this.override = picked.version;
    this.changed.fire();
    await this.refreshContext();
    if (this.shown) {
      await this.reopenIn(picked.version);
    }
  }

  /** Show the page that is open in `version`, when that version has it. */
  private async reopenIn(version: DocVersion): Promise<void> {
    const ref = this.shown?.ref;
    const from = ref ? versionOfBundle(ref.bundle) : undefined;
    if (!ref || !from) {
      return;
    }
    const bundle = bundleOf(version, kindOfBundle(ref.bundle));
    if (bundle) {
      await this.openRef({ bundle, page: ref.page, anchor: undefined }, true);
    }
  }

  // The tree

  getTreeItem(element: TreeNode): vscode.TreeItem {
    return element;
  }

  async getChildren(element?: TreeNode): Promise<TreeNode[]> {
    if (element instanceof GroupItem) {
      return element.nodes.map((node) => new TocItem(element.bundle, node));
    }
    if (element instanceof TocItem) {
      return element.node.children.map((node) => new TocItem(element.bundle, node));
    }
    if (!vscode.workspace.getConfiguration("oxabl.docs").get<boolean>("enable", true)) {
      return [];
    }
    // The tree shows what the cache holds and sends no request.
    const version = await this.version();
    const groups: GroupItem[] = [];
    for (const [bundle, label] of [
      [version.reference, "ABL Reference"],
      [version.api, "API Reference"],
    ] as const) {
      const nodes = bundle ? await this.service.cachedToc(bundle) : undefined;
      if (bundle && nodes) {
        groups.push(new GroupItem(bundle, nodes, label));
      }
    }
    if (groups.length === 1) {
      return groups[0].nodes.map((node) => new TocItem(groups[0].bundle, node));
    }
    return groups;
  }

  private async openFromTree(bundle: unknown, page: unknown): Promise<void> {
    if (typeof bundle === "string" && typeof page === "string" && isBundleName(bundle) && isPageName(page)) {
      await this.openRef({ bundle, page, anchor: undefined }, true);
    }
  }

  /** Command `oxabl.docs.loadContents`: ask for the table of contents of the version, which the tree and the search read. */
  private async loadContents(): Promise<void> {
    const version = await this.version();
    await this.tocEntries(version, true);
    await this.refreshContext();
    this.changed.fire();
  }

  /** Command `oxabl.docs.clearCache`. */
  private async clearCache(): Promise<void> {
    await this.service.cache.clear();
    this.indexes.clear();
    await this.refreshContext();
    this.changed.fire();
    void vscode.window.showInformationMessage("oxabl: the documentation cache is empty.");
  }

  // The table of contents and the search

  /** The entries of the bundles of `version`. A table that is not cached is requested, because a person asked. */
  private async tocEntries(version: DocVersion, notify: boolean): Promise<TocEntry[] | undefined> {
    const entries: TocEntry[] = [];
    const failures: string[] = [];
    await vscode.window.withProgress(
      { location: vscode.ProgressLocation.Window, title: `oxabl: loading the ${version.label} contents` },
      async () => {
        for (const bundle of [version.reference, version.api]) {
          if (!bundle) {
            continue;
          }
          const result = await this.service.toc(bundle);
          if (result.kind === "ok") {
            entries.push(...flattenToc(result.nodes, bundle));
          } else {
            failures.push(result.kind === "offline" ? `${bundle}: offline` : `${bundle}: ${result.message}`);
          }
        }
      },
    );
    if (entries.length === 0) {
      if (notify) {
        void vscode.window.showWarningMessage(
          `oxabl: the ${version.label} contents could not be loaded (${failures.join("; ")}). The cache holds none.`,
        );
      }
      return undefined;
    }
    if (failures.length > 0) {
      this.log.warn(`documentation contents: ${failures.join("; ")}`);
    }
    return entries;
  }

  private async indexFor(version: DocVersion): Promise<SearchIndex | undefined> {
    const kept = this.indexes.get(version.id);
    if (kept) {
      return kept;
    }
    const entries = await this.tocEntries(version, true);
    if (!entries) {
      return undefined;
    }
    const index = new SearchIndex(entries);
    this.indexes.set(version.id, index);
    void this.refreshContext();
    this.changed.fire();
    return index;
  }

  /** Command `oxabl.docs.search`. */
  private async search(prefill?: string): Promise<void> {
    const version = await this.version();
    const index = await this.indexFor(version);
    if (!index) {
      return;
    }
    const picked = await this.pick(index, prefill ?? "", `Search the ${version.label} documentation`);
    if (picked) {
      await this.openRef({ bundle: picked.bundle, page: picked.page, anchor: undefined }, true);
    }
  }

  private pick(index: SearchIndex, initial: string, title: string): Promise<TocEntry | undefined> {
    return new Promise((resolve) => {
      const box = vscode.window.createQuickPick<vscode.QuickPickItem & { entry: TocEntry }>();
      box.title = title;
      box.placeholder = "A keyword, a class, a member or a message number";
      box.matchOnDescription = false;
      const fill = (text: string): void => {
        box.items = index.search(text).map(({ entry }) => ({
          label: entry.title,
          description: entry.path.slice(-2).join(" › "),
          alwaysShow: true,
          entry,
        }));
      };
      box.onDidChangeValue(fill);
      box.onDidAccept(() => {
        resolve(box.selectedItems[0]?.entry);
        box.hide();
      });
      box.onDidHide(() => {
        resolve(undefined);
        box.dispose();
      });
      box.value = initial;
      fill(initial);
      box.show();
    });
  }

  // Opening a place

  /** Command `oxabl.docs.openAtCursor`: the page for the name at the cursor, from the analysis of the server. */
  private async openAtCursor(): Promise<void> {
    const editor = vscode.window.activeTextEditor;
    const client = this.clientFor(editor?.document.uri);
    if (!editor || editor.document.languageId !== "abl" || !client) {
      void vscode.window.showInformationMessage("oxabl: open an ABL file and put the cursor on a name.");
      return;
    }
    let answer: unknown;
    try {
      answer = await client.sendRequest(
        "oxabl/docEntry",
        client.code2ProtocolConverter.asTextDocumentPositionParams(editor.document, editor.selection.active),
      );
    } catch (err) {
      void vscode.window.showErrorMessage(`oxabl: cannot find the documentation: ${err instanceof Error ? err.message : String(err)}`);
      return;
    }
    if (answer === null || answer === undefined) {
      void vscode.window.showInformationMessage("oxabl: there is no documentation page for the name at the cursor.");
      return;
    }
    if (!isServerEntry(answer)) {
      void vscode.window.showErrorMessage("oxabl: the language server gave no answer. Update oxabl and restart the server.");
      return;
    }
    await this.openEntry(answer);
  }

  private async openEntry(entry: ServerEntry): Promise<void> {
    const version = await this.version();
    const resolved = await vscode.window.withProgress(
      { location: vscode.ProgressLocation.Window, title: `oxabl: opening ${entry.title}` },
      () => resolveEntry(this.service, version, entry),
    );
    await this.showResolved(resolved, version, entry.title);
  }

  private async showResolved(resolved: Resolved, version: DocVersion, title: string): Promise<void> {
    if (resolved.kind === "no-bundle") {
      this.displayStatus(
        title,
        title,
        `The ${version.label} documentation has no ${resolved.entry.bundle === "api-reference" ? "API reference" : "reference"} bundle, so it has no page for this name.`,
        resolved.offers,
        version,
      );
      return;
    }
    const ref = { bundle: resolved.bundle, page: resolved.page, anchor: undefined };
    this.display(ref, { ref, title, result: resolved.result, note: resolved.note }, version, true);
  }

  /**
   * Open a page of a bundle. A link into another version's bundle shows that
   * page and its version in the notes; the version of the window stays.
   */
  private async openRef(ref: PageRef, push: boolean): Promise<void> {
    const owner = versionOfBundle(ref.bundle);
    const version = owner ?? (await this.version());
    const result = await vscode.window.withProgress(
      { location: vscode.ProgressLocation.Window, title: "oxabl: opening the documentation page" },
      () => this.service.page(ref.bundle, ref.page),
    );
    this.display(ref, { ref, title: titleOf(result, ref.page), result, note: undefined }, version, push);
  }

  /** Command `oxabl.docs.openMessage`: the page of a compiler message, or the search for its number. */
  private async openMessage(value?: unknown): Promise<void> {
    let number = typeof value === "number" ? value : typeof value === "string" ? messageNumberOf(value) : undefined;
    if (number === undefined) {
      const typed = await vscode.window.showInputBox({ title: "oxabl: message number", prompt: "The number of a compiler message, such as 12886" });
      number = typed === undefined ? undefined : messageNumberOf(typed);
    }
    if (number === undefined) {
      return;
    }
    const version = await this.version();
    const index = await this.indexFor(version);
    if (!index) {
      return;
    }
    const hits = index.search(String(number)).map((hit) => hit.entry);
    if (hits.length === 1) {
      await this.openRef({ bundle: hits[0].bundle, page: hits[0].page, anchor: undefined }, true);
    } else if (hits.length > 1) {
      const picked = await this.pick(index, String(number), `Message ${number}`);
      if (picked) {
        await this.openRef({ bundle: picked.bundle, page: picked.page, anchor: undefined }, true);
      }
    } else {
      this.displayStatus(
        `Message ${number}`,
        `Message ${number}`,
        `The ${version.label} table of contents has no page for message ${number}. The Progress documentation does not list compiler messages by number.`,
        [{ label: "Search the documentation", action: "search", query: String(number) }],
        version,
      );
    }
  }

  // The quick fix of a compiler message

  provideCodeActions(document: vscode.TextDocument, range: vscode.Range): vscode.CodeAction[] {
    const actions: vscode.CodeAction[] = [];
    for (const diagnostic of vscode.languages.getDiagnostics(document.uri)) {
      if (diagnostic.source !== COMPILER_SOURCE || !diagnostic.range.intersection(range)) {
        continue;
      }
      const code = typeof diagnostic.code === "object" ? diagnostic.code.value : diagnostic.code;
      const number = typeof code === "number" ? code : messageNumberOf(String(code ?? ""));
      if (number === undefined) {
        continue;
      }
      const action = new vscode.CodeAction(`Open the documentation for message ${number}`, vscode.CodeActionKind.QuickFix);
      action.command = { command: COMMANDS.openMessage, title: "Open the documentation", arguments: [number] };
      action.diagnostics = [diagnostic];
      actions.push(action);
    }
    return actions;
  }

  // The panel

  private ensurePanel(): vscode.WebviewPanel {
    if (this.panel) {
      return this.panel;
    }
    const panel = vscode.window.createWebviewPanel(
      VIEW_TYPE,
      "OpenEdge documentation",
      { viewColumn: vscode.ViewColumn.Beside, preserveFocus: false },
      { enableScripts: true, enableFindWidget: true, localResourceRoots: [] },
    );
    panel.onDidDispose(() => {
      this.panel = undefined;
    });
    panel.webview.onDidReceiveMessage((message: unknown) => void this.onMessage(message as WebviewMessage));
    this.panel = panel;
    return panel;
  }

  private display(ref: PageRef, shown: Shown, version: DocVersion, push: boolean): void {
    if (push) {
      this.history = [...this.history.slice(0, this.position + 1), ref];
      this.position = this.history.length - 1;
    }
    this.shown = shown;
    void this.render(shown, version);
  }

  private displayStatus(title: string, heading: string, text: string, actions: Action[], version: DocVersion): void {
    const panel = this.ensurePanel();
    panel.title = title;
    panel.webview.html = panelHtml({
      nonce: nonce(),
      title,
      notes: [version.label],
      body: statusBody(heading, text, actions),
      canBack: this.position > 0,
      canForward: this.position < this.history.length - 1,
      website: undefined,
    });
    panel.reveal(undefined, false);
  }

  private async render(shown: Shown, version: DocVersion): Promise<void> {
    const { ref, title, result } = shown;
    const panel = this.ensurePanel();
    const notes = [version.label];
    const choice = await this.versionChoice();
    if (choice.note && !this.override) {
      notes.push(choice.note);
    }
    if (shown.note) {
      notes.push(shown.note);
    }
    let body: string;
    switch (result.kind) {
      case "ok": {
        const context: PageContext = { bundle: ref.bundle, page: ref.page, hosts: this.hosts };
        body = sanitizePage(result.html, context);
        if (result.note === "offline") {
          notes.push(`You are offline. This page is the copy saved on ${new Date(result.fetchedAt).toLocaleDateString()}.`);
        } else if (result.note === "error") {
          notes.push(`The documentation site did not answer. This page is the copy saved on ${new Date(result.fetchedAt).toLocaleDateString()}.`);
        }
        break;
      }
      case "missing":
        body = statusBody(
          "This page is not in this version",
          `${ref.page} is not in the ${version.label} documentation.`,
          this.offers(ref, version),
        );
        break;
      case "offline":
        body = statusBody(
          "The documentation is offline",
          "The documentation site cannot be reached, and this page is not saved on this machine. Pages that you opened before are saved.",
          [
            { label: "Try again", action: "retry" },
            { label: "Open on the website", action: "external", url: websiteUrl(ref) },
          ],
        );
        break;
      case "error":
        body = statusBody("The page could not be loaded", result.message, [
          { label: "Try again", action: "retry" },
          { label: "Open on the website", action: "external", url: websiteUrl(ref) },
        ]);
        break;
    }
    panel.title = title;
    panel.webview.html = panelHtml({
      nonce: nonce(),
      title,
      notes,
      body,
      canBack: this.position > 0,
      canForward: this.position < this.history.length - 1,
      website: websiteUrl(ref),
    });
    panel.reveal(undefined, false);
    if (ref.anchor !== undefined && result.kind === "ok") {
      void panel.webview.postMessage({ type: "scroll", anchor: ref.anchor });
    }
  }

  /** The nearest other version first. */
  private offers(ref: PageRef, version: DocVersion): Action[] {
    return offerActions(ref, version, kindOfBundle(ref.bundle));
  }

  private async onMessage(message: WebviewMessage): Promise<void> {
    if (typeof message !== "object" || message === null) {
      return;
    }
    switch (message.type) {
      case "open":
        if (typeof message.bundle === "string" && typeof message.page === "string" && isBundleName(message.bundle) && isPageName(message.page)) {
          const anchor = typeof message.anchor === "string" && /^[A-Za-z0-9_.:-]{1,200}$/.test(message.anchor) ? message.anchor : undefined;
          await this.openRef({ bundle: message.bundle, page: message.page, anchor }, true);
        }
        break;
      case "external":
        if (typeof message.url === "string" && /^https?:\/\//i.test(message.url)) {
          await vscode.env.openExternal(vscode.Uri.parse(message.url));
        }
        break;
      case "back":
      case "forward": {
        const next = this.position + (message.type === "back" ? -1 : 1);
        if (next >= 0 && next < this.history.length) {
          this.position = next;
          await this.openRef(this.history[next], false);
        }
        break;
      }
      case "search":
        await this.search(typeof message.query === "string" ? message.query : undefined);
        break;
      case "switch":
        await this.switchVersion();
        break;
      case "retry":
        if (this.shown) {
          await this.openRef(this.shown.ref, false);
        }
        break;
    }
  }
}

/** The title of a page: its first heading, or its file name. */
function titleOf(result: PageResult, page: string): string {
  if (result.kind === "ok") {
    const heading = /<h1[^>]*>([\s\S]*?)<\/h1>/i.exec(result.html)?.[1];
    const text = heading?.replace(/<[^>]*>/g, "").replace(/\s+/g, " ").trim();
    if (text) {
      return text.slice(0, 120);
    }
  }
  return page.replace(/\.html$/, "").replace(/-/g, " ");
}

function nonce(): string {
  return randomBytes(16).toString("base64url");
}
