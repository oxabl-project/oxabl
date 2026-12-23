// The ABL Schema view of a project with two databases, against a fake server.

import { beforeEach, describe, expect, it, vi } from "vitest";

import type { Clients } from "./clients";
import { SchemaBrowser } from "./schemaView";
import { type SchemaDatabase } from "./schemaModel";

const state = vi.hoisted(() => ({
  commands: new Map<string, (...args: unknown[]) => unknown>(),
  titles: [] as string[],
  pages: [] as { title: string; webview: { html: string } }[],
}));

vi.mock("vscode", () => {
  const disposable = () => ({ dispose() {} });
  const watcher = () => ({ onDidChange: disposable, onDidCreate: disposable, onDidDelete: disposable, dispose() {} });
  class TreeItem {
    constructor(
      readonly label: string,
      readonly collapsibleState: number,
    ) {}
  }
  return {
    TreeItem,
    TreeItemCollapsibleState: { None: 0, Collapsed: 1, Expanded: 2 },
    ViewColumn: { Active: -1 },
    ThemeIcon: class {
      constructor(readonly id: string) {}
    },
    MarkdownString: class {
      appendMarkdown(): void {}
      appendText(): void {}
    },
    EventEmitter: class {
      event = disposable;
      fire(): void {}
      dispose(): void {}
    },
    CancellationTokenSource: class {
      token = {};
      cancel(): void {}
      dispose(): void {}
    },
    Uri: { parse: (value: string) => ({ fsPath: value }) },
    window: {
      createTreeView: () => ({ visible: false, selection: [], onDidCollapseElement: disposable, onDidChangeVisibility: disposable, dispose() {} }),
      createWebviewPanel: (_type: string, title: string) => {
        state.titles.push(title);
        const page = { title, webview: { html: "", cspSource: "csp" }, onDidDispose: disposable, reveal() {}, dispose() {} };
        state.pages.push(page);
        return page;
      },
    },
    workspace: { createFileSystemWatcher: watcher, workspaceFolders: [{ uri: { fsPath: "/w" } }] },
    commands: {
      registerCommand: (name: string, run: (...args: unknown[]) => unknown) => {
        state.commands.set(name, run);
        return disposable();
      },
      executeCommand: async () => undefined,
    },
  };
});

const at = { start: { line: 0, character: 10 }, end: { line: 0, character: 14 } };

/** A file of `logicalName` with the table `item` and its field `id`. */
const file = (name: string, logicalName: string | undefined): SchemaDatabase => ({
  name,
  logicalName,
  path: `/w/${name}.df`,
  uri: `file:///w/${name}.df`,
  complete: true,
  problems: [],
  tables: [
    {
      name: "item",
      declared: true,
      hidden: false,
      frozen: false,
      fields: [{ name: "id", mandatory: false, caseSensitive: false, range: at }],
      indexes: [],
      range: at,
    },
  ],
  sequences: [],
});

/** `shared.df` is read by both databases. */
const TWO = [file("dba", "dba"), file("dbb", "dbb"), file("shared", "dba"), file("shared", "dbb")];

interface Sent {
  method: string;
  params: unknown;
}

async function browser(databases: SchemaDatabase[]) {
  const sent: Sent[] = [];
  const client = {
    initializeResult: { capabilities: { experimental: { schemaUsage: true } } },
    sendRequest: async (method: string, params: unknown) => {
      sent.push({ method, params });
      if (method === "oxabl/schema") {
        return { config: "/w/oxabl.toml", reason: null, warnings: [], databases, directories: [] };
      }
      // The pages stop here: the requests are what the test reads.
      return method === "oxabl/schemaTable" ? { database: databases[0], table: databases[0].tables[0] } : new Promise(() => {});
    },
  };
  const clients = { mode: "single", forUri: () => client, owning: () => [] } as unknown as Clients;
  const view = new SchemaBrowser(clients);
  await view.refresh();
  return { view, sent };
}

/** Open the table page and the field page of the node of each whose id `has` accepts. */
async function openPages(view: SchemaBrowser, has: (id: string) => boolean) {
  const rows = (await walk(view)).filter((row) => has(row.id));
  for (const { node } of rows.filter((row) => row.node.kind === "table")) {
    void state.commands.get("oxabl.schema.showTable")?.(node);
  }
  for (const { node } of rows.filter((row) => row.node.kind === "field")) {
    void state.commands.get("oxabl.schema.fieldUsage")?.(node);
  }
}

/** What the pages asked for since `from`, by method. */
const since = (sent: Sent[], from: number, method: string) =>
  sent.slice(from).filter((s) => s.method === method).map((s) => s.params);

/** Every node of the tree, depth first. */
async function walk(view: SchemaBrowser) {
  const out: { node: Parameters<SchemaBrowser["getTreeItem"]>[0]; label: string; id: string; depth: number }[] = [];
  const visit = async (nodes: Parameters<SchemaBrowser["getTreeItem"]>[0][], depth: number) => {
    for (const node of nodes) {
      const item = view.getTreeItem(node);
      out.push({ node, label: String(item.label), id: String(item.id), depth });
      await visit(await view.getChildren(node), depth + 1);
    }
  };
  await visit(await view.getChildren(), 0);
  return out;
}

beforeEach(() => {
  state.commands.clear();
  state.titles.length = 0;
  state.pages.length = 0;
});

describe("the schema view of two databases", () => {
  it("shows each database with its files, a shared file under both", async () => {
    const { view } = await browser(TWO);
    const rows = await walk(view);
    expect(rows.filter((row) => row.depth < 2).map((row) => `${row.depth} ${row.label}`)).toEqual([
      "0 dba",
      "1 dba",
      "1 shared",
      "0 dbb",
      "1 dbb",
      "1 shared",
    ]);
  });

  it("gives every item its own id, also the two of a shared file", async () => {
    const { view } = await browser(TWO);
    const ids = (await walk(view)).map((row) => row.id);
    expect(new Set(ids).size).toBe(ids.length);
  });

  it("opens each usage page for a table in the database it is under", async () => {
    const { view, sent } = await browser(TWO);
    const tables = (await walk(view)).filter((row) => row.node.kind === "table" && row.id.includes("shared.df"));
    for (const { node } of tables) {
      void state.commands.get("oxabl.schema.showTable")?.(node);
    }
    await vi.waitFor(() => expect(sent.filter((s) => s.method === "oxabl/indexUsage")).toHaveLength(2));
    expect(state.titles).toEqual(["item (dba: shared)", "item (dbb: shared)"]);
    const asked = (method: string) => sent.filter((s) => s.method === method).map((s) => s.params);
    expect(asked("oxabl/schemaTable")).toEqual([
      { database: "file:///w/shared.df", logicalName: "dba", table: "item" },
      { database: "file:///w/shared.df", logicalName: "dbb", table: "item" },
    ]);
    expect(asked("oxabl/tableUsage")).toEqual([
      { table: "item", database: "dba" },
      { table: "item", database: "dbb" },
    ]);
    expect(asked("oxabl/indexUsage")).toEqual(asked("oxabl/tableUsage"));
  });

  it("asks for the readers of a field in its database", async () => {
    const { view, sent } = await browser(TWO);
    const fields = (await walk(view)).filter((row) => row.node.kind === "field" && row.id.includes("shared.df"));
    for (const { node } of fields) {
      void state.commands.get("oxabl.schema.fieldUsage")?.(node);
    }
    await vi.waitFor(() =>
      expect(sent.filter((s) => s.method === "oxabl/fieldUsage").map((s) => s.params)).toEqual([
        { table: "item", database: "dba", field: "id" },
        { table: "item", database: "dbb", field: "id" },
      ]),
    );
  });

  it("keeps the files at the top and names no database with one database", async () => {
    const { view, sent } = await browser([file("shop", undefined)]);
    const rows = await walk(view);
    expect(rows[0].label).toBe("shop");
    expect(rows[0].id).toBe(["", "", "/w/shop.df"].join("\u0000"));
    void state.commands.get("oxabl.schema.showTable")?.(rows[1].node);
    await vi.waitFor(() => expect(sent.some((s) => s.method === "oxabl/tableUsage")).toBe(true));
    expect(sent.find((s) => s.method === "oxabl/tableUsage")?.params).toEqual({ table: "item" });
  });

  it("moves an open page to the new name of its database", async () => {
    const databases = [...TWO];
    const { view, sent } = await browser(databases);
    const dba = (id: string) => id.includes("dba\u0000/w/dba.df");
    await openPages(view, dba);
    await vi.waitFor(() => expect(sent.some((s) => s.method === "oxabl/fieldUsage")).toBe(true));
    await vi.waitFor(() => expect(sent.some((s) => s.method === "oxabl/indexUsage")).toBe(true));

    databases.splice(0, databases.length, file("dba", "shop"), file("dbb", "dbb"));
    const from = sent.length;
    await view.refresh();
    await vi.waitFor(() => expect(since(sent, from, "oxabl/indexUsage")).toHaveLength(1));
    expect(since(sent, from, "oxabl/schemaTable")).toEqual([{ database: "file:///w/dba.df", logicalName: "shop", table: "item" }]);
    expect(since(sent, from, "oxabl/tableUsage")).toEqual([{ table: "item", database: "shop" }]);
    expect(since(sent, from, "oxabl/fieldUsage")).toEqual([{ table: "item", database: "shop", field: "id" }]);
    expect(state.pages.map((page) => page.title).sort()).toEqual(["item (shop: dba)", "item.id (shop)"]);

    // The node of the new name shows the page that is open.
    await openPages(view, (id) => id.includes("shop\u0000/w/dba.df"));
    expect(state.pages).toHaveLength(2);
  });

  it("moves an open page to the one database that is left", async () => {
    const databases = [...TWO];
    const { view, sent } = await browser(databases);
    await openPages(view, (id) => id.includes("dba\u0000/w/shared.df"));
    await vi.waitFor(() => expect(sent.some((s) => s.method === "oxabl/fieldUsage")).toBe(true));
    await vi.waitFor(() => expect(sent.some((s) => s.method === "oxabl/indexUsage")).toBe(true));

    databases.splice(0, databases.length, file("shared", undefined));
    const from = sent.length;
    await view.refresh();
    await vi.waitFor(() => expect(since(sent, from, "oxabl/indexUsage")).toHaveLength(1));
    expect(since(sent, from, "oxabl/tableUsage")).toEqual([{ table: "item" }]);
    expect(since(sent, from, "oxabl/fieldUsage")).toEqual([{ table: "item", field: "id" }]);
    expect(state.pages.map((page) => page.title).sort()).toEqual(["item (shared)", "item.id (shared)"]);
  });

  it("says so when no one database answers for an open page", async () => {
    const databases = [...TWO];
    const { view, sent } = await browser(databases);
    await openPages(view, (id) => id.includes("dba\u0000/w/shared.df"));
    await vi.waitFor(() => expect(sent.some((s) => s.method === "oxabl/fieldUsage")).toBe(true));
    await vi.waitFor(() => expect(sent.some((s) => s.method === "oxabl/indexUsage")).toBe(true));

    databases.splice(0, databases.length, file("shared", "dbb"), file("shared", "dbc"));
    const from = sent.length;
    await view.refresh();
    await vi.waitFor(() => {
      for (const page of state.pages) {
        expect(page.webview.html).toContain("is no longer a database of the schema");
      }
    });
    expect(sent.slice(from).map((s) => s.method)).toEqual(["oxabl/schema"]);
  });
});
