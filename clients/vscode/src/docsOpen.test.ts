import * as fs from "node:fs";
import * as os from "node:os";
import * as path from "node:path";
import { afterEach, beforeEach, describe, expect, it } from "vitest";

import { DocsCache } from "./docsCache";
import { DOC_VERSIONS, kindOfBundle } from "./docsModel";
import { OPEN_ENTRY_COMMAND, type ServerEntry, entryOfArgument, isServerEntry, offerActions, resolveEntry } from "./docsOpen";
import { DocsService } from "./docsService";
import { DocsStub } from "./docsStub";

const [V122, V128, V13] = DOC_VERSIONS;

let stub: DocsStub;
let dir: string;
let service: DocsService;

beforeEach(async () => {
  stub = await DocsStub.start();
  dir = fs.mkdtempSync(path.join(os.tmpdir(), "oxabl-docs-open-"));
  service = new DocsService({
    cache: new DocsCache(dir),
    apiBase: stub.base,
    allowHttp: true,
    extensionVersion: "1.0.0",
    maxAgeMs: () => 1e12,
    timeoutMs: 2000,
  });
});

afterEach(async () => {
  await stub.stop();
  fs.rmSync(dir, { recursive: true, force: true });
});

const keyword: ServerEntry = {
  kind: "function",
  title: "ABS function",
  bundle: "reference",
  page: "ABS-function.html",
  member: null,
};

const member: ServerEntry = {
  kind: "member",
  title: "Demo.Thing:Frob",
  bundle: "api-reference",
  page: "Demo.Thing-class.html",
  member: { name: "Frob", kind: "method" },
};

describe("the page of a name", () => {
  it("is the page of the entry in the bundle of the version", async () => {
    stub.pages.set("openedge-abl-reference-128/ABS-function.html", "<h1>ABS</h1>");
    const resolved = await resolveEntry(service, V128, keyword);
    expect(resolved).toMatchObject({ kind: "page", bundle: "openedge-abl-reference-128", page: "ABS-function.html" });
    expect(stub.urls).toEqual(["/bundle/openedge-abl-reference-128/page/ABS-function.html"]);
  });

  it("uses the bundle of the other version when the version changes", async () => {
    stub.pages.set("abl-reference/ABS-function.html", "<h1>ABS</h1>");
    const resolved = await resolveEntry(service, V13, keyword);
    expect(resolved).toMatchObject({ kind: "page", bundle: "abl-reference", result: { kind: "ok" } });
  });

  it("says that the version lacks a page when the API has none, and sends no more than that request", async () => {
    const resolved = await resolveEntry(service, V122, keyword);
    expect(resolved).toMatchObject({ kind: "page", result: { kind: "missing" } });
    expect(stub.requests).toHaveLength(1);
  });

  it("says the version has no bundle for a page of the API reference, with no request", async () => {
    const resolved = await resolveEntry(service, V122, member);
    expect(resolved.kind).toBe("no-bundle");
    expect(stub.requests).toHaveLength(0);
    const offered = resolved.kind === "no-bundle" ? resolved.offers.map((a) => a.bundle) : [];
    expect(offered).toEqual(["openedge-abl-api-reference-128", "openedge-abl-api-reference"]);
  });
});

describe("the page of a member of a class", () => {
  const classPage =
    '<h1>Demo.Thing class</h1><a href="https://docs-be.progress.com/bundle/openedge-abl-api-reference-128/page/Frob-method.html">Frob( )</a>';

  it("is found from the page of the class, with two requests", async () => {
    stub.pages.set("openedge-abl-api-reference-128/Demo.Thing-class.html", classPage);
    stub.pages.set("openedge-abl-api-reference-128/Frob-method.html", "<h1>Frob method</h1>");
    const resolved = await resolveEntry(service, V128, member);
    expect(resolved).toMatchObject({ kind: "page", page: "Frob-method.html", note: undefined, result: { kind: "ok" } });
    expect(stub.urls).toEqual([
      "/bundle/openedge-abl-api-reference-128/page/Demo.Thing-class.html",
      "/bundle/openedge-abl-api-reference-128/page/Frob-method.html",
    ]);
  });

  it("makes no request for the class page when it is cached", async () => {
    stub.pages.set("openedge-abl-api-reference-128/Demo.Thing-class.html", classPage);
    stub.pages.set("openedge-abl-api-reference-128/Frob-method.html", "<h1>Frob method</h1>");
    await resolveEntry(service, V128, member);
    await resolveEntry(service, V128, member);
    expect(stub.requests).toHaveLength(2);
  });

  it("shows the class page with a note when it has no link for the member", async () => {
    stub.pages.set("openedge-abl-api-reference-128/Demo.Thing-class.html", "<h1>Demo.Thing class</h1>");
    const resolved = await resolveEntry(service, V128, member);
    expect(resolved).toMatchObject({ kind: "page", page: "Demo.Thing-class.html", result: { kind: "ok" } });
    expect(resolved.kind === "page" && resolved.note).toContain("Frob");
  });

  it("shows the class page with a note when the page of the member is missing", async () => {
    stub.pages.set("openedge-abl-api-reference-128/Demo.Thing-class.html", classPage);
    const resolved = await resolveEntry(service, V128, member);
    expect(resolved).toMatchObject({ kind: "page", page: "Demo.Thing-class.html" });
    expect(resolved.kind === "page" && resolved.note).toContain("could not be loaded");
  });
});

describe("the answer of the server", () => {
  it("is checked before it is used", () => {
    expect(isServerEntry(keyword)).toBe(true);
    expect(isServerEntry(member)).toBe(true);
    expect(isServerEntry({ ...keyword, bundle: "other" })).toBe(false);
    expect(isServerEntry({ ...member, member: { name: "x", kind: "field" } })).toBe(false);
    expect(isServerEntry({ ...member, member: { name: "x", kind: "constructor" } })).toBe(false);
    expect(isServerEntry({ ...member, member: { name: "x", kind: "toString" } })).toBe(false);
    expect(isServerEntry(null)).toBe(false);
    expect(isServerEntry("page")).toBe(false);
  });
});

describe("the offers for a page that a version lacks", () => {
  const demo = { bundle: "openedge-abl-reference-122", page: "Demo.Thing-class.html" };
  const opens = (actions: ReturnType<typeof offerActions>) => actions.filter((a) => a.action === "open").map((a) => a.bundle);

  it("name the API reference bundles for a page of the API reference, also when the version has no such bundle", () => {
    expect(opens(offerActions(demo, V122, "api-reference"))).toEqual(["openedge-abl-api-reference-128", "openedge-abl-api-reference"]);
  });

  it("name the reference bundles for a page of the reference", () => {
    expect(opens(offerActions(demo, V122, "reference"))).toEqual(["openedge-abl-reference-128", "abl-reference"]);
  });

  it("read the kind of a bundle from its name", () => {
    expect(kindOfBundle("openedge-abl-api-reference")).toBe("api-reference");
    expect(kindOfBundle("openedge-abl-reference-128")).toBe("reference");
  });
});

describe("the command that opens an entry", () => {
  const entry: ServerEntry = {
    kind: "member",
    title: "Progress.Lang.Object:ToString",
    bundle: "reference",
    page: "Progress.Lang.Object-class.html",
    member: { name: "ToString", kind: "method" },
  };

  it("has one name for the view and the commands that run it", () => {
    expect(OPEN_ENTRY_COMMAND).toBe("oxabl.docs.openEntry");
  });

  it("takes an answer of oxabl/docEntry", () => {
    expect(entryOfArgument(entry)).toBe(entry);
  });

  it("refuses an argument that is no entry", () => {
    for (const value of [undefined, null, "ToString", {}, { ...entry, page: 3 }, { ...entry, bundle: "other" }]) {
      expect(entryOfArgument(value)).toBeUndefined();
    }
  });
});
