import * as fs from "node:fs";
import * as os from "node:os";
import * as path from "node:path";
import { afterEach, beforeEach, describe, expect, it } from "vitest";

import { DocsCache, fileSafe } from "./docsCache";
import { DocsService, docsBaseFrom, readPageHtml } from "./docsService";
import { DocsStub, tocEntry } from "./docsStub";

const BUNDLE = "openedge-abl-reference-128";
const DAY = 24 * 60 * 60 * 1000;

let stub: DocsStub;
let dir: string;
let clock: number;

function service(options: { maxAgeDays?: number; base?: string } = {}): DocsService {
  return new DocsService({
    cache: new DocsCache(dir, { now: () => clock }),
    apiBase: options.base ?? stub.base,
    allowHttp: true,
    extensionVersion: "9.8.7",
    maxAgeMs: () => (options.maxAgeDays ?? 30) * DAY,
    timeoutMs: 2000,
  });
}

beforeEach(async () => {
  stub = await DocsStub.start();
  dir = fs.mkdtempSync(path.join(os.tmpdir(), "oxabl-docs-"));
  clock = Date.UTC(2026, 0, 1);
  stub.tocs.set(BUNDLE, [
    tocEntry(BUNDLE, "Intro", "Intro.html"),
    tocEntry(BUNDLE, "Functions", null, [tocEntry(BUNDLE, "ABS function", "ABS-function.html")]),
  ]);
  stub.pages.set(`${BUNDLE}/ABS-function.html`, "<h1>ABS function</h1><p>Synthetic text.</p>");
});

afterEach(async () => {
  await stub.stop();
  fs.rmSync(dir, { recursive: true, force: true });
});

describe("the table of contents", () => {
  it("is one request, and gives the tree", async () => {
    const result = await service().toc(BUNDLE);
    expect(result.kind).toBe("ok");
    if (result.kind !== "ok") return;
    expect(result.nodes.map((n) => n.title)).toEqual(["Intro", "Functions"]);
    expect(result.nodes[1].children[0]).toMatchObject({ title: "ABS function", page: "ABS-function.html" });
    expect(stub.urls).toEqual([`/api/bundle/${BUNDLE}/toc?language=enus`]);
  });

  it("makes no request for a second open", async () => {
    await service().toc(BUNDLE);
    const again = await service().toc(BUNDLE);
    expect(again.kind).toBe("ok");
    expect(stub.requests).toHaveLength(1);
  });

  it("joins two opens that are at the same time into one request", async () => {
    const s = service();
    await Promise.all([s.toc(BUNDLE), s.toc(BUNDLE)]);
    expect(stub.requests).toHaveLength(1);
  });

  it("is read from the cache with no request by `cachedToc`", async () => {
    expect(await service().cachedToc(BUNDLE)).toBeUndefined();
    expect(stub.requests).toHaveLength(0);
    await service().toc(BUNDLE);
    expect((await service().cachedToc(BUNDLE))?.length).toBe(2);
    expect(stub.requests).toHaveLength(1);
  });

  it("is not stored when the answer is damaged", async () => {
    stub.tocs.set(BUNDLE, { not: "a list" });
    const result = await service().toc(BUNDLE);
    expect(result.kind).toBe("error");
    expect(await service().cachedToc(BUNDLE)).toBeUndefined();
  });

  it("is an error, not a tree, for a bundle the API does not know", async () => {
    const result = await service().toc("no-such-bundle");
    expect(result).toMatchObject({ kind: "error" });
  });

  it("refuses a bundle name that is not one, with no request", async () => {
    const result = await service().toc("../etc");
    expect(result.kind).toBe("error");
    expect(stub.requests).toHaveLength(0);
  });
});

describe("a page", () => {
  it("is fetched with the headers of a browser that names the extension", async () => {
    const result = await service().page(BUNDLE, "ABS-function.html");
    expect(result).toMatchObject({ kind: "ok", html: "<h1>ABS function</h1><p>Synthetic text.</p>", note: undefined });
    expect(stub.requests).toHaveLength(1);
    expect(stub.requests[0]).toEqual({
      url: `/bundle/${BUNDLE}/page/ABS-function.html`,
      accept: "application/json",
      userAgent: "oxabl-vscode/9.8.7",
    });
  });

  it("makes no request for a second open, also in a new service of the same cache", async () => {
    await service().page(BUNDLE, "ABS-function.html");
    const again = await service().page(BUNDLE, "ABS-function.html");
    expect(again).toMatchObject({ kind: "ok", note: undefined });
    expect(stub.requests).toHaveLength(1);
  });

  it("is read from the cache with no request by `peekPage`", async () => {
    expect(await service().peekPage(BUNDLE, "ABS-function.html")).toBeUndefined();
    expect(stub.requests).toHaveLength(0);
    await service().page(BUNDLE, "ABS-function.html");
    expect(await service().peekPage(BUNDLE, "ABS-function.html")).toContain("Synthetic text.");
    expect(stub.requests).toHaveLength(1);
  });

  it("is fetched again when it is older than the age limit", async () => {
    await service({ maxAgeDays: 7 }).page(BUNDLE, "ABS-function.html");
    clock += 6 * DAY;
    await service({ maxAgeDays: 7 }).page(BUNDLE, "ABS-function.html");
    expect(stub.requests).toHaveLength(1);
    clock += 2 * DAY;
    stub.pages.set(`${BUNDLE}/ABS-function.html`, "<p>New text.</p>");
    const fresh = await service({ maxAgeDays: 7 }).page(BUNDLE, "ABS-function.html");
    expect(fresh).toMatchObject({ kind: "ok", html: "<p>New text.</p>" });
    expect(stub.requests).toHaveLength(2);
  });

  it("says the bundle has no such page when the API answers 404", async () => {
    const result = await service().page(BUNDLE, "Nope-statement.html");
    expect(result).toEqual({ kind: "missing" });
    expect(await service().peekPage(BUNDLE, "Nope-statement.html")).toBeUndefined();
  });

  it("says the bundle has no such page when the API answers 200 with an error code", async () => {
    stub.pages.set(`${BUNDLE}/Gone.html`, "");
    stub.rawPage = '{"error_code":404}';
    expect(await service().page(BUNDLE, "Gone.html")).toEqual({ kind: "missing" });
  });

  it("is an error, and is not stored, when the answer is no page", async () => {
    stub.rawPage = "<html>not json</html>";
    const result = await service().page(BUNDLE, "ABS-function.html");
    expect(result.kind).toBe("error");
    expect(await service().peekPage(BUNDLE, "ABS-function.html")).toBeUndefined();
  });

  it("refuses a page name that could leave the cache, with no request", async () => {
    for (const name of ["../x.html", "a/b.html", ".h.html"]) {
      expect((await service().page(BUNDLE, name)).kind, name).toBe("error");
    }
    expect(stub.requests).toHaveLength(0);
  });
});

describe("offline", () => {
  it("shows a page that is cached, with a note, when the age limit has passed and the site is down", async () => {
    await service({ maxAgeDays: 7 }).page(BUNDLE, "ABS-function.html");
    clock += 10 * DAY;
    const dead = service({ maxAgeDays: 7, base: "http://127.0.0.1:1" });
    const result = await dead.page(BUNDLE, "ABS-function.html");
    expect(result).toMatchObject({ kind: "ok", html: "<h1>ABS function</h1><p>Synthetic text.</p>", note: "offline" });
  });

  it("says the view is offline for a page that is not cached", async () => {
    const dead = service({ base: "http://127.0.0.1:1" });
    expect(await dead.page(BUNDLE, "ABS-function.html")).toEqual({ kind: "offline" });
    expect(await dead.toc(BUNDLE)).toEqual({ kind: "offline" });
  });

  it("shows the table of contents from the cache with a note when the site is down", async () => {
    await service({ maxAgeDays: 7 }).toc(BUNDLE);
    clock += 10 * DAY;
    const result = await service({ maxAgeDays: 7, base: "http://127.0.0.1:1" }).toc(BUNDLE);
    expect(result).toMatchObject({ kind: "ok", note: "offline" });
  });

  it("shows a cached page with the other note when the site answers with an error", async () => {
    await service({ maxAgeDays: 7 }).page(BUNDLE, "ABS-function.html");
    clock += 10 * DAY;
    stub.status = 503;
    const result = await service({ maxAgeDays: 7 }).page(BUNDLE, "ABS-function.html");
    expect(result).toMatchObject({ kind: "ok", note: "error" });
  });
});

describe("the cache", () => {
  it("keeps the pages below the limit by removing the oldest", async () => {
    const small = new DocsCache(dir, { now: () => clock, maxBytes: 600 });
    for (let i = 0; i < 6; i++) {
      await small.put(BUNDLE, `P${i}.html`, "x".repeat(200));
      // The files differ in age by a second.
      const file = path.join(dir, BUNDLE, "pages", `P${i}.html.json`);
      fs.utimesSync(file, new Date(2026, 0, 1, 0, 0, i), new Date(2026, 0, 1, 0, 0, i));
    }
    expect(await small.size()).toBeLessThanOrEqual(600);
    expect(await small.get(BUNDLE, "P0.html")).toBeUndefined();
    expect(await small.get(BUNDLE, "P5.html")).toBeDefined();
  });

  it("is empty after clear, and the next open asks again", async () => {
    const s = service();
    await s.page(BUNDLE, "ABS-function.html");
    await s.cache.clear();
    expect(fs.existsSync(dir)).toBe(false);
    await s.page(BUNDLE, "ABS-function.html");
    expect(stub.requests).toHaveLength(2);
  });

  it("treats a damaged file as a miss", async () => {
    await service().page(BUNDLE, "ABS-function.html");
    fs.writeFileSync(path.join(dir, BUNDLE, "pages", "ABS-function.html.json"), "{ not json");
    expect(await service().peekPage(BUNDLE, "ABS-function.html")).toBeUndefined();
    const again = await service().page(BUNDLE, "ABS-function.html");
    expect(again.kind).toBe("ok");
  });
});

describe("a cache that cannot be written", () => {
  // A regular file where the cache directory should be: every write fails.
  function broken(errors: string[]): DocsService {
    const root = path.join(dir, "not-a-directory");
    fs.writeFileSync(root, "x");
    return new DocsService({
      cache: new DocsCache(root),
      apiBase: stub.base,
      allowHttp: true,
      extensionVersion: "9.8.7",
      maxAgeMs: () => 30 * DAY,
      timeoutMs: 2000,
      onCacheError: (message) => errors.push(message),
    });
  }

  it("still gives the page that was fetched, and says why it was not saved", async () => {
    const errors: string[] = [];
    const result = await broken(errors).page(BUNDLE, "ABS-function.html");
    expect(result).toMatchObject({ kind: "ok", note: undefined });
    expect(errors).toHaveLength(1);
    expect(errors[0]).toContain("could not be written");
  });

  it("still gives the table of contents that was fetched", async () => {
    const result = await broken([]).toc(BUNDLE);
    expect(result).toMatchObject({ kind: "ok", note: undefined });
  });
});

describe("a cached table of contents that is damaged", () => {
  const stored = (body: string) => {
    fs.mkdirSync(path.join(dir, BUNDLE), { recursive: true });
    fs.writeFileSync(path.join(dir, BUNDLE, "toc.json"), JSON.stringify({ fetchedAt: clock, body }));
  };

  it.each([
    ["an entry with no children list", "[{}]"],
    ["a title that is a number", '[{"title":3,"children":[]}]'],
    ["a page that is a number", '[{"title":"A","page":3,"children":[]}]'],
    ["a child that is not an object", '[{"title":"A","children":[1]}]'],
  ])("is a miss for %s, and the next open fetches it again", async (_name, body) => {
    stored(body);
    const s = service();
    expect(await s.cachedToc(BUNDLE)).toBeUndefined();
    const result = await s.toc(BUNDLE);
    expect(result.kind === "ok" && result.nodes.map((n) => n.title)).toEqual(["Intro", "Functions"]);
    expect(stub.requests).toHaveLength(1);
  });

  it("is used when it has the right shape", async () => {
    stored('[{"title":"A","children":[{"title":"B","page":"B.html","children":[]}]}]');
    const result = await service().toc(BUNDLE);
    expect(result.kind === "ok" && result.nodes[0].children[0].page).toBe("B.html");
    expect(stub.requests).toHaveLength(0);
  });
});

describe("the file name of a long page name", () => {
  it("stays inside the limit of a file name, keeps names apart and is read back", async () => {
    const a = `${"(".repeat(240)}a.html`;
    const b = `${"(".repeat(240)}b.html`;
    expect(Buffer.byteLength(fileSafe(a))).toBeLessThanOrEqual(150);
    expect(fileSafe(a)).not.toBe(fileSafe(b));
    const cache = new DocsCache(dir, { now: () => clock });
    await cache.put(BUNDLE, a, "A");
    await cache.put(BUNDLE, b, "B");
    expect((await cache.get(BUNDLE, a))?.body).toBe("A");
    expect((await cache.get(BUNDLE, b))?.body).toBe("B");
  });
});

describe("the API base", () => {
  const warnings: string[] = [];
  const warn = (m: string) => warnings.push(m);

  it("is the Progress host unless the test hook names a loopback address", () => {
    expect(docsBaseFrom(undefined, warn)).toEqual({ apiBase: "https://docs-be.progress.com", allowHttp: false });
    expect(docsBaseFrom("http://127.0.0.1:4000/", warn)).toEqual({ apiBase: "http://127.0.0.1:4000", allowHttp: true });
  });

  it("ignores a hook that names another host, and says so", () => {
    expect(docsBaseFrom("http://example.com", warn).apiBase).toBe("https://docs-be.progress.com");
    expect(warnings).toHaveLength(1);
  });

  it("does not follow http to another host", async () => {
    const result = await service({ base: "http://example.com" }).page(BUNDLE, "ABS-function.html");
    expect(result.kind).toBe("error");
    expect(stub.requests).toHaveLength(0);
  });
});

describe("the answer of a page", () => {
  it("is the html member", () => {
    expect(readPageHtml('{"html":"<p>x</p>","other":1}')).toBe("<p>x</p>");
  });
});
