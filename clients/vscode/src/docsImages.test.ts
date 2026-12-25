import * as fs from "node:fs";
import * as os from "node:os";
import * as path from "node:path";
import { afterEach, beforeEach, describe, expect, it } from "vitest";

import { DocsCache } from "./docsCache";
import { type ImageOutcome, ImageSession, type ImageSessionOptions, imageMessage, imageRefOf, sniffImage } from "./docsImages";
import { DocsStub, gifImage, jpegImage, pngImage, webpImage } from "./docsStub";

const BUNDLE = "openedge-abl-reference-128";
const PAGE = { bundle: BUNDLE, page: "A-widget.html" };
const DAY = 24 * 60 * 60 * 1000;
const MIB = 1024 * 1024;

let stub: DocsStub;
let other: DocsStub;
let dir: string;
let clock: number;

beforeEach(async () => {
  stub = await DocsStub.start();
  other = await DocsStub.start();
  dir = fs.mkdtempSync(path.join(os.tmpdir(), "oxabl-img-"));
  clock = Date.UTC(2026, 0, 1);
});

afterEach(async () => {
  await stub.stop();
  await other.stop();
  fs.rmSync(dir, { recursive: true, force: true });
});

function options(more: Partial<ImageSessionOptions> = {}): ImageSessionOptions {
  return {
    cache: new DocsCache(dir, { now: () => clock }),
    apiBase: stub.base,
    allowHttp: true,
    extensionVersion: "9.8.7",
    maxAgeMs: () => 30 * DAY,
    enabled: true,
    timeoutMs: 2000,
    ...more,
  };
}

/** The address of an image as a page of the site names it. */
function src(name: string, bundle = BUNDLE): string {
  return `https://docs-be.progress.com/bundle/${bundle}/page/${name}?_LANG=enus`;
}

function session(names: string[], more: Partial<ImageSessionOptions> = {}): ImageSession {
  return new ImageSession(
    options(more),
    PAGE,
    names.map((name) => ({ src: name.includes(":") || name.startsWith("/") || name.startsWith(".") ? name : src(name), alt: "" })),
  );
}

/** Load every image of a session and give the outcomes in the order of the page. */
async function load(s: ImageSession): Promise<ImageOutcome[]> {
  const outcomes: ImageOutcome[] = [];
  await s.start((index, outcome) => (outcomes[index] = outcome));
  return outcomes;
}

const kinds = (outcomes: ImageOutcome[]) => outcomes.map((o) => o.kind);

function serve(name: string, body: Buffer = pngImage(), type = "image/png"): void {
  stub.images.set(`${BUNDLE}/${name}`, { body, type });
}

/** Wait for a fact of the test, with no limit of its own: the limit of the test is the limit. */
async function until(fact: () => boolean): Promise<void> {
  while (!fact()) {
    await new Promise((resolve) => setImmediate(resolve));
  }
}

function imageFiles(): string[] {
  const images = path.join(dir, BUNDLE, "images");
  return fs.existsSync(images) ? fs.readdirSync(images).map((name) => path.join(images, name)) : [];
}

describe("the images of a page", () => {
  it("are asked for with the headers of the extension and given as bytes", async () => {
    serve("a.gif", gifImage(), "image/gif");
    serve("b.png", pngImage());
    serve("c.jpg", jpegImage(), "image/jpeg");
    serve("d.webp", webpImage(), "image/webp");
    const outcomes = await load(session(["a.gif", "b.png", "c.jpg", "d.webp"]));
    expect(kinds(outcomes)).toEqual(["ok", "ok", "ok", "ok"]);
    expect(outcomes.map((o) => (o.kind === "ok" ? [o.type, o.recode] : []))).toEqual([
      ["image/gif", true],
      ["image/png", true],
      ["image/jpeg", false],
      ["image/webp", false],
    ]);
    expect(outcomes[0].kind === "ok" && outcomes[0].bytes.equals(gifImage())).toBe(true);
    expect(stub.urls.sort()).toEqual(["a.gif", "b.png", "c.jpg", "d.webp"].map((n) => `/bundle/${BUNDLE}/page/${n}?_LANG=enus`));
    expect(stub.requests[0].userAgent).toBe("oxabl-vscode/9.8.7");
    expect(stub.requests[0].accept).toBe("image/gif, image/png, image/jpeg, image/webp");
    expect(imageMessage(0, outcomes[0])).toEqual({ index: 0, src: `data:image/gif;base64,${gifImage().toString("base64")}`, recode: true });
  });

  it("are asked for once, also for two pages and two places of one page", async () => {
    serve("a.png");
    expect(kinds(await load(session(["a.png", "a.png"])))).toEqual(["ok", "ok"]);
    expect(kinds(await load(session(["a.png"])))).toEqual(["ok"]);
    expect(stub.requests).toHaveLength(1);
  });

  it("are not asked for again when the webview reloads", async () => {
    const s = session(["a.png", "b.png"]);
    serve("a.png");
    expect(kinds(await load(s))).toEqual(["ok", "failed"]);
    expect(kinds(await load(s))).toEqual(["ok", "failed"]);
    expect(stub.requests).toHaveLength(2);
  });

  it("are kept below the directory of the bundle, by a hash name", async () => {
    serve("a.png");
    await load(session(["a.png"]));
    const files = imageFiles();
    expect(files).toHaveLength(1);
    expect(path.basename(files[0])).toMatch(/^[0-9a-f]{64}\.img$/);
  });

  it("are asked for again after the age limit, and the old copy is shown when that fails", async () => {
    serve("a.png");
    await load(session(["a.png"]));
    clock += 31 * DAY;
    serve("a.png", pngImage(5, 5));
    const fresh = await load(session(["a.png"]));
    expect(fresh[0].kind === "ok" && sniffImage(fresh[0].bytes)?.width).toBe(5);
    clock += 31 * DAY;
    await stub.stop();
    expect(kinds(await load(session(["a.png"])))).toEqual(["ok"]);
  });

  it("say offline when the site cannot be reached and no copy is there", async () => {
    serve("a.png");
    await load(session(["a.png"]));
    await stub.stop();
    expect(kinds(await load(session(["a.png", "b.png"])))).toEqual(["ok", "offline"]);
  });

  it("are not asked for and not read with the setting off", async () => {
    serve("a.png");
    await load(session(["a.png"]));
    const outcomes = await load(session(["a.png", "b.png"], { enabled: false }));
    expect(kinds(outcomes)).toEqual(["off", "off"]);
    expect(stub.requests).toHaveLength(1);
    expect(imageMessage(1, outcomes[1])).toEqual({ index: 1, note: expect.stringContaining("oxabl.docs.images") });
  });
});

describe("an answer that is not an image to show", () => {
  it.each([
    ["HTTP 404", { status: 404, body: pngImage() }, "failed"],
    ["a wrong content type", { body: pngImage(), type: "text/plain" }, "unsupported"],
    ["an HTML page with status 200", { body: Buffer.from("<!DOCTYPE html><p>Sorry</p>"), type: "text/html" }, "unsupported"],
    ["HTML that says it is an image", { body: Buffer.from("<!DOCTYPE html><p>Sorry</p>"), type: "image/png" }, "unsupported"],
    ["a truncated image", { body: pngImage().subarray(0, 20), type: "image/png" }, "unsupported"],
    [
      "an SVG with a script",
      { body: Buffer.from('<svg xmlns="http://www.w3.org/2000/svg"><script>alert(1)</script></svg>'), type: "image/svg+xml" },
      "unsupported",
    ],
    ["too many bytes, with Content-Length", { body: pngImage(2, 2, { padding: 2 * MIB }) }, "too-large"],
    ["too many bytes, with no Content-Length", { body: pngImage(2, 2, { padding: 2 * MIB }), chunked: true }, "too-large"],
    ["too many pixels on a side", { body: pngImage(9000, 10) }, "too-large"],
    ["too many pixels", { body: pngImage(8000, 8000) }, "too-large"],
    ["a GIF with a huge screen", { body: gifImage(65535, 65535), type: "image/gif" }, "too-large"],
  ])("%s is neither shown nor stored", async (_name, answer, kind) => {
    stub.images.set(`${BUNDLE}/a.png`, answer);
    expect(kinds(await load(session(["a.png"])))).toEqual([kind]);
    expect(imageFiles()).toEqual([]);
  });

  it("a slow image ends at its time limit", async () => {
    stub.images.set(`${BUNDLE}/a.png`, { body: pngImage(), drip: true });
    expect(kinds(await load(session(["a.png"], { timeoutMs: 200 })))).toEqual(["failed"]);
  });

  it("an image with an SVG name is not asked for", async () => {
    expect(kinds(await load(session(["a.svg"])))).toEqual(["refused"]);
    expect(stub.requests).toHaveLength(0);
  });
});

describe("the address of an image", () => {
  it("is followed to the same origin only", async () => {
    serve("b.png");
    other.images.set(`${BUNDLE}/a.png`, { body: pngImage() });
    stub.images.set(`${BUNDLE}/same.png`, { location: `/bundle/${BUNDLE}/page/b.png` });
    stub.images.set(`${BUNDLE}/away.png`, { location: `${other.base}/bundle/${BUNDLE}/page/a.png` });
    expect(kinds(await load(session(["same.png", "away.png"])))).toEqual(["ok", "refused"]);
    expect(other.requests).toHaveLength(0);
  });

  it.each([
    ["another host", "https://example.invalid/bundle/b/page/a.png"],
    ["another loopback server", "OTHER"],
    ["http", "http://docs-be.progress.com/bundle/b/page/a.png"],
    ["file", "file:///etc/a.png"],
    ["data", "data:image/png;base64,AAAA"],
    ["a path with ..", "../../b/page/a.png"],
    ["an encoded ..", "https://docs-be.progress.com/bundle/b/%2e%2E/a.png"],
    ["another path of the site", "/api/bundle/a.png"],
    ["a name with a slash", "https://docs-be.progress.com/bundle/b/page/a%2Fb.png"],
    ["no image name", "https://docs-be.progress.com/bundle/b/page/a.html"],
    ["a user in the address", "https://x@docs-be.progress.com/bundle/b/page/a.png"],
  ])("of %s asks for nothing", async (_name, address) => {
    const given = address === "OTHER" ? `${other.base}/bundle/b/page/a.png` : address;
    expect(imageRefOf(given, PAGE, stub.base)).toBeUndefined();
  });

  it("is read against the page, and built from the bundle and the name", () => {
    const ref = { bundle: BUNDLE, name: "a.gif" };
    expect(imageRefOf("a.gif", PAGE, stub.base)).toEqual(ref);
    expect(imageRefOf(`/bundle/${BUNDLE}/page/a.gif?x=1#y`, PAGE, stub.base)).toEqual(ref);
    expect(imageRefOf(src("a.gif"), PAGE, stub.base)).toEqual(ref);
    expect(imageRefOf(`${stub.base}/bundle/${BUNDLE}/page/a.gif`, PAGE, stub.base)).toEqual(ref);
  });

  it("asks for nothing when it is refused", async () => {
    const outcomes = await load(session(["https://example.invalid/bundle/b/page/a.png", "data:image/png;base64,AAAA"]));
    expect(kinds(outcomes)).toEqual(["refused", "refused"]);
    expect(stub.requests).toHaveLength(0);
  });
});

describe("the limits of a page", () => {
  const names = (count: number) => Array.from({ length: count }, (_, i) => `i${i}.png`);

  it("ask for 50 images of 200", async () => {
    names(200).forEach((name) => serve(name));
    const outcomes = await load(session(names(200)));
    expect(stub.requests).toHaveLength(50);
    expect(kinds(outcomes).filter((k) => k === "ok")).toHaveLength(50);
    expect(kinds(outcomes).slice(50)).toEqual(Array.from({ length: 150 }, () => "over-page-limit"));
  });

  it("show 16 MiB of images at most", async () => {
    const body = pngImage(2, 2, { padding: 2 * MIB - 100 });
    names(20).forEach((name) => serve(name, body));
    const outcomes = await load(session(names(20)));
    expect(kinds(outcomes).filter((k) => k === "ok")).toHaveLength(8);
    expect(kinds(outcomes).filter((k) => k === "over-page-limit")).toHaveLength(12);
    // The four that run when the limit is passed are the most that go to waste.
    expect(stub.requests.length).toBeLessThanOrEqual(12);
  });

  it("run 4 requests at once", async () => {
    let release = () => {};
    const hold = new Promise<void>((resolve) => (release = resolve));
    names(30).forEach((name) => stub.images.set(`${BUNDLE}/${name}`, { body: pngImage(), hold }));
    const done = load(session(names(30)));
    await until(() => stub.requests.length >= 4);
    release();
    expect(kinds(await done)).toEqual(Array.from({ length: 30 }, () => "ok"));
    expect(stub.maxOpenImages).toBe(4);
  });

  it("send no request that waits after a cancel, and give no more answers", async () => {
    let release = () => {};
    const hold = new Promise<void>((resolve) => (release = resolve));
    names(30).forEach((name) => stub.images.set(`${BUNDLE}/${name}`, { body: pngImage(), hold }));
    // The time limit of an image is past that of the test, so only the cancel can cut a request.
    const s = session(names(30), { timeoutMs: 600_000 });
    const delivered: number[] = [];
    const done = s.start((index) => delivered.push(index));
    await until(() => stub.requests.length === 4);
    s.cancel();
    // The requests that run are cut: the session ends while the server still holds them.
    await done;
    release();
    expect(delivered).toEqual([]);
    expect(stub.requests).toHaveLength(4);
    expect(imageFiles()).toEqual([]);
  });

  it("send no request after a cancel that comes while the cache is read", async () => {
    serve("a.png");
    const s = session(["a.png"]);
    const done = s.start(() => {});
    s.cancel();
    await done;
    expect(stub.requests).toEqual([]);
  });
});

describe("the cache of images", () => {
  it.each([
    ["is cut short", (bytes: Buffer) => bytes.subarray(0, bytes.length - 3)],
    ["has a changed byte", (bytes: Buffer) => Buffer.concat([bytes.subarray(0, bytes.length - 1), Buffer.from([bytes[bytes.length - 1] ^ 1])])],
    ["has no header line", (bytes: Buffer) => bytes.subarray(bytes.indexOf(10) + 1)],
    ["is empty", () => Buffer.alloc(0)],
  ])("asks again for an entry that %s, and never shows it", async (_name, damage) => {
    serve("a.png");
    await load(session(["a.png"]));
    const [file] = imageFiles();
    fs.writeFileSync(file, damage(fs.readFileSync(file)));
    const again = await load(session(["a.png"]));
    expect(again[0].kind === "ok" && again[0].bytes.equals(pngImage())).toBe(true);
    expect(stub.requests).toHaveLength(2);
    // With no site, the damaged entry is not the answer either.
    fs.writeFileSync(file, damage(fs.readFileSync(file)));
    await stub.stop();
    expect(kinds(await load(session(["a.png"])))).toEqual(["offline"]);
  });

  it("removes the oldest images when it passes its size limit", async () => {
    const cache = new DocsCache(dir, { maxBytes: 3000, now: () => clock });
    for (const [i, name] of ["a.png", "b.png", "c.png"].entries()) {
      serve(name, pngImage(2, 2, { padding: 1200 }));
      await load(session([name], { cache }));
      for (const file of imageFiles()) {
        if (fs.statSync(file).mtimeMs > 1_000_000) {
          fs.utimesSync(file, i + 1, i + 1);
        }
      }
    }
    expect(await cache.size()).toBeLessThanOrEqual(3000);
    expect(await cache.getImage(BUNDLE, "a.png")).toBeUndefined();
    expect(await cache.getImage(BUNDLE, "c.png")).toBeDefined();
  });
});

describe("a re-encoded image", () => {
  const original = pngImage(4, 5, { padding: 500 });

  async function loaded(body = original, name = "a.png"): Promise<ImageSession> {
    serve(name, body);
    const s = session([name]);
    await load(s);
    return s;
  }

  it("takes the place of the original in the cache, with the time of the fetch", async () => {
    const s = await loaded();
    const fetched = clock;
    clock += DAY;
    expect(await s.recoded(0, webpImage(4, 5).toString("base64"))).toBe(true);
    const stored = await new DocsCache(dir).getImage(BUNDLE, "a.png");
    expect(stored).toMatchObject({ type: "image/webp", fetchedAt: fetched });
    const replayed = await load(s);
    expect(replayed[0].kind === "ok" && [replayed[0].type, replayed[0].recode]).toEqual(["image/webp", false]);
    expect(stub.requests).toHaveLength(1);
  });

  it.each([
    ["is not smaller", Buffer.concat([webpImage(4, 5), Buffer.alloc(original.length - webpImage(4, 5).length)])],
    ["is not WebP", pngImage(4, 5)],
    ["has another size", webpImage(5, 4)],
    ["is no image", Buffer.from("text")],
  ])("is not stored when it %s", async (_name, bytes) => {
    const s = await loaded();
    expect(await s.recoded(0, bytes.toString("base64"))).toBe(false);
    expect((await new DocsCache(dir).getImage(BUNDLE, "a.png"))?.type).toBe("image/png");
  });

  it("is taken only for an image that was to be re-encoded", async () => {
    const animated = await loaded(pngImage(4, 5, { padding: 500, animated: true }));
    expect(await animated.recoded(0, webpImage(4, 5).toString("base64"))).toBe(false);
    expect(await animated.recoded(7, webpImage(4, 5).toString("base64"))).toBe(false);
    animated.cancel();
    const s = await loaded(gifImage(4, 5, 2), "b.gif");
    expect(await s.recoded(0, webpImage(4, 5).toString("base64"))).toBe(false);
  });
});
