import * as fs from "node:fs";
import * as os from "node:os";
import * as path from "node:path";
import { afterEach, beforeEach, describe, expect, it } from "vitest";

import { DocsCache } from "./docsCache";
import { DOC_VERSIONS } from "./docsModel";
import { DocsService } from "./docsService";
import { DocsStub } from "./docsStub";
import { ProversionCache } from "./docsConfig";
import { native } from "./testPaths";
import { describeFromCache, descriptionOf, docPageOf, escapeMarkdown, versionForHover, withDescription } from "./docsHover";

const HOVER =
  "**ACCUM function**\n\nAn ABL built-in function. [Progress documentation](https://docs-be.progress.com/bundle/abl-reference/page/ACCUM-function.html)";

describe("the page of a hover", () => {
  it("is the page that the documentation link names", () => {
    expect(docPageOf(HOVER)).toBe("ACCUM-function.html");
  });

  it("is none for a hover with no such link", () => {
    expect(docPageOf("```abl\nDEFINE VARIABLE x AS INTEGER\n```")).toBeUndefined();
    expect(docPageOf("[Progress documentation](https://example.com/x)")).toBeUndefined();
  });
});

describe("the description of a page", () => {
  const page = (body: string) => `<article><h1>Title</h1><div class="body">${body}</div></article>`;

  it("is the first sentence of the first paragraph after the title, as plain text", () => {
    expect(descriptionOf(page('<section><p class="p">Returns the <code>sum</code> of &amp; the values. It also does more.</p></section>'))).toBe(
      "Returns the sum of & the values.",
    );
  });

  it("skips a table, a code block and a definition list before the paragraph", () => {
    const body =
      "<table><tr><td><p>Cell text in a table that is long.</p></td></tr></table>" +
      "<pre><code>CODE LINE</code></pre><dl><dd><p>Term that is long enough.</p></dd></dl>" +
      "<p>The real description.</p>";
    expect(descriptionOf(page(body))).toBe("The real description.");
  });

  it("skips a paragraph too short to be a sentence", () => {
    expect(descriptionOf(page("<p>Note</p><p>A real sentence here.</p>"))).toBe("A real sentence here.");
  });

  it("is cut at a word when it is long", () => {
    const long = `${"word ".repeat(100)}end.`;
    const text = descriptionOf(page(`<p>${long}</p>`)) ?? "";
    expect(text.length).toBeLessThanOrEqual(240);
    expect(text.endsWith("…")).toBe(true);
  });

  it("is none for a page with no paragraph", () => {
    expect(descriptionOf(page("<table><tr><td>x</td></tr></table>"))).toBeUndefined();
    expect(descriptionOf("")).toBeUndefined();
  });
});

describe("the hover with a description", () => {
  it("puts the description under the title and keeps the link", () => {
    expect(withDescription(HOVER, "Returns the sum.")).toBe(
      "**ACCUM function**\n\nReturns the sum\\.\n\nAn ABL built-in function. [Progress documentation](https://docs-be.progress.com/bundle/abl-reference/page/ACCUM-function.html)",
    );
  });

  it("is the hover itself, with no empty line, when there is no description", () => {
    expect(withDescription(HOVER, undefined)).toBe(HOVER);
    expect(withDescription(HOVER, "")).toBe(HOVER);
  });

  it("cannot take Markdown or HTML from the page", () => {
    const out = withDescription(HOVER, "Use *this* [link](https://x.example) <b>now</b> `code`.");
    expect(out).not.toMatch(/(^|[^\\])\[link\]\(/);
    expect(out).not.toContain("<b>");
    expect(escapeMarkdown("a_b*c")).toBe("a\\_b\\*c");
  });
});

describe("the hover with the cache of the documentation view", () => {
  const V128 = DOC_VERSIONS[1];
  const BUNDLE = V128.reference;
  const hover =
    "**ABS function**\n\nAn ABL built-in function. [Progress documentation](https://docs-be.progress.com/bundle/abl-reference/page/ABS-function.html)";
  let stub: DocsStub;
  let dir: string;
  let service: DocsService;

  beforeEach(async () => {
    stub = await DocsStub.start();
    dir = fs.mkdtempSync(path.join(os.tmpdir(), "oxabl-docs-hover-"));
    stub.pages.set(`${BUNDLE}/ABS-function.html`, "<h1>ABS function</h1><p>Returns the absolute value. More text.</p>");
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

  it("shows the title, one line of description and the link once the page is in the cache", async () => {
    await service.page(BUNDLE, "ABS-function.html");
    stub.requests.length = 0;
    const out = await describeFromCache(service, V128, hover);
    expect(out).toBe(
      "**ABS function**\n\nReturns the absolute value\\.\n\nAn ABL built-in function. [Progress documentation](https://docs-be.progress.com/bundle/abl-reference/page/ABS-function.html)",
    );
    expect(stub.requests).toHaveLength(0);
  });

  it("gives the title and the link only, with no empty line and no request, when the page is not cached", async () => {
    expect(await describeFromCache(service, V128, hover)).toBe(hover);
    expect(stub.requests).toHaveLength(0);
  });

  it("gives the title and the link only when the cache holds the page of another version", async () => {
    await service.page(BUNDLE, "ABS-function.html");
    stub.requests.length = 0;
    expect(await describeFromCache(service, DOC_VERSIONS[2], hover)).toBe(hover);
    expect(stub.requests).toHaveLength(0);
  });

  it("gives the hover back when the page has no description", async () => {
    stub.pages.set(`${BUNDLE}/ABS-function.html`, "<h1>ABS function</h1><table><tr><td>x</td></tr></table>");
    await service.page(BUNDLE, "ABS-function.html");
    stub.requests.length = 0;
    expect(await describeFromCache(service, V128, hover)).toBe(hover);
    expect(stub.requests).toHaveLength(0);
  });

  it("leaves a hover with no documentation link alone", async () => {
    const plain = "```abl\nDEFINE VARIABLE x AS INTEGER\n```";
    expect(await describeFromCache(service, V128, plain)).toBe(plain);
  });
});

describe("the version of a hover", () => {
  const files: Record<string, string> = {
    [native("/work/a/oxabl.toml")]: '[workspace.preprocessor]\nproversion = "12.8"\n',
    [native("/work/b/oxabl.toml")]: '[workspace.preprocessor]\nproversion = "12.2"\n',
  };
  const proversions = () => new ProversionCache(async (file) => files[file]);
  const base = { override: undefined, setting: "auto" };

  it("is the version of the project of the hovered document, not of the active editor", async () => {
    const cache = proversions();
    const hovered = (docDir: string) => versionForHover({ ...base, docDir, fallbackDir: native("/work/a/src"), proversions: cache });
    expect((await hovered(native("/work/b/src"))).id).toBe("12.2");
    expect((await hovered(native("/work/a/src"))).id).toBe("12.8");
  });

  it("falls back to the active editor for a document with no directory", async () => {
    const version = await versionForHover({ ...base, docDir: undefined, fallbackDir: native("/work/b/src"), proversions: proversions() });
    expect(version.id).toBe("12.2");
  });

  it("is the person's choice over the project, and the setting over auto", async () => {
    const cache = proversions();
    const choice = DOC_VERSIONS[2];
    expect((await versionForHover({ ...base, override: choice, docDir: native("/work/b/src"), fallbackDir: undefined, proversions: cache })).id).toBe("13");
    expect((await versionForHover({ override: undefined, setting: "13", docDir: native("/work/b/src"), fallbackDir: undefined, proversions: cache })).id).toBe("13");
  });

  it("reads no file for a second hover in the same directory", async () => {
    let reads = 0;
    const cache = new ProversionCache(async (file) => {
      reads++;
      return files[file];
    });
    const hover = () => versionForHover({ ...base, docDir: native("/work/a/src"), fallbackDir: undefined, proversions: cache });
    await hover();
    const first = reads;
    await hover();
    expect(reads).toBe(first);
  });
});
