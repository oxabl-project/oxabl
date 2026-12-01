import { describe, expect, it } from "vitest";

import {
  DOC_VERSIONS,
  DocsError,
  chooseVersion,
  flattenToc,
  isPageName,
  messageNumberOf,
  nearestVersions,
  pageRefOf,
  parseProversion,
  parseToc,
} from "./docsModel";
import { tocEntry } from "./docsStub";

describe("the version of the documentation", () => {
  it("reads PROVERSION with two or three parts", () => {
    expect(parseProversion("12.8")).toEqual([12, 8]);
    expect(parseProversion(" 12.8.1 ")).toEqual([12, 8]);
    expect(parseProversion("twelve")).toBeUndefined();
    expect(parseProversion("12")).toBeUndefined();
  });

  it("opens the bundle of the project's version", () => {
    expect(chooseVersion("12.8", "auto")).toEqual({ version: DOC_VERSIONS[1], note: undefined });
    expect(chooseVersion("12.2", "auto").version.id).toBe("12.2");
    expect(chooseVersion("13.0", "auto").version.id).toBe("13");
    expect(chooseVersion("13.1", "auto").note).toBeUndefined();
  });

  it("takes the newest bundle at or below a version that has none, and says so", () => {
    const choice = chooseVersion("12.5", "auto");
    expect(choice.version.id).toBe("12.2");
    expect(choice.note).toContain("12.5");
    const old = chooseVersion("11.7", "auto");
    expect(old.version.id).toBe("12.2");
    expect(old.note).toContain("11.7");
  });

  it("follows a version named in the setting before PROVERSION", () => {
    expect(chooseVersion("12.2", "13").version.id).toBe("13");
  });

  it("opens the latest bundle with a note when there is no usable PROVERSION", () => {
    expect(chooseVersion(undefined, "auto").version.id).toBe("13");
    expect(chooseVersion(undefined, "auto").note).toContain("PROVERSION");
    expect(chooseVersion("soon", "auto").note).toContain('"soon"');
  });

  it("lists the other versions nearest first", () => {
    expect(nearestVersions(DOC_VERSIONS[1]).map((v) => v.id)).toEqual(["12.2", "13"]);
    expect(nearestVersions(DOC_VERSIONS[2]).map((v) => v.id)).toEqual(["12.8", "12.2"]);
  });
});

describe("a documentation URL", () => {
  it("gives the bundle, the page and the anchor", () => {
    expect(pageRefOf("https://docs-be.progress.com/bundle/abl-reference/page/ACCUM-function.html#syntax")).toEqual({
      bundle: "abl-reference",
      page: "ACCUM-function.html",
      anchor: "syntax",
    });
  });

  it("gives nothing for another shape", () => {
    expect(pageRefOf("https://docs-be.progress.com/bundle/abl-reference")).toBeUndefined();
    expect(pageRefOf("https://example.com/other")).toBeUndefined();
    expect(pageRefOf("not a url")).toBeUndefined();
    expect(pageRefOf("https://h/bundle/a/page/b.html%2f..%2fc.html")).toBeUndefined();
  });

  it("refuses a page name that could leave its directory", () => {
    for (const bad of ["../x.html", "a/b.html", "a\\b.html", ".hidden.html", "x.txt", "a b.html", ""]) {
      expect(isPageName(bad), bad).toBe(false);
    }
    expect(isPageName("Progress.Lang.Object-class.html")).toBe(true);
  });
});

describe("a table of contents", () => {
  const toc = [
    tocEntry("b", "Intro", "Intro.html"),
    tocEntry("b", "Functions", null, [tocEntry("b", "ABS function", "ABS-function.html")]),
  ];

  it("keeps the tree and the page of each node", () => {
    const nodes = parseToc(toc);
    expect(nodes.map((n) => [n.title, n.page, n.children.length])).toEqual([
      ["Intro", "Intro.html", 0],
      ["Functions", undefined, 1],
    ]);
    expect(flattenToc(nodes, "b")).toEqual([
      { title: "Intro", bundle: "b", page: "Intro.html", path: [] },
      { title: "ABS function", bundle: "b", page: "ABS-function.html", path: ["Functions"] },
    ]);
  });

  it("fails on a shape it does not know, so a damaged answer gives no tree", () => {
    for (const bad of [{}, "x", [1], [{ url: "x" }], [{ title: "t", childEntries: "x" }]]) {
      expect(() => parseToc(bad), JSON.stringify(bad)).toThrow(DocsError);
    }
  });

  it("stops at a table that is nested too deep", () => {
    let deep: unknown[] = [];
    for (let i = 0; i < 60; i++) {
      deep = [{ title: "t", childEntries: deep }];
    }
    expect(() => parseToc(deep)).toThrow(DocsError);
  });
});

describe("a message number", () => {
  it("is read from a number, a parenthesised number and the end of a line", () => {
    expect(messageNumberOf("12886")).toBe(12886);
    expect(messageNumberOf("(12886)")).toBe(12886);
    expect(messageNumberOf("Cannot find it (293)")).toBe(293);
    expect(messageNumberOf("no number")).toBeUndefined();
    expect(messageNumberOf("1234567")).toBeUndefined();
  });
});
