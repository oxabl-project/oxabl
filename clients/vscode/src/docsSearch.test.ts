import { describe, expect, it } from "vitest";

import { SearchIndex, editDistance } from "./docsSearch";
import type { TocEntry } from "./docsModel";

const entry = (title: string, page = `${title.replace(/\W+/g, "-")}.html`, path: string[] = []): TocEntry => ({
  title,
  bundle: "b",
  page,
  path,
});

const sample = [
  entry("SUBSTRING function"),
  entry("SUBSTITUTE function"),
  entry("STRING function"),
  entry("Progress.Lang.Object class"),
  entry("ToString( ) method"),
  entry("Message 12886 (12886)"),
  entry("Message 12887 (12887)"),
  entry("DEFINE VARIABLE statement"),
  entry("ABSOLUTE function"),
];

const titles = (index: SearchIndex, query: string) => index.search(query).map((hit) => hit.entry.title);

describe("the search", () => {
  const index = new SearchIndex(sample);

  it("finds an exact title first", () => {
    expect(titles(index, "substring function")[0]).toBe("SUBSTRING function");
    expect(titles(index, "SUBSTRING")[0]).toBe("SUBSTRING function");
  });

  it("finds a prefix", () => {
    expect(titles(index, "subst")).toEqual(expect.arrayContaining(["SUBSTRING function", "SUBSTITUTE function"]));
    expect(titles(index, "defin var")[0]).toBe("DEFINE VARIABLE statement");
  });

  it("finds an entry with one typo, a swap or a missing letter", () => {
    expect(titles(index, "substrign")).toContain("SUBSTRING function");
    expect(titles(index, "substrng")).toContain("SUBSTRING function");
    expect(titles(index, "absolutte")).toContain("ABSOLUTE function");
  });

  it("finds the word inside a name", () => {
    expect(titles(index, "tostring")).toContain("ToString( ) method");
    expect(titles(index, "object")).toContain("Progress.Lang.Object class");
  });

  it("matches a message number exactly, with no typo tolerance", () => {
    expect(titles(index, "12886")).toEqual(["Message 12886 (12886)"]);
    expect(titles(index, "(12886)")).toEqual(["Message 12886 (12886)"]);
  });

  it("needs every word of the query", () => {
    expect(titles(index, "substring class")).toEqual([]);
  });

  it("gives nothing for an empty query", () => {
    expect(index.search("   ")).toEqual([]);
  });
});

describe("the edit distance", () => {
  it("counts a swap of two letters as one edit", () => {
    expect(editDistance("form", "from", 2)).toBe(1);
    expect(editDistance("abc", "abd", 2)).toBe(1);
    expect(editDistance("abc", "xyz", 1)).toBeGreaterThan(1);
  });
});

describe("the search on a large bundle", () => {
  it("answers in under 100 ms on the index of 20,000 entries and 12,000 words", () => {
    const big: TocEntry[] = [];
    for (let i = 0; i < 20_000; i++) {
      big.push(entry(`Member${i % 397}Name${i % 31} method`, `p${i}.html`, ["Class", `K${i % 300}`]));
    }
    big.push(entry("SUBSTRING function"));
    const started = performance.now();
    const built = new SearchIndex(big);
    const buildMs = performance.now() - started;
    for (const query of ["substrign", "member12name3", "member12nmae3", "name", "zzzzzz"]) {
      const begin = performance.now();
      built.search(query);
      const took = performance.now() - begin;
      expect(took, `${query} took ${took} ms`).toBeLessThan(100);
    }
    expect(built.search("substrign")[0].entry.title).toBe("SUBSTRING function");
    // The index itself is built once, when the table is loaded.
    expect(buildMs).toBeLessThan(2000);
  });
});
