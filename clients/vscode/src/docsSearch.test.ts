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

describe("the cost of a search on a large bundle", () => {
  const big: TocEntry[] = [];
  for (let i = 0; i < 20_000; i++) {
    big.push(entry(`Member${i % 397}Name${i % 31} method`, `p${i}.html`, ["Class", `K${i % 300}`]));
  }
  big.push(entry("SUBSTRING function"));
  const built = new SearchIndex(big);
  // The words of the index. A scan over all of them for each query word is the most a query may do.
  const words = built.wordCount;

  it("reads each word of the index at most twice for a query word", () => {
    for (const query of ["member12name3", "name", "substring", "substrign", "member12nmae3", "zzzzzz"]) {
      built.search(query);
      const cost = built.lastCost;
      expect(cost.wordsVisited, `${query}: ${JSON.stringify(cost)}`).toBeLessThanOrEqual(2 * words);
    }
  });

  it("runs no edit distance for a word that matches, and at most two for each word of the index otherwise", () => {
    for (const query of ["member12name3", "name", "substring"]) {
      built.search(query);
      expect(built.lastCost.distances, query).toBe(0);
    }
    for (const query of ["substrign", "member12nmae3", "zzzzzz"]) {
      built.search(query);
      const cost = built.lastCost;
      expect(cost.distances, `${query}: ${JSON.stringify(cost)}`).toBeGreaterThan(0);
      expect(cost.distances, `${query}: ${JSON.stringify(cost)}`).toBeLessThanOrEqual(2 * words);
    }
  });

  it("still ranks the typo of a short word first", () => {
    expect(built.search("substrign")[0].entry.title).toBe("SUBSTRING function");
  });
});
