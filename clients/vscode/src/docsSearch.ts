// Typo-tolerant search over the table of contents of a bundle. The index is
// built from the titles of the table on the person's machine; it holds no
// page. Like `docsModel.ts`, this module has no `vscode` import.

import type { TocEntry } from "./docsModel";

export interface SearchHit {
  entry: TocEntry;
  score: number;
}

/** What one search did, as counts, so a test can bound the work without a clock. */
export interface SearchCost {
  /** Words of the index that the search looked at, counted for each query word and each scan. */
  wordsVisited: number;
  /** Calls of the edit distance. */
  distances: number;
}

/** What `build` makes: the words of every title and the entries they name. */
export class SearchIndex {
  private readonly entries: TocEntry[];
  /** The distinct words, sorted, each with the ids of the entries that hold it. */
  private readonly words: string[];
  private readonly postings: number[][];
  /** The cost of the last `search`. */
  lastCost: SearchCost = { wordsVisited: 0, distances: 0 };

  constructor(entries: TocEntry[]) {
    this.entries = entries;
    const byWord = new Map<string, number[]>();
    entries.forEach((entry, id) => {
      for (const word of new Set(wordsOf(entry.title))) {
        const list = byWord.get(word);
        if (list) {
          list.push(id);
        } else {
          byWord.set(word, [id]);
        }
      }
    });
    this.words = [...byWord.keys()].sort();
    this.postings = this.words.map((word) => byWord.get(word) ?? []);
  }

  /** The number of distinct words. */
  get wordCount(): number {
    return this.words.length;
  }

  get size(): number {
    return this.entries.length;
  }

  /** The best entries for `query`, best first, at most `limit`. */
  search(query: string, limit = 50): SearchHit[] {
    this.lastCost = { wordsVisited: 0, distances: 0 };
    const tokens = wordsOf(query);
    if (tokens.length === 0) {
      return [];
    }
    let scores: Map<number, number> | undefined;
    for (const token of tokens) {
      const matched = this.match(token);
      if (scores === undefined) {
        scores = matched;
      } else {
        const next = new Map<number, number>();
        for (const [id, score] of scores) {
          const add = matched.get(id);
          if (add !== undefined) {
            next.set(id, score + add);
          }
        }
        scores = next;
      }
      if (scores.size === 0) {
        return [];
      }
    }
    const title = query.trim().toLowerCase();
    const hits: SearchHit[] = [];
    for (const [id, score] of scores ?? []) {
      const entry = this.entries[id];
      const lower = entry.title.toLowerCase();
      let bonus = 0;
      if (lower === title) {
        bonus = 200;
      } else if (lower.startsWith(title)) {
        bonus = 60;
      }
      // A short title is a closer match than a long one that holds the same words.
      hits.push({ entry, score: score + bonus - Math.min(entry.title.length, 80) / 8 });
    }
    hits.sort((a, b) => b.score - a.score || a.entry.title.localeCompare(b.entry.title));
    return hits.slice(0, limit);
  }

  private distance(a: string, b: string, limit: number, prefix: boolean): number {
    this.lastCost.distances++;
    return editDistance(a, b, limit, prefix);
  }

  /** The score of each entry for one query word. */
  private match(token: string): Map<number, number> {
    const found = new Map<number, number>();
    const give = (ids: number[], score: number): void => {
      for (const id of ids) {
        if (score > (found.get(id) ?? 0)) {
          found.set(id, score);
        }
      }
    };
    // Exact and prefix: the words that start with the token are one run of the sorted list.
    let at = lowerBound(this.words, token);
    for (; at < this.words.length && this.words[at].startsWith(token); at++) {
      this.lastCost.wordsVisited++;
      give(this.postings[at], this.words[at] === token ? 100 : 70 - Math.min(this.words[at].length - token.length, 20));
    }
    // A number, such as a message number, matches exactly.
    // The token inside a longer word, such as `string` in `substring`.
    if (token.length >= 3) {
      for (let i = 0; i < this.words.length; i++) {
        this.lastCost.wordsVisited++;
        if (!this.words[i].startsWith(token) && this.words[i].includes(token)) {
          give(this.postings[i], 40);
        }
      }
    }
    // A number, such as a message number, matches exactly. A word is read as a
    // typo only when nothing else matched, which keeps the common query fast.
    const allowed = /^\d+$/.test(token) ? 0 : token.length >= 8 ? 2 : token.length >= 4 ? 1 : 0;
    if (allowed === 0 || found.size > 0) {
      return found;
    }
    for (let i = 0; i < this.words.length; i++) {
      const word = this.words[i];
      this.lastCost.wordsVisited++;
      const distance = this.distance(token, word, allowed, false);
      if (distance <= allowed) {
        give(this.postings[i], 55 - distance * 10);
      } else if (word.length > token.length && this.distance(token, word, allowed, true) <= allowed) {
        // A typo in a word whose end the person did not type yet.
        give(this.postings[i], 35);
      }
    }
    return found;
  }
}

/** Lower-case words of `text`: runs of letters and digits, with `-`, `_` and `.` inside a word. */
export function wordsOf(text: string): string[] {
  return text
    .toLowerCase()
    .split(/[^a-z0-9._-]+/)
    .map((word) => word.replace(/^[._-]+|[._-]+$/g, ""))
    .filter((word) => word.length > 0);
}

function lowerBound(sorted: string[], value: string): number {
  let low = 0;
  let high = sorted.length;
  while (low < high) {
    const mid = (low + high) >> 1;
    if (sorted[mid] < value) {
      low = mid + 1;
    } else {
      high = mid;
    }
  }
  return low;
}

const MAX_WORD = 64;
// Three rows for the distance, reused: the search runs it for thousands of words.
const rowA = new Int32Array(MAX_WORD + 1);
const rowB = new Int32Array(MAX_WORD + 1);
const rowC = new Int32Array(MAX_WORD + 1);

/**
 * The Damerau-Levenshtein distance of `a` and `b` (a swap of two letters
 * counts one), or a number above `limit` when it is more than `limit`. With
 * `prefix` set, the distance of `a` to the nearest start of `b`: the rest of
 * `b` is free.
 */
export function editDistance(a: string, b: string, limit: number, prefix = false): number {
  const n = a.length;
  const m = b.length;
  if (n > MAX_WORD || m > MAX_WORD || (!prefix && Math.abs(n - m) > limit) || (prefix && m + limit < n)) {
    return limit + 1;
  }
  let previous2 = rowA;
  let previous = rowB;
  let current = rowC;
  for (let j = 0; j <= m; j++) {
    previous[j] = j;
  }
  for (let i = 1; i <= n; i++) {
    current[0] = i;
    let least = i;
    for (let j = 1; j <= m; j++) {
      const cost = a.charCodeAt(i - 1) === b.charCodeAt(j - 1) ? 0 : 1;
      let value = Math.min(previous[j] + 1, current[j - 1] + 1, previous[j - 1] + cost);
      if (i > 1 && j > 1 && a.charCodeAt(i - 1) === b.charCodeAt(j - 2) && a.charCodeAt(i - 2) === b.charCodeAt(j - 1)) {
        value = Math.min(value, previous2[j - 2] + 1);
      }
      current[j] = value;
      if (value < least) {
        least = value;
      }
    }
    if (least > limit) {
      return limit + 1;
    }
    const spare = previous2;
    previous2 = previous;
    previous = current;
    current = spare;
  }
  if (!prefix) {
    return previous[m];
  }
  let best = limit + 1;
  for (let j = 0; j <= m; j++) {
    best = Math.min(best, previous[j]);
  }
  return best;
}
