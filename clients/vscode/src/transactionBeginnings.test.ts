import { describe, expect, it } from "vitest";

import { MAX_EDITS, NewTransactions, beginningsOf } from "./transactionBeginnings";
import type { Answer, Block } from "./transactionModel";

const at = (line: number, character = 0) => ({ line, character });
const span = (from: number, to: number) => ({ start: at(from), end: at(to, 4) });

function block(kind: Block["kind"], from: number, to: number, more: Partial<Block> = {}): Block {
  return {
    kind,
    range: span(from, to),
    headRange: span(from, from),
    excludedRanges: [],
    label: `block at ${from}`,
    reason: "why.",
    inTransaction: !kind.endsWith("Scope") && kind !== "unknown",
    causeRange: null,
    parent: null,
    locks: [],
    buffer: null,
    table: null,
    ...more,
  };
}

const answer = (blocks: Block[], more: Partial<Answer> = {}): Answer => ({
  blocks,
  unknownScopes: [],
  incomplete: null,
  ...more,
});

describe("beginningsOf", () => {
  const starts = (line: number, character = 0, more: Partial<Block> = {}) =>
    block("implicit", line, line + 3, {
      headRange: { start: at(line, character), end: at(line, character + 8) },
      ...more,
    });
  const main = (line = 0) => block("procedureWide", line, 20, { label: "main block" });
  const change = (from: [number, number], to: [number, number], text: string) => ({
    range: { start: at(...from), end: at(...to) },
    text,
  });
  const typed = (...changes: ReturnType<typeof change>[]) => [{ changes, reverts: false }];
  /** The new marks, by the line of their header. */
  const begun = (old: Block[], now: Block[], edits = typed()) =>
    beginningsOf(answer(old), answer(now), edits, [])
      .filter((b) => b.was === null)
      .map((b) => b.block.headRange.start.line);

  // An update typed on line 5, inside a block whose header is line 2.
  const update = typed(change([5, 4], [5, 4], "customer.name = 1."));

  it("marks a block that starts a transaction now and started none before", () => {
    expect(begun([], [starts(2)], update)).toEqual([2]);
    expect(begun([starts(2)], [starts(2)], update)).toEqual([]);
  });

  it("marks an explicit block and the main block, and no block inside another", () => {
    const outer = block("explicit", 1, 9);
    const sub = block("subtransaction", 3, 5, { parent: 0 });
    expect(begun([], [outer, sub])).toEqual([1]);
    expect(begun([], [main()])).toEqual([0]);
    expect(begun([], [block("unknown", 1, 9), starts(3, 0, { parent: 0 })])).toEqual([]);
    expect(begun([], [block("unknown", 1, 9)])).toEqual([]);
  });

  it("marks a subtransaction that is left with no transaction around it, unless that was unknown", () => {
    const inner = starts(3, 0, { kind: "subtransaction", parent: 0 });
    expect(begun([block("explicit", 1, 9), inner], [starts(3)])).toEqual([3]);
    expect(begun([block("unknown", 1, 9), inner], [starts(3)])).toEqual([]);
    const explicit = block("explicit", 3, 6, { parent: 0 });
    expect(begun([block("unknown", 1, 9), explicit], [block("explicit", 3, 6)])).toEqual([]);
  });

  it("keeps a block the same through edits that move its header", () => {
    // Two lines typed above, then the header indented by two columns.
    const edits = typed(change([0, 0], [0, 0], "a.\nb.\n"), change([4, 0], [4, 0], "  "));
    expect(begun([starts(2)], [starts(4, 2)], edits)).toEqual([]);
    // A line joined to the one above it.
    expect(begun([starts(2, 4)], [starts(1, 9)], typed(change([1, 5], [2, 0], "")))).toEqual([]);
    // Deleted text above moves it up; another block is then not the old one.
    expect(begun([starts(1), starts(8)], [starts(2)], typed(change([0, 0], [6, 0], "")))).toEqual([]);
  });

  it("keeps a block whose header an edit wrote at its end", () => {
    // `TRANSACTION` typed after `DO`, and `EXCLUSIVE-LOCK` after a header.
    expect(begun([], [starts(2)], typed(change([2, 2], [2, 2], " TRANSACTION")))).toEqual([2]);
    // The keyword rewritten in another case starts the same block.
    const old = starts(2);
    const recased = typed(change([2, 0], [2, 2], "do"));
    expect(beginningsOf(answer([old]), answer([starts(2)]), recased, [old]).map((b) => b.was)).toEqual([old]);
  });

  it("marks no block that an edit wrote", () => {
    const pasted = "FOR EACH a:\nEND.\nFOR EACH b:\nEND.\n";
    expect(begun([], [starts(3), starts(5)], typed(change([3, 0], [3, 0], pasted)))).toEqual([]);
    // Lines replaced as a formatter replaces them: the header is new text.
    expect(begun([], [starts(3)], typed(change([0, 0], [9, 0], "x\n".repeat(9))))).toEqual([]);
    expect(begun([], [starts(0)], typed(change([0, 0], [9, 0], "x\n".repeat(9))))).toEqual([]);
  });

  it("applies the changes in the order they were made", () => {
    const first = typed(change([0, 0], [0, 0], "a.\n"));
    const second = typed(change([1, 0], [1, 0], "FOR EACH a:\nEND.\n"));
    // The block at line 3 was at line 0 of the earlier text.
    expect(begun([], [starts(3)], [...first, ...second])).toEqual([3]);
    expect(begun([], [starts(1)], [...first, ...second])).toEqual([]);
  });

  it("always takes the main block for the same block, and never for another", () => {
    expect(begun([main()], [main(3)], typed(change([0, 0], [0, 0], "a.\nb.\nc.\n")))).toEqual([]);
    expect(begun([], [main()], typed(change([0, 0], [0, 0], "CREATE a.\n")))).toEqual([0]);
    // The header of the main block is its first statement, which may be a block.
    expect(begun([main()], [main(), starts(0)])).toEqual([0]);
    expect(begun([starts(0)], [main(), starts(0)])).toEqual([0]);
    expect(beginningsOf(answer([starts(0)]), answer([main()]), [], []).map((b) => b.was)).toEqual([null]);
  });

  it("marks nothing new after an undo or a redo", () => {
    const undone = [...update, { changes: [], reverts: true }];
    expect(begun([], [starts(2)], undone)).toEqual([]);
  });

  it("keeps a mark while its block still starts a transaction", () => {
    const old = starts(2);
    const now = starts(3);
    const edits = typed(change([0, 0], [0, 0], "a.\n"));
    const marked = beginningsOf(answer([old]), answer([now]), edits, [old]);
    expect(marked).toEqual([{ block: now, was: old }]);
    const unknown = block("unknown", 3, 6);
    expect(beginningsOf(answer([old]), answer([unknown]), edits, [old])).toEqual([]);
    const sub = [block("explicit", 1, 9), starts(3, 0, { kind: "subtransaction", parent: 0 })];
    expect(beginningsOf(answer([old]), answer(sub), edits, [old]).map((b) => b.was)).toEqual([null]);
  });
});

describe("NewTransactions", () => {
  // `FOR EACH` on line 2 to line 6, which an update on line 3 makes a transaction.
  const loop = block("implicit", 2, 6, { causeRange: span(3, 3) });
  const typed = (line: number, text: string, character = 4) => ({
    changes: [{ range: { start: at(line, character), end: at(line, character) }, text }],
    reverts: false,
  });
  /** A file that was open with no transaction, then got the update. */
  function begun(cursor = at(3, 8)) {
    const file = new NewTransactions();
    file.answer(answer([]), at(0));
    file.edit(typed(3, "customer.name = 1."));
    file.answer(answer([loop]), cursor);
    return file;
  }
  const headers = (file: NewTransactions) => file.blocks.map((b) => b.headRange.start.line);

  it("marks nothing in the first answer, then the block that an edit made a transaction", () => {
    const file = new NewTransactions();
    file.answer(answer([loop]), at(3));
    expect(file.blocks).toEqual([]);
    expect(begun().blocks).toEqual([loop]);
  });

  it("drops the mark when the cursor leaves the block, and does not bring it back", () => {
    const file = begun();
    expect(file.cursor(at(4))).toBe(false);
    expect(headers(file)).toEqual([2]);
    expect(file.cursor(at(8))).toBe(true);
    file.answer(answer([loop]), at(3));
    expect(file.blocks).toEqual([]);
  });

  it("keeps the mark of a block that the cursor was not in yet", () => {
    const file = begun(at(9));
    expect(file.cursor(at(8))).toBe(false);
    expect(headers(file)).toEqual([2]);
    file.cursor(at(3));
    expect(file.cursor(at(8))).toBe(true);
  });

  it("drops the marks on a save", () => {
    const file = begun();
    expect(file.save()).toBe(true);
    file.answer(answer([loop]), at(3));
    expect(file.blocks).toEqual([]);
    expect(file.save()).toBe(false);
  });

  it("adds no mark for an edit that the save holds and no answer had yet", () => {
    const file = new NewTransactions();
    file.answer(answer([]), at(0));
    file.edit(typed(3, "customer.name = 1."));
    file.save();
    file.answer(answer([loop]), at(3));
    expect(file.blocks).toEqual([]);
    // With no edit since the last answer, that answer is the saved text.
    file.answer(answer([]), at(3));
    file.save();
    file.edit(typed(3, "x"));
    file.answer(answer([loop]), at(3));
    expect(headers(file)).toEqual([2]);
  });

  it("drops the mark when the block no longer starts a transaction", () => {
    const file = begun();
    file.answer(answer([]), at(3));
    expect(file.blocks).toEqual([]);
  });

  it("carries the mark through edits that have no complete answer", () => {
    const file = begun();
    file.edit(typed(0, "a.\nb.\n", 0));
    file.answer(answer([], { incomplete: "a syntax error" }), at(5));
    expect(headers(file)).toEqual([4]);
    expect(file.blocks[0].range).toEqual(span(4, 8));
    expect(file.blocks[0].causeRange).toEqual(span(5, 5));
    expect(file.cursor(at(8))).toBe(false);
    file.answer(answer([block("implicit", 4, 8)]), at(5));
    expect(headers(file)).toEqual([4]);
  });

  it("keeps text typed before the block and after its end outside it", () => {
    const file = begun();
    file.edit(typed(2, "  ", 0));
    expect(file.blocks[0].range.start).toEqual(at(2, 2));
    // Enter after the `END.` of line 6, which the range ends at.
    file.edit(typed(6, "\n", 4));
    expect(file.blocks[0].range.end).toEqual(at(6, 4));
    expect(file.cursor(at(7))).toBe(true);
  });

  it("starts again after too many edits with no complete answer", () => {
    const file = begun();
    for (let n = 0; n <= MAX_EDITS; n++) {
      file.edit(typed(0, "x", 0));
    }
    expect(file.blocks).toEqual([]);
    file.answer(answer([block("implicit", 2, 6), block("explicit", 10, 12)]), at(3));
    expect(file.blocks).toEqual([]);
  });
});
