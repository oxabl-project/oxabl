/**
 * Which blocks began a transaction since the last complete answer of a file,
 * and how long their marks stay (docs/design/transaction-view.md, "The moment
 * a transaction begins").
 */
import type { Edit as Change, Pos, Region } from "./regionStore";
import { type Answer, type Block, STARTS, before, inside, isScope } from "./transactionModel";

export interface Edit {
  /** In the order to apply them, each in the text that the one before left. */
  changes: readonly Change[];
  /** An undo or a redo. */
  reverts: boolean;
}

/** An edit that passes this many without a complete answer drops the comparison. */
export const MAX_EDITS = 1000;

const same = (a: Pos, b: Pos) => a.line === b.line && a.character === b.character;

/** Where the new text of `change` ends. */
function writtenEnd({ range: { start }, text }: Change): Pos {
  const lines = text.split("\n");
  const last = lines[lines.length - 1].length;
  return {
    line: start.line + lines.length - 1,
    character: lines.length === 1 ? start.character + last : last,
  };
}

/** `at`, which is at or after `from`, when the text that ended at `from` ends at `to`. */
const moved = (at: Pos, from: Pos, to: Pos): Pos =>
  at.line === from.line
    ? { line: to.line, character: to.character + at.character - from.character }
    : { line: at.line - from.line + to.line, character: at.character };

/** Where the text now at `at` was before `change`; `null` when the change wrote it. */
function unchanged(at: Pos, change: Change): Pos | null {
  const { start, end } = change.range;
  const written = writtenEnd(change);
  if (before(at, start)) {
    return at;
  }
  if (!before(at, written)) {
    return moved(at, written, end);
  }
  // A replaced first token of a header starts the same block.
  return same(at, start) && before(start, end) && start.line === end.line ? at : null;
}

function backThrough(at: Pos, edits: readonly Edit[]): Pos | null {
  let place: Pos | null = at;
  for (let i = edits.length - 1; i >= 0 && place; i--) {
    const { changes } = edits[i];
    for (let j = changes.length - 1; j >= 0 && place; j--) {
      place = unchanged(place, changes[j]);
    }
  }
  return place;
}

/**
 * Where `at` is after `change`. Text typed at the start of a range stays before
 * it, and text typed at its end stays after it.
 */
function carried(at: Pos, change: Change, isEnd: boolean): Pos {
  const { start, end } = change.range;
  if (isEnd ? !before(start, at) : before(at, start)) {
    return at;
  }
  return before(at, end) ? start : moved(at, end, writtenEnd(change));
}

function carriedBlock(block: Block, changes: readonly Change[]): Block {
  const region = (r: Region): Region =>
    changes.reduce((r, change) => ({ start: carried(r.start, change, false), end: carried(r.end, change, true) }), r);
  return {
    ...block,
    range: region(block.range),
    headRange: region(block.headRange),
    excludedRanges: block.excludedRanges.map(region),
    causeRange: block.causeRange && region(block.causeRange),
  };
}

/** Whether oxabl did not know what `block` of `answer`, or a block around it, is. */
function doubtful(answer: Answer, block: Block): boolean {
  let at: Block | undefined = block;
  while (at && at.kind !== "unknown") {
    at = at.parent === null ? undefined : answer.blocks[at.parent];
  }
  return at !== undefined;
}

export interface Beginning {
  block: Block;
  /** The block of `marked` that this one is; `null` for a new mark. */
  was: Block | null;
}

/** A file has one main block, and its header moves with the first statement. */
const isMain = (block: Block) => block.label === "main block";

/**
 * The marks of `now`: each block that began a transaction since `old`, and each
 * one of `marked` (blocks of `old`) that still starts one. `edits` made the text
 * of `now` from the text of `old`; both answers are complete.
 */
export function beginningsOf(old: Answer, now: Answer, edits: readonly Edit[], marked: readonly Block[]): Beginning[] {
  const reverted = edits.some((edit) => edit.reverts);
  const blocks = old.blocks.filter((block) => !isScope(block.kind));
  // A subtransaction and a block inside an unknown block start no transaction.
  const starting = now.blocks.filter((block) => STARTS.includes(block.kind) && block.parent === null);
  return starting.flatMap((block): Beginning[] => {
    let was: Block | undefined;
    if (isMain(block)) {
      was = blocks.find(isMain);
    } else {
      const at = backThrough(block.headRange.start, edits);
      if (!at) {
        return [];
      }
      was = blocks.find((other) => !isMain(other) && same(other.headRange.start, at));
    }
    // A block that started a transaction before has no news, unless it still has its mark.
    if (was && STARTS.includes(was.kind) && was.parent === null) {
      return marked.includes(was) ? [{ block, was }] : [];
    }
    return (was && doubtful(old, was)) || reverted ? [] : [{ block, was: null }];
  });
}

interface Mark {
  /** The block in the last complete answer. */
  block: Block;
  /** The same block, carried to the text as it is now. */
  now: Block;
  /** The cursor was in the block. */
  entered: boolean;
}

/** The new transactions of one file. */
export class NewTransactions {
  /** The last complete answer, which the next one is compared with. */
  private last: Answer | undefined;
  private edits: Edit[] = [];
  private marks: Mark[] = [];

  /** The blocks to mark, in the text as it is now. */
  get blocks(): Block[] {
    return this.marks.map((mark) => mark.now);
  }

  edit(edit: Edit): void {
    if (!this.last) {
      return;
    }
    this.edits.push(edit);
    if (this.edits.length > MAX_EDITS) {
      this.last = undefined;
      this.edits = [];
      this.marks = [];
      return;
    }
    this.marks = this.marks.map((mark) => ({ ...mark, now: carriedBlock(mark.now, edit.changes) }));
  }

  /** Take the answer for the text as it is now, with the cursor at `cursor`. */
  answer(answer: Answer, cursor: Pos | undefined): void {
    if (answer.incomplete !== null) {
      return;
    }
    if (this.last) {
      const marked = this.marks.map((mark) => mark.block);
      this.marks = beginningsOf(this.last, answer, this.edits, marked).map(({ block, was }) => ({
        block,
        now: block,
        entered:
          (this.marks.find((mark) => mark.block === was)?.entered ?? false) ||
          (cursor !== undefined && inside(block, cursor)),
      }));
    }
    this.last = answer;
    this.edits = [];
  }

  /** The cursor is at `at`: a mark whose block it left goes. True when one went. */
  cursor(at: Pos): boolean {
    const count = this.marks.length;
    this.marks = this.marks.filter((mark) => {
      if (inside(mark.now, at)) {
        mark.entered = true;
        return true;
      }
      return !mark.entered;
    });
    return this.marks.length !== count;
  }

  /**
   * The person saved the file. True when a mark went. The saved text is what
   * the next one is compared with: the last answer when no edit came after it,
   * else the next answer, which then has no news.
   */
  save(): boolean {
    const had = this.marks.length > 0;
    this.marks = [];
    if (this.edits.length > 0) {
      this.last = undefined;
      this.edits = [];
    }
    return had;
  }
}
