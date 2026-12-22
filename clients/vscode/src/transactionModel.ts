// What the transaction view shows of an `oxabl/transactionBlocks` answer:
// the bars of each line, the hovers, the status of the cursor and the tree
// (docs/design/transaction-view.md). Free of any `vscode` import so it runs
// under vitest.

import type { Pos, Region } from "./regionStore";

export type BlockKind =
  | "explicit"
  | "implicit"
  | "procedureWide"
  | "subtransaction"
  | "unknown"
  | "bufferScope"
  | "tempTableBufferScope";

export interface Block {
  kind: BlockKind;
  range: Region;
  headRange: Region;
  /** The routines written inside `range`, which are not part of the block. */
  excludedRanges: Region[];
  label: string;
  reason: string;
  inTransaction: boolean;
  causeRange: Region | null;
  /** The cause, when another file wrote it; `null` when there is no place, absent from an older server. */
  causeFile?: { uri: string; range: Region } | null;
  /** The index of the closest block around this one. */
  parent: number | null;
  locks: { table: string; lock: string }[];
  buffer: string | null;
  table: string | null;
}

export interface Answer {
  blocks: Block[];
  unknownScopes: { buffer: string; table: string; tempTable: boolean; reason: string }[];
  incomplete: string | null;
}

export const MARKS = ["all", "transactions", "off"] as const;
export type Marks = (typeof MARKS)[number];

export type BarColor = "transaction" | "unknown" | "scope" | "tempScope";

const KIND_NAMES: Record<BlockKind, string> = {
  explicit: "explicit",
  implicit: "implicit",
  procedureWide: "procedure-wide",
  subtransaction: "subtransaction",
  unknown: "kind unknown",
  bufferScope: "buffer scope",
  tempTableBufferScope: "temp-table buffer scope",
};

const HEADINGS: Record<BlockKind, string> = {
  explicit: "Explicit transaction block",
  implicit: "Implicit transaction block",
  procedureWide: "Procedure-wide transaction",
  subtransaction: "Subtransaction",
  unknown: "Transaction unknown",
  bufferScope: "Buffer scope",
  tempTableBufferScope: "Temp-table buffer scope",
};

export const isScope = (kind: BlockKind) => kind === "bufferScope" || kind === "tempTableBufferScope";

export function colorOf(kind: BlockKind): BarColor {
  switch (kind) {
    case "bufferScope":
      return "scope";
    case "tempTableBufferScope":
      return "tempScope";
    case "unknown":
      return "unknown";
    default:
      return "transaction";
  }
}

const shown = (block: Block, marks: Marks) => marks === "all" || (marks === "transactions" && !isScope(block.kind));

const onLines = (line: number, range: Region) => range.start.line <= line && line <= range.end.line;

/**
 * The bars of each line that has one, outermost first. Scopes of one kind over
 * the same lines share a bar.
 */
export function barsByLine(answer: Answer, marks: Marks): Map<number, BarColor[]> {
  const lines = new Map<number, BarColor[]>();
  const drawn = new Set<string>();
  for (const block of answer.blocks) {
    const { start, end } = block.range;
    const color = colorOf(block.kind);
    const key = `${color} ${start.line} ${end.line}`;
    if (!shown(block, marks) || (isScope(block.kind) && drawn.has(key))) {
      continue;
    }
    drawn.add(key);
    for (let line = start.line; line <= end.line; line++) {
      if (!block.excludedRanges.some((range) => onLines(line, range))) {
        const bars = lines.get(line);
        if (bars) {
          bars.push(color);
        } else {
          lines.set(line, [color]);
        }
      }
    }
  }
  return lines;
}

export const before = (a: Pos, b: Pos) => a.line < b.line || (a.line === b.line && a.character < b.character);
const contains = (range: Region, at: Pos) => !before(at, range.start) && !before(range.end, at);

export const inside = (block: Block, at: Pos) =>
  contains(block.range, at) && !block.excludedRanges.some((range) => contains(range, at));

export interface Status {
  text: string;
  tooltip: string;
  /** The header of the named block. */
  header: Pos | undefined;
}

/** What the status bar says about the cursor at `at`. */
export function statusAt(answer: Answer, at: Pos): Status {
  const around = answer.blocks.filter((block) => !isScope(block.kind) && inside(block, at));
  // A block comes before the blocks inside it, so the first is the outermost.
  const outer = around.find((block) => block.inTransaction);
  if (outer) {
    const line = outer.headRange.start.line + 1;
    return {
      text: `In a transaction: ${outer.label} (${KIND_NAMES[outer.kind]}, line ${line})`,
      tooltip: outer.reason,
      header: outer.headRange.start,
    };
  }
  const [first] = around;
  if (first) {
    return { text: "Transaction unknown", tooltip: first.reason, header: first.headRange.start };
  }
  if (answer.incomplete !== null) {
    return { text: "Transaction unknown", tooltip: `Not all is shown: ${answer.incomplete}.`, header: undefined };
  }
  return {
    text: "No transaction",
    tooltip: "A transaction that a caller of this file opened is not shown.",
    header: undefined,
  };
}

export type Destination = "start" | "cause";

/** A place to go to, in `uri` or else the file of the answer, or why there is none. */
export type Navigation = { at: Pos; uri?: string } | { message: string };

export const STARTS: BlockKind[] = ["explicit", "implicit", "procedureWide"];

/**
 * Where the transaction around `at` starts, or the statement that began it. An
 * explicit transaction begins at its header.
 */
export function destinationAt(answer: Answer, at: Pos, to: Destination): Navigation {
  // The outermost block: a subtransaction starts no transaction.
  const block = answer.blocks.find((block) => !isScope(block.kind) && inside(block, at));
  if (!block) {
    return {
      message:
        answer.incomplete !== null
          ? `oxabl does not know whether the cursor is in a transaction: ${answer.incomplete}.`
          : "No transaction at the cursor. A transaction that a caller of this file opened is not shown.",
    };
  }
  if (!STARTS.includes(block.kind)) {
    const what = block.inTransaction
      ? "where the transaction at the cursor starts"
      : "whether the cursor is in a transaction";
    // A subtransaction with no block around it: the outer one has no entry.
    const why = block.kind === "unknown" ? block.reason : "The block that started it has no header in this file.";
    return { message: `oxabl does not know ${what}. ${why}` };
  }
  if (to === "start" || block.kind === "explicit") {
    return { at: block.headRange.start };
  }
  if (block.causeRange) {
    return { at: block.causeRange.start };
  }
  if (block.causeFile) {
    return { at: block.causeFile.range.start, uri: block.causeFile.uri };
  }
  if (block.causeFile === undefined) {
    return {
      message:
        "This oxabl server does not know where a statement that is not in this file is. " +
        "A newer oxabl binary says which include holds it.",
    };
  }
  return {
    message:
      "oxabl has no place for the statement that began this transaction. " +
      "A preprocessor name or an include argument can write it.",
  };
}

const lockLine = (locks: Block["locks"]) =>
  locks.length === 0
    ? ""
    : `\n\nLocks: ${locks.map((l) => `\`${l.table}\` \`${l.lock.toUpperCase()}\``).join(", ")}`;

function hoverText(block: Block): string {
  const of = isScope(block.kind) ? ` of \`${block.buffer}\` (table \`${block.table}\`)` : "";
  return `**${HEADINGS[block.kind]}${of}**\n\n${block.reason}${lockLine(block.locks)}`;
}

/** The hover of each header, and of each update that made a transaction. */
export function hoversOf(answer: Answer, marks: Marks): { range: Region; text: string }[] {
  return answer.blocks
    .filter((block) => shown(block, marks))
    .flatMap((block) => {
      const text = hoverText(block);
      const header = { range: block.headRange, text };
      return block.causeRange ? [header, { range: block.causeRange, text }] : [header];
    });
}

export interface TreeNode {
  label: string;
  description: string;
  tooltip: string;
  color: BarColor;
  /** The header to go to; a buffer with an unknown scope has none. */
  header: Pos | undefined;
  children: TreeNode[];
}

/** The entries as they nest, then the buffers whose scope is not known. */
export function treeOf(answer: Answer): TreeNode[] {
  const nodes: TreeNode[] = answer.blocks.map((block) => ({
    label: isScope(block.kind) ? (block.buffer ?? block.label) : block.label,
    description: `${KIND_NAMES[block.kind]}, lines ${block.range.start.line + 1}-${block.range.end.line + 1}`,
    tooltip: hoverText(block),
    color: colorOf(block.kind),
    header: block.headRange.start,
    children: [],
  }));
  const roots: TreeNode[] = [];
  answer.blocks.forEach((block, i) => {
    const parent = block.parent === null ? undefined : nodes[block.parent];
    (parent ? parent.children : roots).push(nodes[i]);
  });
  for (const scope of answer.unknownScopes) {
    roots.push({
      label: scope.buffer,
      description: "scope unknown",
      tooltip: scope.reason,
      color: "unknown",
      header: undefined,
      children: [],
    });
  }
  return roots;
}
