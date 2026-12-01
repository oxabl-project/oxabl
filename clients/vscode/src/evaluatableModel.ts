// Which text under the cursor a debug hover evaluates. Free of any `vscode` import, like
// `folders.ts`.
//
// Without a provider, VS Code builds the hover text from a default word pattern. That pattern
// splits an ABL name at its hyphens (`my-var` gives `my` or `var`), and it stops at a `(`, so a
// hover over `oHolder:Describe("x")` asks for `oHolder:Describe`. The debug adapter reads only
// references (a name, an item of an array, a field, a member), so this module names the same
// shapes and nothing more.

/** A range of one line, in characters. */
export interface LineRange {
  start: number;
  end: number;
}

// A name: an ABL name has hyphens inside it (`Next-Sibling`), and `$`, `&`, `%` and `#` as well.
const NAME = String.raw`[\p{L}_$&%#][\p{L}\p{N}_$&%#-]*`;
// A name with at most one `[number]` after it, as the adapter takes it.
const PART = String.raw`${NAME}(?:\[\d+\])?`;
// The first part, then parts joined by `:` (a member) or `.` (a field of a buffer).
const REFERENCE = new RegExp(String.raw`${PART}(?:[:.]${PART})*`, "gu");

/**
 * Whether `character` is inside a string literal or a comment of the line. A literal is closed by
 * its own quote; `~` escapes the next character in it. A block comment that begins on an earlier
 * line is not known here, and a hover in one is not caught: the adapter refuses a name that the
 * frame does not list, so it costs no more than an answer that says so.
 */
function isInLiteralOrComment(text: string, character: number): boolean {
  let quote: string | undefined;
  let block = false;
  for (let at = 0; at < text.length && at < character; at += 1) {
    const current = text[at];
    if (block) {
      if (current === "*" && text[at + 1] === "/") {
        block = false;
        at += 1;
      }
    } else if (quote !== undefined) {
      if (current === "~") {
        at += 1;
      } else if (current === quote) {
        quote = undefined;
      }
    } else if (current === '"' || current === "'") {
      quote = current;
    } else if (current === "/" && text[at + 1] === "/") {
      return true;
    } else if (current === "/" && text[at + 1] === "*") {
      block = true;
      at += 1;
    }
  }
  return quote !== undefined || block;
}

/**
 * The expression that a hover at `character` of `text` evaluates, or `undefined` when there is
 * none: the cursor is not on a name, it is in a literal or a comment, the name is a number, or the
 * name is called (`Describe(`): a call is never evaluated.
 *
 * A hover over a part of a path evaluates the path up to that part: `oHolder:Inner` for a hover
 * over `Inner` of `oHolder:Inner:Memo`.
 */
export function evaluatableRange(text: string, character: number): LineRange | undefined {
  if (character < 0 || character > text.length || isInLiteralOrComment(text, character)) {
    return undefined;
  }
  for (const match of text.matchAll(REFERENCE)) {
    const start = match.index;
    const end = start + match[0].length;
    if (character < start || character > end) {
      continue;
    }
    return upToPart(text, start, end, character);
  }
  return undefined;
}

// The path from `start` to the end of the part that `character` is in or touches.
function upToPart(text: string, start: number, end: number, character: number): LineRange | undefined {
  let partEnd = end;
  for (let at = start; at < end; at += 1) {
    if ((text[at] === ":" || text[at] === ".") && at >= character) {
      partEnd = at;
      break;
    }
  }
  // A call is not read: the next character after the part is a `(`.
  if (/^\s*\(/.test(text.slice(partEnd))) {
    return undefined;
  }
  return { start, end: partEnd };
}
