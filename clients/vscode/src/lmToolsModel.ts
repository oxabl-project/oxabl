// The rules of the language model tools, free of any `vscode` import so that
// vitest runs them: how the input of a tool is checked, which request each tool
// sends, how a name becomes a position, and how an answer is bounded.
//
// The analysis is the daemon's (`oxabl/tool`, the same code that `oxabl mcp`
// runs). Nothing here reads ABL beyond finding a whole word in a file.

import type { CompileAnswer } from "./compileViewModel";
import { countsOf, messageText } from "./compileViewModel";

/** The most bytes of text one answer holds: the bound of `oxabl_daemon::tools`. */
export const MAX_TEXT_BYTES = 32 * 1024;

/** The most characters of one line of an answer. A longer line is cut. */
export const MAX_LINE_CHARS = 300;

/** The bytes kept for the closing line of a cut answer. */
const TRAILER_RESERVE = 256;

/** A call of `oxabl/tool`: the tool of the daemon and its arguments. */
export type DaemonCall = { tool: string } & Record<string, unknown>;

/** What a language model tool asks of the language server. */
export type Request =
  | { kind: "daemon"; call: DaemonCall }
  | { kind: "named"; verb: "definition" | "references"; name: string; path: string | undefined; includeDeclaration: boolean | undefined }
  | { kind: "build"; path: string };

/** A file and the 1-based line and column of a name in it. */
export interface Place {
  path: string;
  line: number;
  column: number;
}

/** The names of the tools, as `contributes.languageModelTools` lists them. */
export const TOOLS = [
  "oxabl_check",
  "oxabl_explain",
  "oxabl_effects",
  "oxabl_expand",
  "oxabl_references",
  "oxabl_definition",
  "oxabl_build",
] as const;

export type ToolName = (typeof TOOLS)[number];

/** The subset of JSON Schema that the input schemas of the tools use. */
export interface Schema {
  type: "object";
  properties: Record<string, PropertySchema>;
  required?: string[];
  additionalProperties?: boolean;
}

export interface PropertySchema {
  type: "string" | "integer" | "boolean";
  minimum?: number;
  maximum?: number;
  minLength?: number;
  description?: string;
}

/** The input that names a workspace folder, for a window with several. */
export const FOLDER = "folder";

/**
 * Check `input` against `schema`: an object whose properties are all declared,
 * whose required properties are there, and whose values have the declared type
 * and range. Gives the first reason it is not, in words that a model can act on.
 */
export function validate(schema: Schema, input: unknown): string | undefined {
  if (typeof input !== "object" || input === null || Array.isArray(input)) {
    return "the input must be an object";
  }
  const object = input as Record<string, unknown>;
  for (const name of schema.required ?? []) {
    if (object[name] === undefined) {
      return `\`${name}\` is required`;
    }
  }
  for (const [name, value] of Object.entries(object)) {
    const property = schema.properties[name];
    if (!property) {
      return `\`${name}\` is not an input of this tool (inputs: ${Object.keys(schema.properties).join(", ")})`;
    }
    if (value === undefined) {
      continue;
    }
    const bad = checkValue(name, property, value);
    if (bad) {
      return bad;
    }
  }
  return undefined;
}

function checkValue(name: string, property: PropertySchema, value: unknown): string | undefined {
  if (property.type === "boolean") {
    return typeof value === "boolean" ? undefined : `\`${name}\` must be true or false`;
  }
  if (property.type === "string") {
    if (typeof value !== "string") {
      return `\`${name}\` must be a string`;
    }
    return value.trim().length < (property.minLength ?? 0) ? `\`${name}\` must not be empty` : undefined;
  }
  if (typeof value !== "number" || !Number.isInteger(value)) {
    return `\`${name}\` must be a whole number`;
  }
  if (property.minimum !== undefined && value < property.minimum) {
    return `\`${name}\` must be at least ${property.minimum}`;
  }
  if (property.maximum !== undefined && value > property.maximum) {
    return `\`${name}\` must be at most ${property.maximum}`;
  }
  return undefined;
}

type Input = Record<string, unknown>;

const text = (input: Input, name: string): string | undefined => {
  const value = input[name];
  return typeof value === "string" ? value : undefined;
};

const count = (input: Input, name: string): number | undefined => {
  const value = input[name];
  return typeof value === "number" ? value : undefined;
};

/** `fields` without the ones that are `undefined`: the daemon refuses a `null` and takes an absent one. */
function defined(fields: Record<string, unknown>): Record<string, unknown> {
  return Object.fromEntries(Object.entries(fields).filter(([, value]) => value !== undefined));
}

const daemon = (tool: string, fields: Record<string, unknown>): { request: Request } => ({
  request: { kind: "daemon", call: { tool, ...defined(fields) } },
});

/**
 * The request that `tool` sends for `input`, which passed `validate`, or the
 * reason that the combination of inputs asks no question.
 */
export function plan(tool: ToolName, input: Input): { request: Request } | { error: string } {
  switch (tool) {
    case "oxabl_check":
      return daemon("check", { path: text(input, "path") });
    case "oxabl_explain":
      return daemon("explain", { path: text(input, "path"), line: count(input, "line") });
    case "oxabl_effects":
      return daemon("effects", { table: text(input, "table"), limit: count(input, "limit") });
    case "oxabl_expand":
      return daemon("expand", { path: text(input, "path") });
    case "oxabl_references":
      return planPlace("references", input);
    case "oxabl_definition":
      return planPlace("definition", input);
    case "oxabl_build": {
      const path = text(input, "path");
      return path ? { request: { kind: "build", path } } : { error: "`path` is required" };
    }
  }
}

/** The tools that ask about the name at a position, or about a name. */
function planPlace(verb: "definition" | "references", input: Input): { request: Request } | { error: string } {
  const path = text(input, "path");
  const line = count(input, "line");
  const column = count(input, "column");
  const name = text(input, "name");
  const flag = input.include_declaration;
  const includeDeclaration = verb === "references" && typeof flag === "boolean" ? flag : undefined;
  if (line !== undefined || column !== undefined) {
    if (path === undefined || line === undefined || column === undefined) {
      return { error: "a position needs `path`, `line` and `column` together" };
    }
    if (name !== undefined) {
      return { error: "give a position (`path`, `line`, `column`) or a `name`, not both" };
    }
    return daemon(verb, { path, line, column, include_declaration: includeDeclaration });
  }
  if (name === undefined) {
    return { error: "give a position (`path`, `line` and `column`) or the `name` of the symbol" };
  }
  return { request: { kind: "named", verb, name, path, includeDeclaration } };
}

/** Whether `ch` can be part of an ABL name: a letter, a digit, `-`, `_`, `$`, `&`, `#` or `%`. */
const isNameChar = (ch: string | undefined): boolean => ch !== undefined && /[\p{L}\p{N}\-_$&#%]/u.test(ch);

/**
 * Where `name` first stands as a whole word in `source` (case is ignored, as in
 * ABL), as a 1-based line and a 1-based column in characters. A line that
 * starts with `//` is skipped. `undefined` when the name is not there.
 */
export function findName(source: string, name: string): { line: number; column: number } | undefined {
  const wanted = Array.from(name.toLowerCase());
  const lines = source.split(/\r\n|\r|\n/);
  for (let index = 0; index < lines.length; index++) {
    if (lines[index].trimStart().startsWith("//")) {
      continue;
    }
    const chars = Array.from(lines[index]);
    const lower = chars.map((ch) => ch.toLowerCase());
    for (let at = 0; at + wanted.length <= lower.length; at++) {
      const same = wanted.every((ch, offset) => lower[at + offset] === ch);
      if (same && !isNameChar(chars[at - 1]) && !isNameChar(chars[at + wanted.length])) {
        return { line: index + 1, column: at + 1 };
      }
    }
  }
  return undefined;
}

/** One row of the `workspace_symbols` answer. */
export interface SymbolRow {
  kind: string;
  name: string;
  path: string;
  /** 1 for a program, which the answer names with no position. */
  line: number;
  column: number;
}

const SYMBOL_ROW = /^(program|class|interface|procedure|function|shared-variable) (\S+) {2}(.+?)(?::(\d+):(\d+))?$/;

/** The rows of a `workspace_symbols` answer that have a file; a database table has none. */
export function parseSymbols(answer: string): SymbolRow[] {
  const rows: SymbolRow[] = [];
  for (const line of answer.split("\n")) {
    const match = SYMBOL_ROW.exec(line);
    if (match) {
      rows.push({ kind: match[1], name: match[2], path: match[3], line: Number(match[4] ?? 1), column: Number(match[5] ?? 1) });
    }
  }
  return rows;
}

/** The place of the declaration named `name` among `rows`, with a note when the name is not unique. */
export function pickDeclaration(rows: SymbolRow[], name: string): { place: Place; note?: string } | { error: string } {
  const exact = rows.filter((row) => row.name.toLowerCase() === name.toLowerCase());
  const [first] = exact;
  if (!first) {
    return {
      error: `no declaration named \`${name}\` was found in the workspace; give \`path\` with \`line\` and \`column\`, or \`path\` with the \`name\``,
    };
  }
  const place = { path: first.path, line: first.line, column: first.column };
  if (exact.length === 1) {
    return { place };
  }
  const others = exact
    .slice(1, 4)
    .map((row) => `${row.path}:${row.line}`)
    .join(", ");
  return { place, note: `note: ${exact.length} declarations are named \`${name}\`; this answer is for ${first.path}:${first.line} (others: ${others}).` };
}

/** A line cut at `MAX_LINE_CHARS` characters, and whether it was cut. */
function clip(line: string): { text: string; cut: boolean } {
  const chars = Array.from(line);
  return chars.length > MAX_LINE_CHARS ? { text: `${chars.slice(0, MAX_LINE_CHARS).join("")} …`, cut: true } : { text: line, cut: false };
}

const bytes = (value: string): number => new TextEncoder().encode(value).length;

/**
 * `source` held to `MAX_TEXT_BYTES` and `MAX_LINE_CHARS`, the closing line
 * included. Lines that do not fit are counted and left out, and the answer says
 * so, as the answers of the daemon do. `limited` is set when the producer of
 * the text left something out before.
 */
export function bound(source: string, hint: string, limited = false): { text: string; truncated: boolean } {
  const lines = source.replace(/\n$/, "").split("\n");
  let out = "";
  let used = 0;
  let cutLine = false;
  let kept = 0;
  for (const line of lines) {
    const clipped = clip(line);
    const size = bytes(clipped.text) + 1;
    if (used + size + TRAILER_RESERVE > MAX_TEXT_BYTES) {
      break;
    }
    cutLine ||= clipped.cut;
    out += `${clipped.text}\n`;
    used += size;
    kept++;
  }
  const omitted = lines.length - kept;
  if (omitted > 0) {
    out += `[output truncated: ${omitted} more line${omitted === 1 ? "" : "s"} not shown, the limit is ${MAX_TEXT_BYTES / 1024} KiB. ${hint}]\n`;
  }
  return { text: out, truncated: omitted > 0 || cutLine || limited };
}

/** The answer of `oxabl/tool`. */
export interface ToolAnswer {
  text: string;
  truncated: boolean;
  is_error: boolean;
}

/** Whether a value is an answer of `oxabl/tool`: a server without the request answers an error instead. */
export function isToolAnswer(value: unknown): value is ToolAnswer {
  if (typeof value !== "object" || value === null) {
    return false;
  }
  const answer = value as Partial<ToolAnswer>;
  return typeof answer.text === "string" && typeof answer.truncated === "boolean" && typeof answer.is_error === "boolean";
}

/** What the server says when no worker command is configured, and when there is no `oxabl.toml` to configure one. */
const NO_WORKERS = "[build.workers].command";
const NO_CONFIG = /oxabl\.toml: No such file or directory/;

/**
 * What to tell the model when the server could not compile. A missing worker
 * command (or a folder with no `oxabl.toml`) is an answer ("the tool did not
 * compile, and why"), because the model can act on it; any other failure is an
 * error.
 */
export function buildFailure(message: string): { text: string } | { error: string } {
  if (message.includes(NO_WORKERS) || NO_CONFIG.test(message)) {
    return {
      text:
        "oxabl_build did not compile: no worker command is configured" +
        (NO_CONFIG.test(message) ? " (this folder has no oxabl.toml)" : "") +
        ". Set `[build.workers].command` in oxabl.toml " +
        "(a worker is an OpenEdge AVM that compiles). Use oxabl_check for the findings of oxabl itself, which need no OpenEdge.",
    };
  }
  return { error: message };
}

/**
 * The messages of the compiler as lines, bounded: `file:line:column: severity: message (number)`.
 * `answer.notes` (a file that is not where a build compiles it) are never dropped.
 */
export function formatCompile(answer: CompileAnswer): { text: string; truncated: boolean } {
  const lines: string[] = [];
  lines.push(
    answer.messages.length === 0
      ? `The compiler found nothing in ${answer.unit}.`
      : `The compiler found ${countsOf(answer.messages)} in ${answer.unit}:`,
  );
  lines.push("No r-code was written: this compiled one file for its messages.");
  for (const note of answer.notes) {
    lines.push(`note: ${note}`);
  }
  for (const message of answer.messages) {
    const place = `${message.file}:${message.range.start.line + 1}:${message.range.start.character + 1}`;
    lines.push(`${place}: ${message.severity}: ${messageText(message)}`);
  }
  return bound(lines.join("\n"), "Fix the first messages and compile again.");
}

/**
 * The question to put to the person before a tool runs, or `undefined` for a
 * tool that reads files only. Compiling starts an OpenEdge AVM, which can take
 * a license seat and database connections, so `oxabl_build` asks first.
 */
export function confirmation(tool: ToolName, subject: string): { title: string; message: string } | undefined {
  if (tool !== "oxabl_build") {
    return undefined;
  }
  return {
    title: "Compile with OpenEdge?",
    message:
      `Compile \`${subject}\` with the OpenEdge compiler? This runs the worker command of \`[build.workers]\` in \`oxabl.toml\` ` +
      "(an OpenEdge AVM, which may take a license seat). It writes no r-code.",
  };
}
