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
  | { kind: "compile"; path: string }
  | { kind: "view"; view: ViewKind; path: string }
  | { kind: "build"; files: string[] };

/** The views of `oxabl/compileView` that the tools show. */
export type ViewKind = "xref" | "listing" | "debug-list";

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
  "oxabl_table_usage",
  "oxabl_field_usage",
  "oxabl_index_usage",
  "oxabl_schema_diff",
  "oxabl_what_if",
  "oxabl_expand",
  "oxabl_references",
  "oxabl_definition",
  "oxabl_compile",
  "oxabl_xref",
  "oxabl_listing",
  "oxabl_debug_listing",
  "oxabl_build",
] as const;

/** The tools that start the worker command of `oxabl.toml`, and ask the person first. */
export const WORKER_TOOLS: readonly ToolName[] = ["oxabl_compile", "oxabl_xref", "oxabl_listing", "oxabl_debug_listing", "oxabl_build"];

export type ToolName = (typeof TOOLS)[number];

/** The subset of JSON Schema that the input schemas of the tools use. */
export interface Schema {
  type: "object";
  properties: Record<string, PropertySchema>;
  required?: string[];
  additionalProperties?: boolean;
}

/** The items of a list: a string, or an object whose properties are strings. */
export type ItemSchema =
  | { type: "string"; minLength?: number }
  | { type: "object"; properties: Record<string, { type: "string"; minLength?: number }>; required?: string[] };

export interface PropertySchema {
  type: "string" | "integer" | "boolean" | "array";
  minimum?: number;
  maximum?: number;
  minLength?: number;
  /** For an array: the type of its items, which are strings or objects of strings. */
  items?: ItemSchema;
  maxItems?: number;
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
  if (property.type === "array") {
    return checkArray(name, property, value);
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

/** A list of non-empty strings, or of objects of strings, at most `maxItems` long. */
function checkArray(name: string, property: PropertySchema, value: unknown): string | undefined {
  const items = property.items;
  if (items?.type === "object") {
    return checkObjects(name, items, property.maxItems, value);
  }
  if (!Array.isArray(value)) {
    return `\`${name}\` must be a list of strings`;
  }
  if (property.maxItems !== undefined && value.length > property.maxItems) {
    return `\`${name}\` must have at most ${property.maxItems} items`;
  }
  const minLength = items?.minLength ?? 0;
  if (value.some((item) => typeof item !== "string")) {
    return `\`${name}\` must be a list of strings`;
  }
  return (value as string[]).some((item) => item.trim().length < minLength) ? `\`${name}\` must not hold an empty string` : undefined;
}

/** A list of objects with the properties of `items`, each a string, and the required ones present. */
function checkObjects(
  name: string,
  items: Extract<ItemSchema, { type: "object" }>,
  maxItems: number | undefined,
  value: unknown,
): string | undefined {
  if (!Array.isArray(value)) {
    return `\`${name}\` must be a list of objects`;
  }
  if (maxItems !== undefined && value.length > maxItems) {
    return `\`${name}\` must have at most ${maxItems} items`;
  }
  for (const item of value) {
    if (typeof item !== "object" || item === null || Array.isArray(item)) {
      return `\`${name}\` must be a list of objects`;
    }
    const object = item as Record<string, unknown>;
    for (const required of items.required ?? []) {
      if (object[required] === undefined) {
        return `each item of \`${name}\` needs \`${required}\``;
      }
    }
    for (const [key, field] of Object.entries(object)) {
      if (!items.properties[key]) {
        return `\`${key}\` is not a property of an item of \`${name}\``;
      }
      if (typeof field !== "string") {
        return `\`${key}\` of an item of \`${name}\` must be a string`;
      }
    }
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

const flag = (input: Input, name: string): boolean | undefined => {
  const value = input[name];
  return typeof value === "boolean" ? value : undefined;
};

const list = (input: Input, name: string): unknown[] | undefined => {
  const value = input[name];
  return Array.isArray(value) ? value : undefined;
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
    case "oxabl_table_usage":
      return daemon("table_usage", { table: text(input, "table"), limit: count(input, "limit") });
    case "oxabl_field_usage":
      return daemon("field_usage", { table: text(input, "table"), field: text(input, "field"), limit: count(input, "limit") });
    case "oxabl_index_usage":
      return daemon("index_usage", { table: text(input, "table") });
    case "oxabl_schema_diff":
      return daemon("schema_diff", { a: text(input, "a"), b: text(input, "b"), renames: text(input, "renames"), databases: flag(input, "databases") });
    case "oxabl_what_if":
      return daemon("what_if", { delta: text(input, "delta"), files: list(input, "files"), deltaDatabases: list(input, "deltaDatabases") });
    case "oxabl_expand":
      return daemon("expand", { path: text(input, "path") });
    case "oxabl_references":
      return planPlace("references", input);
    case "oxabl_definition":
      return planPlace("definition", input);
    case "oxabl_compile":
      return planFile(input, (path) => ({ kind: "compile", path }));
    case "oxabl_xref":
      return planFile(input, (path) => ({ kind: "view", view: "xref", path }));
    case "oxabl_listing":
      return planFile(input, (path) => ({ kind: "view", view: "listing", path }));
    case "oxabl_debug_listing":
      return planFile(input, (path) => ({ kind: "view", view: "debug-list", path }));
    case "oxabl_build": {
      const files = input.files;
      return { request: { kind: "build", files: Array.isArray(files) ? (files as string[]) : [] } };
    }
  }
}

/** A tool that takes one file. */
function planFile(input: Input, request: (path: string) => Request): { request: Request } | { error: string } {
  const path = text(input, "path");
  return path ? { request: request(path) } : { error: "`path` is required" };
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
 * ABL), as a 1-based line and a 1-based column in characters. Text in a comment
 * (`//` to the end of the line, or a block comment, which can nest) or in a string (`"` or `'`, `~`
 * escapes the next character) is skipped, so the place is code. Lines end at
 * `\n`, as the daemon counts them. `undefined` when the name is not there.
 */
export function findName(source: string, name: string): { line: number; column: number } | undefined {
  const wanted = Array.from(name).map((ch) => ch.toLowerCase());
  const scan = new Scan(Array.from(source));
  while (!scan.done) {
    const [ch, next] = [scan.peek(), scan.peek(1)];
    if (ch === "/" && next === "*") {
      skipBlockComment(scan);
    } else if (ch === "/" && next === "/") {
      while (!scan.done && scan.peek() !== "\n") {
        scan.step();
      }
    } else if (ch === '"' || ch === "'") {
      skipString(scan);
    } else if (scan.wordAt(wanted)) {
      return { line: scan.line, column: scan.column };
    } else {
      scan.step();
    }
  }
  return undefined;
}

/** A position in the characters of a source, with its line and column (both from 1). */
class Scan {
  at = 0;
  line = 1;
  column = 1;

  constructor(private readonly chars: string[]) {}

  get done(): boolean {
    return this.at >= this.chars.length;
  }

  peek(offset = 0): string | undefined {
    return this.chars[this.at + offset];
  }

  step(): void {
    if (this.chars[this.at] === "\n") {
      this.line++;
      this.column = 1;
    } else {
      this.column++;
    }
    this.at++;
  }

  /** Whether the lower-case characters `wanted` stand here as a whole word. */
  wordAt(wanted: string[]): boolean {
    return (
      wanted.every((ch, offset) => this.peek(offset)?.toLowerCase() === ch) &&
      !isNameChar(this.chars[this.at - 1]) &&
      !isNameChar(this.peek(wanted.length))
    );
  }
}

/** Step over the block comment that starts here, and the comments inside it. */
function skipBlockComment(scan: Scan): void {
  let depth = 0;
  do {
    const pair = `${scan.peek()}${scan.peek(1) ?? ""}`;
    if (pair === "/*" || pair === "*/") {
      depth += pair === "/*" ? 1 : -1;
      scan.step();
    }
    scan.step();
  } while (depth > 0 && !scan.done);
}

/** Step over the string that starts here: it ends at its quote, and `~` escapes the next character. */
function skipString(scan: Scan): void {
  const quote = scan.peek();
  scan.step();
  while (!scan.done && scan.peek() !== quote) {
    if (scan.peek() === "~") {
      scan.step();
    }
    scan.step();
  }
  scan.step();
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

/**
 * The place of the declaration named `name` among `rows`, with a note when the name is not unique.
 * `cut` says that the answer that gave `rows` left matches out: no row is then not "no declaration".
 */
export function pickDeclaration(rows: SymbolRow[], name: string, cut = false): { place: Place; note?: string } | { error: string } {
  const exact = rows.filter((row) => row.name.toLowerCase() === name.toLowerCase());
  const [first] = exact;
  if (!first) {
    const gave = "give `path` with `line` and `column`, or `path` with the `name`";
    return {
      error: cut
        ? `the search for \`${name}\` was cut before it showed a declaration of that name, so one may exist; ${gave}`
        : `no declaration named \`${name}\` was found in the workspace; ${gave}`,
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
export function buildFailure(message: string, tool: ToolName = "oxabl_compile"): { text: string } | { error: string } {
  if (message.includes(NO_WORKERS) || NO_CONFIG.test(message)) {
    return {
      text:
        `${tool} did not compile: no worker command is configured` +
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
 * One view of a file with the notes and the messages of the compiler before it:
 * `The compiler's xref view of src/a.p. No r-code was written.`, then the notes
 * and the messages, then `---` and the text. Bounded, as `formatCompile` is.
 */
export function formatView(answer: CompileAnswer, view: ViewKind): { text: string; truncated: boolean } {
  const lines = [`The compiler's ${view} view of ${answer.unit}. No r-code was written.`];
  for (const note of answer.notes) {
    lines.push(`note: ${note}`);
  }
  for (const message of answer.messages) {
    const place = `${message.file}:${message.range.start.line + 1}:${message.range.start.character + 1}`;
    lines.push(`${place}: ${message.severity}: ${messageText(message)}`);
  }
  if (answer.text === null) {
    lines.push(`The compiler wrote no output for ${answer.unit}.`);
  } else {
    lines.push("---", ...answer.text.replace(/\n$/, "").split("\n"));
  }
  return bound(lines.join("\n"), "Ask about a smaller file.");
}

/**
 * What the model-given `value` is in a Markdown line: one code span that no text of `value` can end.
 * A value over 200 characters is cut and keeps its start, or its end for a path (`keep: "end"`),
 * whose last part, the file name, is what the person must check.
 */
export function codeSpan(value: string, keep: "start" | "end" = "start"): string {
  const flat = Array.from(value.replace(/[\p{Cc}\u2028\u2029]/gu, " "));
  const cut = keep === "end" ? `…${flat.slice(-200).join("")}` : `${flat.slice(0, 200).join("")}…`;
  const shown = (flat.length > 200 ? cut : flat.join("")).trim();
  const longest = Math.max(0, ...(shown.match(/`+/g) ?? []).map((run) => run.length));
  const fence = "`".repeat(longest + 1);
  const pad = shown.startsWith("`") || shown.endsWith("`") ? " " : "";
  return `${fence}${pad}${shown}${pad}${fence}`;
}

/** The worker command and its extra environment, as the server reports them. */
export interface WorkerSetup {
  command: string[];
  /** `undefined` when the server does not say (a server older than the question about the environment). */
  env: Record<string, string> | undefined;
}

/**
 * The `command` of an `oxabl/compileCommand` answer, with its `env`, or `undefined`
 * when the command is empty or not a list of texts. An `env` that is not a table
 * of texts is not known.
 */
export function parseCompileCommand(answer: unknown): WorkerSetup | undefined {
  const { command, env } = (answer as { command?: unknown; env?: unknown } | null) ?? {};
  if (!Array.isArray(command) || command.length === 0 || !command.every((part) => typeof part === "string")) {
    return undefined;
  }
  const known =
    typeof env === "object" && env !== null && !Array.isArray(env) && Object.values(env).every((value) => typeof value === "string");
  return { command: command as string[], env: known ? (env as Record<string, string>) : undefined };
}

/** The longest list of environment entries a question shows, in characters of text. */
const MAX_ENV_TEXT = 1500;
/** The longest value of an entry that a question shows. A longer one is cut. */
const MAX_ENV_VALUE = 60;
/** The longest name of an entry that a question shows whole. */
const MAX_ENV_NAME = 100;

/** The environment of a question in words, and whether the text names every entry. */
export interface EnvSummary {
  text: string;
  /** `false` when the list is cut: the person was not shown every name. */
  complete: boolean;
}

/**
 * The environment of the worker command in the words of a question: each entry
 * (`NAME=value`) in a code span, since it is workspace content that changes what
 * runs (`LD_PRELOAD`, the `PROPATH` and the startup parameters of the AVM). Every
 * name is listed and a long value may be cut. A list that does not fit in
 * `MAX_ENV_TEXT` shows the names alone, and one that still does not fit is cut and
 * `complete` is `false`: a plan whose question hid an entry is not to be built.
 */
export function envSummary(env: Record<string, string> | undefined): EnvSummary {
  if (env === undefined) {
    return { text: "Its environment variables could not be read.", complete: true };
  }
  const entries = Object.entries(env).sort(([a], [b]) => (a < b ? -1 : a > b ? 1 : 0));
  if (entries.length === 0) {
    return { text: "It sets no environment variables.", complete: true };
  }
  const withValues = entries.map(([name, value]) => {
    const flat = Array.from(value);
    return codeSpan(`${name}=${flat.length > MAX_ENV_VALUE ? `${flat.slice(0, MAX_ENV_VALUE).join("")}…` : value}`);
  });
  const fits = (spans: string[]) => spans.join(", ").length <= MAX_ENV_TEXT;
  const nameLong = entries.some(([name]) => Array.from(name).length > MAX_ENV_NAME);
  if (fits(withValues) && !nameLong) {
    return { text: `It sets the environment variables ${withValues.join(", ")}.`, complete: true };
  }
  const names = entries.map(([name]) => codeSpan(name));
  if (fits(names) && !nameLong) {
    return { text: `It sets the environment variables ${names.join(", ")} (the values are not shown).`, complete: true };
  }
  const shown: string[] = [];
  let length = 0;
  for (const name of names) {
    if (length + name.length + 2 > MAX_ENV_TEXT) {
      break;
    }
    shown.push(name);
    length += name.length + 2;
  }
  return { text: `It sets the environment variables ${shown.join(", ")} and ${entries.length - shown.length} more (the list is cut).`, complete: false };
}

/** `envSummary`, as text. */
export function envText(env: Record<string, string> | undefined): string {
  return envSummary(env).text;
}

/** What the extension knows about a compile before it asks the person. */
export interface BuildFacts {
  /** The file as the model gave it. */
  given: string;
  /** The file below the folder, links followed; `undefined` when it is not below it. */
  file: string | undefined;
  /** The workspace folder that the compile runs in. */
  folder: string | undefined;
  /** The worker command that the server of the folder reports for a compile; `undefined` when none is configured or it cannot say. */
  command: string[] | undefined;
  /** The extra environment of that command; `undefined` when the server does not say. */
  env: Record<string, string> | undefined;
  trusted: boolean;
}

/** What to show before a tool runs, and the question to put to the person, when there is one. */
export interface Preparation {
  invocationMessage: string;
  /** Markdown. Every piece of it that the model can choose is in a code span. */
  confirmation?: { title: string; message: string };
  /** `false` when the question does not show everything that the call runs: no build may follow it. */
  complete?: boolean;
}

/** What each compiling tool asks the compiler for, in the words of its question. */
const COMPILES: Partial<Record<ToolName, { verb: string; asks: string }>> = {
  oxabl_compile: { verb: "Compiling", asks: "for its messages" },
  oxabl_xref: { verb: "Compiling", asks: "for its XREF" },
  oxabl_listing: { verb: "Compiling", asks: "for its listing" },
  oxabl_debug_listing: { verb: "Compiling", asks: "for its debug listing" },
};

/**
 * What the extension shows before a tool runs. Compiling starts the worker
 * command of `oxabl.toml` (an OpenEdge AVM, which can take a license seat and
 * database connections), so each tool that compiles asks the person first, and
 * says which file, which folder and which command. The tools that only read
 * files ask nothing. A compile that the tool will refuse (an untrusted
 * workspace, a file outside the folder) asks nothing either. `oxabl_build` has
 * its own question (`buildPreparation`).
 */
export function preparation(tool: ToolName, input: Input, facts: BuildFacts | undefined): Preparation {
  const compiles = COMPILES[tool];
  if (compiles === undefined || facts === undefined) {
    const subject = text(input, "path") ?? text(input, "table") ?? text(input, "name") ?? "the workspace";
    return { invocationMessage: `Asking oxabl about ${subject}` };
  }
  if (!facts.trusted) {
    return { invocationMessage: `${tool} will not compile: the workspace is not trusted` };
  }
  if (facts.file === undefined) {
    return { invocationMessage: `${tool} will not compile ${facts.given}: it is outside the workspace folder` };
  }
  const command = facts.command ? codeSpan(facts.command.join(" ")) : "the worker command of the language server (it is not configured, or the server could not say)";
  return {
    invocationMessage: `${compiles.verb} ${facts.file} with the OpenEdge compiler`,
    confirmation: {
      title: "Compile with OpenEdge?",
      message:
        `Compile ${codeSpan(facts.file, "end")} ${compiles.asks} in the folder ${codeSpan(facts.folder ?? "", "end")} with the OpenEdge compiler? ` +
        `This runs ${command} (an OpenEdge AVM, which may take a license seat). ${envText(facts.env)} It writes no r-code.`,
    },
  };
}
