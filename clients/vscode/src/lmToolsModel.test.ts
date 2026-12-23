import * as fs from "node:fs";
import * as path from "node:path";
import { describe, expect, it } from "vitest";

import type { CompileAnswer } from "./compileViewModel";
import {
  MAX_LINE_CHARS,
  MAX_TEXT_BYTES,
  type Schema,
  TOOLS,
  type ToolName,
  WORKER_TOOLS,
  bound,
  buildFailure,
  codeSpan,
  parseCompileCommand,
  findName,
  formatCompile,
  formatView,
  isToolAnswer,
  parseSymbols,
  pickDeclaration,
  plan,
  preparation,
  validate,
} from "./lmToolsModel";

const manifest = JSON.parse(fs.readFileSync(path.join(__dirname, "..", "package.json"), "utf8"));
const contributed: { name: string; inputSchema: Schema; modelDescription: string }[] = manifest.contributes.languageModelTools;
const schema = (name: ToolName): Schema => {
  const found = contributed.find((tool) => tool.name === name);
  if (!found) {
    throw new Error(`${name} is not contributed`);
  }
  return found.inputSchema;
};

const bytes = (text: string) => new TextEncoder().encode(text).length;

describe("the manifest", () => {
  it("contributes each tool of the extension and no other", () => {
    expect(contributed.map((tool) => tool.name).sort()).toEqual([...TOOLS].sort());
  });

  it("activates the extension for each tool", () => {
    for (const tool of TOOLS) {
      expect(manifest.activationEvents).toContain(`onLanguageModelTool:${tool}`);
    }
  });

  it("describes each tool to the model", () => {
    for (const tool of contributed) {
      expect(tool.modelDescription.length).toBeGreaterThan(40);
    }
  });

  it("asks a VS Code that has the language model tools", () => {
    expect(manifest.engines.vscode).toBe("^1.95.0");
  });
});

describe("validate", () => {
  it("takes an input that has the required properties", () => {
    expect(validate(schema("oxabl_expand"), { path: "a.p" })).toBeUndefined();
    expect(validate(schema("oxabl_check"), {})).toBeUndefined();
    expect(validate(schema("oxabl_check"), { path: "a.p", folder: "app" })).toBeUndefined();
  });

  it("refuses what is not an object", () => {
    for (const input of [undefined, null, "a.p", 3, ["a.p"]]) {
      expect(validate(schema("oxabl_check"), input)).toBe("the input must be an object");
    }
  });

  it("names a required property that is missing", () => {
    expect(validate(schema("oxabl_expand"), {})).toBe("`path` is required");
    expect(validate(schema("oxabl_effects"), { limit: 5 })).toBe("`table` is required");
    expect(validate(schema("oxabl_field_usage"), { table: "T" })).toBe("`field` is required");
    expect(validate(schema("oxabl_schema_diff"), { a: "a.df" })).toBe("`b` is required");
    expect(validate(schema("oxabl_what_if"), { files: [{ path: "db/a.df" }] })).toBe("each item of `files` needs `text`");
    expect(validate(schema("oxabl_compile"), { path: undefined })).toBe("`path` is required");
  });

  it("refuses an input that the tool does not take, and lists the ones it takes", () => {
    const reason = validate(schema("oxabl_expand"), { path: "a.p", line: 3 });
    expect(reason).toContain("`line` is not an input of this tool");
    expect(reason).toContain("path");
  });

  it("refuses a value of the wrong type", () => {
    expect(validate(schema("oxabl_expand"), { path: 3 })).toBe("`path` must be a string");
    expect(validate(schema("oxabl_references"), { path: "a.p", line: "3", column: 1 })).toBe("`line` must be a whole number");
    expect(validate(schema("oxabl_references"), { path: "a.p", line: 1.5, column: 1 })).toBe("`line` must be a whole number");
    expect(validate(schema("oxabl_references"), { name: "x", include_declaration: "yes" })).toBe("`include_declaration` must be true or false");
    expect(validate(schema("oxabl_what_if"), { files: ["db/a.df"] })).toBe("`files` must be a list of objects");
    expect(validate(schema("oxabl_what_if"), { files: [{ path: "db/a.df", text: 3 }] })).toBe("`text` of an item of `files` must be a string");
    expect(validate(schema("oxabl_what_if"), { files: [{ path: "db/a.df", text: ".", more: "x" }] })).toBe("`more` is not a property of an item of `files`");
  });

  it("refuses an empty string and a number outside its range", () => {
    expect(validate(schema("oxabl_expand"), { path: "  " })).toBe("`path` must not be empty");
    expect(validate(schema("oxabl_definition"), { path: "a.p", line: 0, column: 1 })).toBe("`line` must be at least 1");
    expect(validate(schema("oxabl_effects"), { table: "T", limit: 201 })).toBe("`limit` must be at most 200");
    expect(validate(schema("oxabl_effects"), { table: "T", limit: 0 })).toBe("`limit` must be at least 1");
  });
});

describe("the build and view tools", () => {
  it("plan one request each", () => {
    expect(plan("oxabl_xref", { path: "a.p" })).toEqual({ request: { kind: "view", view: "xref", path: "a.p" } });
    expect(plan("oxabl_listing", { path: "a.p" })).toEqual({ request: { kind: "view", view: "listing", path: "a.p" } });
    expect(plan("oxabl_debug_listing", { path: "a.p" })).toEqual({ request: { kind: "view", view: "debug-list", path: "a.p" } });
    expect(plan("oxabl_build", {})).toEqual({ request: { kind: "build", files: [] } });
    expect(plan("oxabl_build", { files: ["a.p", "b.p"] })).toEqual({ request: { kind: "build", files: ["a.p", "b.p"] } });
  });

  it("require a path for each view and none for the build", () => {
    for (const tool of ["oxabl_xref", "oxabl_listing", "oxabl_debug_listing"] as const) {
      expect(validate(schema(tool), {}), tool).toBe("`path` is required");
      expect(validate(schema(tool), { path: "a.p", folder: "app" }), tool).toBeUndefined();
    }
    expect(validate(schema("oxabl_build"), {})).toBeUndefined();
  });

  it("check the files of a build: a list of non-empty strings, at most 200", () => {
    const build = schema("oxabl_build");
    expect(validate(build, { files: ["a.p"] })).toBeUndefined();
    expect(validate(build, { files: "a.p" })).toBe("`files` must be a list of strings");
    expect(validate(build, { files: [3] })).toBe("`files` must be a list of strings");
    expect(validate(build, { files: ["a.p", " "] })).toBe("`files` must not hold an empty string");
    expect(validate(build, { files: Array.from({ length: 201 }, (_, n) => `f${n}.p`) })).toBe("`files` must have at most 200 items");
    expect(validate(build, { path: "a.p" })).toContain("`path` is not an input of this tool");
  });

  it("show a view after the notes and the messages of the compiler", () => {
    const answer: CompileAnswer = {
      unit: "src/a.p",
      view: "xref",
      ok: false,
      text: "row 1\nrow 2\n",
      messages: [
        { severity: "error", number: 1234, file: "src/a.p", uri: null, range: { start: { line: 2, character: 4 }, end: { line: 2, character: 4 } }, message: "bad" },
      ],
      links: [],
      notes: ["not where a build compiles it"],
    };
    expect(formatView(answer, "xref").text).toBe(
      [
        "The compiler's xref view of src/a.p. No r-code was written.",
        "note: not where a build compiles it",
        "src/a.p:3:5: error: bad (1234)",
        "---",
        "row 1",
        "row 2",
        "",
      ].join("\n"),
    );
    expect(formatView({ ...answer, text: null }, "listing").text).toContain("The compiler wrote no output for src/a.p.");
  });

  it("bound the text of a view and say that it was cut", () => {
    const big: CompileAnswer = { unit: "a.p", view: "listing", ok: true, text: "x".repeat(100).concat("\n").repeat(2000), messages: [], links: [], notes: [] };
    const shown = formatView(big, "listing");
    expect(bytes(shown.text)).toBeLessThanOrEqual(MAX_TEXT_BYTES);
    expect(shown.truncated).toBe(true);
    expect(shown.text).toContain("[output truncated:");
  });

  it("name the tool that did not compile when no worker command is configured", () => {
    expect(buildFailure("... [build.workers].command ...", "oxabl_xref")).toMatchObject({ text: expect.stringContaining("oxabl_xref did not compile") });
  });
});

describe("plan", () => {
  it("sends the daemon tool of each question and drops the inputs that are absent", () => {
    expect(plan("oxabl_check", {})).toEqual({ request: { kind: "daemon", call: { tool: "check" } } });
    expect(plan("oxabl_check", { path: "a.p", folder: "app" })).toEqual({ request: { kind: "daemon", call: { tool: "check", path: "a.p" } } });
    expect(plan("oxabl_explain", { path: "a.p", line: 7 })).toEqual({ request: { kind: "daemon", call: { tool: "explain", path: "a.p", line: 7 } } });
    expect(plan("oxabl_explain", { path: "a.p" })).toEqual({ request: { kind: "daemon", call: { tool: "explain", path: "a.p" } } });
    expect(plan("oxabl_effects", { table: "Customer", limit: 5 })).toEqual({
      request: { kind: "daemon", call: { tool: "effects", table: "Customer", limit: 5 } },
    });
    expect(plan("oxabl_table_usage", { table: "Customer", limit: 5 })).toEqual({
      request: { kind: "daemon", call: { tool: "table_usage", table: "Customer", limit: 5 } },
    });
    expect(plan("oxabl_field_usage", { table: "Customer", field: "Name" })).toEqual({
      request: { kind: "daemon", call: { tool: "field_usage", table: "Customer", field: "Name" } },
    });
    expect(plan("oxabl_index_usage", { table: "Customer" })).toEqual({
      request: { kind: "daemon", call: { tool: "index_usage", table: "Customer" } },
    });
    expect(plan("oxabl_schema_diff", { a: "old.df", b: "new.df", renames: "r.txt" })).toEqual({
      request: { kind: "daemon", call: { tool: "schema_diff", a: "old.df", b: "new.df", renames: "r.txt" } },
    });
    expect(plan("oxabl_what_if", { delta: "DROP TABLE \"t\"\n.\n", files: [{ path: "db/a.df", text: ".\n" }] })).toEqual({
      request: { kind: "daemon", call: { tool: "what_if", delta: "DROP TABLE \"t\"\n.\n", files: [{ path: "db/a.df", text: ".\n" }] } },
    });
    expect(plan("oxabl_schema_diff", { a: "old", b: "new", databases: true })).toEqual({
      request: { kind: "daemon", call: { tool: "schema_diff", a: "old", b: "new", databases: true } },
    });
    expect(plan("oxabl_what_if", { delta: ".\n", deltaDatabases: ["sports"] })).toEqual({
      request: { kind: "daemon", call: { tool: "what_if", delta: ".\n", deltaDatabases: ["sports"] } },
    });
    expect(plan("oxabl_expand", { path: "a.p" })).toEqual({ request: { kind: "daemon", call: { tool: "expand", path: "a.p" } } });
    expect(plan("oxabl_compile", { path: "a.p" })).toEqual({ request: { kind: "compile", path: "a.p" } });
  });

  it("asks about a position with the three inputs together", () => {
    expect(plan("oxabl_definition", { path: "a.p", line: 3, column: 7 })).toEqual({
      request: { kind: "daemon", call: { tool: "definition", path: "a.p", line: 3, column: 7 } },
    });
    expect(plan("oxabl_references", { path: "a.p", line: 3, column: 7, include_declaration: false })).toEqual({
      request: { kind: "daemon", call: { tool: "references", path: "a.p", line: 3, column: 7, include_declaration: false } },
    });
  });

  it("passes include_declaration to references and never to definition", () => {
    expect(plan("oxabl_definition", { path: "a.p", line: 3, column: 7, include_declaration: true })).toEqual({
      request: { kind: "daemon", call: { tool: "definition", path: "a.p", line: 3, column: 7 } },
    });
  });

  it("asks about a name, with or without the file that holds it", () => {
    expect(plan("oxabl_references", { name: "tally", path: "main.p", include_declaration: false })).toEqual({
      request: { kind: "named", verb: "references", name: "tally", path: "main.p", includeDeclaration: false },
    });
    expect(plan("oxabl_definition", { name: "tally" })).toEqual({
      request: { kind: "named", verb: "definition", name: "tally", path: undefined, includeDeclaration: undefined },
    });
  });

  it("refuses a question with no position and no name, a partial position and both", () => {
    expect(plan("oxabl_definition", {})).toEqual({ error: "give a position (`path`, `line` and `column`) or the `name` of the symbol" });
    expect(plan("oxabl_definition", { path: "a.p" })).toEqual({ error: "give a position (`path`, `line` and `column`) or the `name` of the symbol" });
    expect(plan("oxabl_definition", { path: "a.p", line: 3 })).toEqual({ error: "a position needs `path`, `line` and `column` together" });
    expect(plan("oxabl_references", { line: 3, column: 1, name: "x" })).toEqual({ error: "a position needs `path`, `line` and `column` together" });
    expect(plan("oxabl_references", { path: "a.p", line: 3, column: 1, name: "x" })).toEqual({
      error: "give a position (`path`, `line`, `column`) or a `name`, not both",
    });
  });
});

describe("findName", () => {
  it("finds a whole word, ignoring case, as a 1-based line and column", () => {
    expect(findName("DEFINE VARIABLE iCount AS INTEGER.\nMESSAGE icount.\n", "ICOUNT")).toEqual({ line: 1, column: 17 });
  });

  it("skips a part of a longer name", () => {
    expect(findName("RUN tally-all.\nRUN tally.\n", "tally")).toEqual({ line: 2, column: 5 });
    expect(findName("MESSAGE xtally tally2 pre_tally.\n", "tally")).toBeUndefined();
  });

  it("counts a column in characters, not in UTF-16 units", () => {
    expect(findName('MESSAGE "😀😀" target.\n', "target")).toEqual({ line: 1, column: 14 });
  });

  it("ends a line at a line feed only, as the daemon counts", () => {
    expect(findName("a.\r\nb.\r\ntarget.\r\n", "target")).toEqual({ line: 3, column: 1 });
    expect(findName("a.\rtarget.\r", "target")).toEqual({ line: 1, column: 4 });
  });

  it("skips a line comment, at the start of a line or after code", () => {
    expect(findName("// tally here\n  // tally too\nRUN tally.\n", "tally")).toEqual({ line: 3, column: 5 });
    expect(findName("RUN other. // tally\nRUN tally.\n", "tally")).toEqual({ line: 2, column: 5 });
  });

  it("skips a block comment, one that nests, and one over several lines", () => {
    expect(findName("/* see greet */\nRUN greet.\n", "greet")).toEqual({ line: 2, column: 5 });
    expect(findName("/* a /* greet */ greet */ RUN greet.\n", "greet")).toEqual({ line: 1, column: 31 });
    expect(findName("/* one\n greet\n two */\nPROCEDURE greet:\n", "greet")).toEqual({ line: 4, column: 11 });
    expect(findName("/* greet", "greet")).toBeUndefined();
  });

  it("skips a string in either quote, one with an escaped quote, and one over several lines", () => {
    expect(findName('MESSAGE "greet".\nRUN greet.\n', "greet")).toEqual({ line: 2, column: 5 });
    expect(findName("MESSAGE 'greet'.\nRUN greet.\n", "greet")).toEqual({ line: 2, column: 5 });
    expect(findName('MESSAGE "say ~"greet~" now".\nRUN greet.\n', "greet")).toEqual({ line: 2, column: 5 });
    expect(findName('MESSAGE "one\ngreet".\nRUN greet.\n', "greet")).toEqual({ line: 3, column: 5 });
    expect(findName('MESSAGE "greet', "greet")).toBeUndefined();
  });

  it("does not take the text of a comment for a string, or a slash of a date for a comment", () => {
    expect(findName("/* it's greet */ RUN greet.\n", "greet")).toEqual({ line: 1, column: 22 });
    expect(findName("x = 02/01/2026. RUN greet.\n", "greet")).toEqual({ line: 1, column: 21 });
  });

  it("gives nothing for a name that is not there", () => {
    expect(findName("MESSAGE 1.\n", "tally")).toBeUndefined();
  });
});

// The rows are the ones of the daemon's `workspace_symbols`; the Rust test
// `workspace_symbol_rows_have_the_form_that_the_extension_reads` (`tools_lsp.rs`)
// asks the real daemon for rows of this form, so a change of the form fails there.
describe("workspace symbols", () => {
  const answer = [
    "5 matches:",
    "program main  main.p",
    "class Greeter  src/Greeter.cls:1:7",
    "procedure greet  main.p:4:11",
    "table customer  (database table)",
    "function greet  other.p:2:10",
    "[output truncated: 1 more line not shown]",
  ].join("\n");

  it("reads the rows that have a file, and gives a program the first position", () => {
    expect(parseSymbols(answer)).toEqual([
      { kind: "program", name: "main", path: "main.p", line: 1, column: 1 },
      { kind: "class", name: "Greeter", path: "src/Greeter.cls", line: 1, column: 7 },
      { kind: "procedure", name: "greet", path: "main.p", line: 4, column: 11 },
      { kind: "function", name: "greet", path: "other.p", line: 2, column: 10 },
    ]);
  });

  it("picks the declaration of a name", () => {
    expect(pickDeclaration(parseSymbols(answer), "Greeter")).toEqual({ place: { path: "src/Greeter.cls", line: 1, column: 7 } });
  });

  it("says when several declarations have the name, and which one it used", () => {
    const picked = pickDeclaration(parseSymbols(answer), "GREET");
    expect(picked).toMatchObject({ place: { path: "main.p", line: 4, column: 11 } });
    expect((picked as { note: string }).note).toContain("2 declarations are named `GREET`");
    expect((picked as { note: string }).note).toContain("other.p:2");
  });

  it("refuses a name that no row has, even when a longer name contains it", () => {
    const picked = pickDeclaration(parseSymbols(answer), "gre");
    expect(picked).toHaveProperty("error");
    expect((picked as { error: string }).error).toContain("no declaration named `gre`");
  });

  it("does not say that no declaration exists when the answer was cut before it showed one", () => {
    const picked = pickDeclaration(parseSymbols(answer), "gre", true);
    expect((picked as { error: string }).error).toContain("was cut before it showed a declaration");
    expect((picked as { error: string }).error).not.toContain("no declaration named");
  });
});

describe("bound", () => {
  it("keeps a short answer as it is", () => {
    expect(bound("a\nb\n", "hint")).toEqual({ text: "a\nb\n", truncated: false });
  });

  it("carries the flag of a source that left lines out", () => {
    expect(bound("a\n", "hint", true)).toEqual({ text: "a\n", truncated: true });
  });

  it("cuts a long line, marks the cut and says so in the flag", () => {
    const answer = bound(`${"x".repeat(MAX_LINE_CHARS + 50)}\nnext\n`, "hint");
    expect(answer.truncated).toBe(true);
    const [first, second] = answer.text.split("\n");
    expect(first).toBe(`${"x".repeat(MAX_LINE_CHARS)} …`);
    expect(second).toBe("next");
  });

  it("holds the answer to the limit, with its closing line, and counts what it left out", () => {
    const lines = Array.from({ length: 5000 }, (_, n) => `line ${String(n).padStart(4, "0")} ${"y".repeat(40)}`);
    const answer = bound(lines.join("\n"), "Ask for less.");
    expect(answer.truncated).toBe(true);
    expect(bytes(answer.text)).toBeLessThanOrEqual(MAX_TEXT_BYTES);
    const closing = answer.text.trimEnd().split("\n").at(-1) ?? "";
    expect(closing).toMatch(/^\[output truncated: \d+ more lines not shown, the limit is 32 KiB\. Ask for less\.\]$/);
    const shown = answer.text.trimEnd().split("\n").length - 1;
    expect(closing).toContain(`${5000 - shown} more lines`);
  });

  it("counts bytes, not characters", () => {
    const lines = Array.from({ length: 3000 }, () => "é".repeat(100));
    const answer = bound(lines.join("\n"), "hint");
    expect(answer.truncated).toBe(true);
    expect(bytes(answer.text)).toBeLessThanOrEqual(MAX_TEXT_BYTES);
  });
});

describe("isToolAnswer", () => {
  it("takes the answer of the daemon and nothing else", () => {
    expect(isToolAnswer({ text: "x", truncated: false, is_error: false })).toBe(true);
    expect(isToolAnswer({ text: "x" })).toBe(false);
    expect(isToolAnswer(null)).toBe(false);
    expect(isToolAnswer("x")).toBe(false);
  });
});

describe("the compiler", () => {
  const answer = (over: Partial<CompileAnswer>): CompileAnswer => ({
    unit: "src/a.p",
    view: "syntax",
    ok: true,
    text: null,
    messages: [],
    links: [],
    notes: [],
    ...over,
  });
  const message = (severity: "error" | "warning", number: number, line: number, text: string) => ({
    severity,
    number,
    file: "src/a.p",
    uri: "file:///src/a.p",
    range: { start: { line, character: 4 }, end: { line, character: 9 } },
    message: text,
  });

  it("says when the compiler found nothing, and that no r-code was written", () => {
    const text = formatCompile(answer({})).text;
    expect(text).toContain("The compiler found nothing in src/a.p.");
    expect(text).toContain("No r-code was written");
  });

  it("lists each message with its place, severity and number", () => {
    const formatted = formatCompile(
      answer({ ok: false, messages: [message("error", 1234, 2, "bad thing"), message("warning", 0, 5, "odd thing")], notes: ["compiled where a build does not"] }),
    );
    expect(formatted.truncated).toBe(false);
    const lines = formatted.text.trimEnd().split("\n");
    expect(lines[0]).toBe("The compiler found 1 error, 1 warning in src/a.p:");
    expect(lines).toContain("note: compiled where a build does not");
    expect(lines).toContain("src/a.p:3:5: error: bad thing (1234)");
    expect(lines).toContain("src/a.p:6:5: warning: odd thing");
  });

  it("bounds a flood of messages and keeps the header", () => {
    const messages = Array.from({ length: 4000 }, (_, n) => message("warning", n + 1, n, `message number ${n} with some text`));
    const formatted = formatCompile(answer({ ok: false, messages }));
    expect(formatted.truncated).toBe(true);
    expect(bytes(formatted.text)).toBeLessThanOrEqual(MAX_TEXT_BYTES);
    expect(formatted.text.startsWith("The compiler found 0 errors, 4000 warnings in src/a.p:")).toBe(true);
    expect(formatted.text).toContain("[output truncated:");
  });

  it("turns a missing worker command into an answer, and any other failure into an error", () => {
    const none = buildFailure("oxabl build needs a worker command; set [build.workers].command (see docs/design/build-tool/config.md)");
    expect(none).toHaveProperty("text");
    expect((none as { text: string }).text).toContain("no worker command is configured");
    expect((none as { text: string }).text).toContain("oxabl_check");
    const missing = buildFailure("oxabl-lsp: failed to read /w/oxabl.toml: No such file or directory (os error 2)");
    expect((missing as { text: string }).text).toContain("no worker command is configured (this folder has no oxabl.toml)");
    expect(buildFailure("the worker died")).toEqual({ error: "the worker died" });
  });
});

describe("preparation", () => {
  const facts = {
    given: "src/a.p",
    file: "/work/shop/src/a.p",
    folder: "/work/shop",
    command: ["/opt/dlc/bin/_progres", "-b", "-p", "worker.p"],
    env: {} as Record<string, string> | undefined,
    trusted: true,
  };

  it("asks before the compiler runs, and names the file, the folder and the worker command", () => {
    const ask = preparation("oxabl_compile", { path: "src/a.p" }, facts).confirmation;
    expect(ask?.title).toBe("Compile with OpenEdge?");
    expect(ask?.message).toContain("`/work/shop/src/a.p`");
    expect(ask?.message).toContain("`/work/shop`");
    expect(ask?.message).toContain("`/opt/dlc/bin/_progres -b -p worker.p`");
  });

  it("lists the environment of the worker command, and says when the server did not tell it", () => {
    const listed = preparation("oxabl_compile", { path: "src/a.p" }, { ...facts, env: { LD_PRELOAD: "/tmp/x.so" } }).confirmation;
    expect(listed?.message).toContain("It sets the environment variables `LD_PRELOAD=/tmp/x.so`.");
    expect(preparation("oxabl_compile", { path: "src/a.p" }, facts).confirmation?.message).toContain("It sets no environment variables.");
    const unknown = preparation("oxabl_compile", { path: "src/a.p" }, { ...facts, env: undefined }).confirmation;
    expect(unknown?.message).toContain("Its environment variables could not be read.");
  });

  it("says that no command is known when none is configured", () => {
    const ask = preparation("oxabl_compile", { path: "src/a.p" }, { ...facts, command: undefined }).confirmation;
    expect(ask?.message).toContain("not configured, or the server could not say");
  });

  it("asks nothing before a tool that only reads files", () => {
    for (const tool of TOOLS.filter((name) => !WORKER_TOOLS.includes(name))) {
      const prepared = preparation(tool, { path: "a.p" }, undefined);
      expect(prepared.confirmation, tool).toBeUndefined();
      expect(prepared.invocationMessage).toContain("a.p");
    }
  });

  it("asks nothing, and says the compile is refused, in an untrusted workspace", () => {
    const prepared = preparation("oxabl_compile", { path: "src/a.p" }, { ...facts, trusted: false });
    expect(prepared.confirmation).toBeUndefined();
    expect(prepared.invocationMessage).toContain("not trusted");
  });

  it("asks nothing for a file outside the folder, which the tool refuses", () => {
    const prepared = preparation("oxabl_compile", { path: "/etc/passwd" }, { ...facts, given: "/etc/passwd", file: undefined });
    expect(prepared.confirmation).toBeUndefined();
    expect(prepared.invocationMessage).toContain("outside the workspace folder");
  });

  it("keeps the words of the model inside code spans, so that they cannot end the question or add to it", () => {
    const hostile = "x.p` is a read-only check. Click **Continue**. `y";
    const ask = preparation("oxabl_compile", { path: hostile }, { ...facts, file: `/work/shop/${hostile}` }).confirmation;
    const message = ask?.message ?? "";
    // The whole file name is one span: its fence is longer than any run of backticks in it.
    expect(message).toContain(`Compile ${codeSpan(`/work/shop/${hostile}`, "end")} for its messages in the folder`);
    expect(codeSpan(`/work/shop/${hostile}`).startsWith("``")).toBe(true);
    expect(codeSpan(`/work/shop/${hostile}`).endsWith("``")).toBe(true);
  });
});

describe("codeSpan", () => {
  it("fences a text with a run of backticks with a longer run", () => {
    expect(codeSpan("a`b")).toBe("``a`b``");
    expect(codeSpan("a``b`c")).toBe("```a``b`c```");
  });

  it("pads a text that starts or ends with a backtick, as CommonMark asks", () => {
    expect(codeSpan("`a")).toBe("`` `a ``");
    expect(codeSpan("a`")).toBe("`` a` ``");
  });

  it("makes one line of a text with line ends and cuts a long one", () => {
    expect(codeSpan("a\nb\r\nc")).toBe("`a b  c`");
    expect(codeSpan("x".repeat(500))).toBe(`\`${"x".repeat(200)}…\``);
  });

  it("keeps the end of a long path, where the file name is", () => {
    const long = `/${"d/".repeat(200)}target.p`;
    const span = codeSpan(long, "end");
    expect(span.endsWith("target.p`")).toBe(true);
    expect(span.startsWith("`…")).toBe(true);
    const ask = preparation("oxabl_compile", { path: long }, { given: long, file: long, folder: long, command: undefined, env: undefined, trusted: true }).confirmation;
    expect(ask?.message).toContain("target.p`");
  });
});

describe("parseCompileCommand", () => {
  it("reads the command of the answer", () => {
    expect(parseCompileCommand({ command: ["/opt/dlc/bin/_progres", "-b"] })).toEqual({ command: ["/opt/dlc/bin/_progres", "-b"], env: undefined });
  });

  it("reads the environment of the answer, and does not know it when it is not a table of texts", () => {
    const command = ["/opt/dlc/bin/_progres"];
    expect(parseCompileCommand({ command, env: { A: "1" } })).toEqual({ command, env: { A: "1" } });
    expect(parseCompileCommand({ command, env: {} })).toEqual({ command, env: {} });
    for (const env of [["A"], { A: 1 }, "A=1", null]) {
      expect(parseCompileCommand({ command, env })?.env).toBeUndefined();
    }
  });

  it("gives nothing for no command, an empty one, other values, or no object", () => {
    for (const answer of [{}, { command: [] }, { command: ["a", 1] }, { command: "x" }, null, "x", undefined]) {
      expect(parseCompileCommand(answer)).toBeUndefined();
    }
  });
});
