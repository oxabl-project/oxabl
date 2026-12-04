/** The views that `oxabl/compileView` makes. */
export type ViewName = "listing" | "debug-list" | "xref" | "xref-xml" | "preprocess";

interface ViewInfo {
  /** The command that shows the view. */
  command: string;
  /** What the command is called, and what the view is called in its title. */
  title: string;
  /** The extension of the view's name, which VS Code reads to colour it. */
  suffix: string;
  /** The language the editor gives the view. */
  language: string;
}

export const VIEWS: Record<ViewName, ViewInfo> = {
  listing: { command: "oxabl.compile.listing", title: "Show Compiler Listing", suffix: "lst", language: "plaintext" },
  "debug-list": { command: "oxabl.compile.debugList", title: "Show Debug Listing", suffix: "dbg", language: "plaintext" },
  xref: { command: "oxabl.compile.xref", title: "Show XREF (Text)", suffix: "xref", language: "plaintext" },
  "xref-xml": { command: "oxabl.compile.xrefXml", title: "Show XREF (XML)", suffix: "xref.xml", language: "xml" },
  preprocess: { command: "oxabl.compile.preprocess", title: "Show Preprocessed Source", suffix: "i", language: "abl" },
};

interface Place {
  line: number;
  character: number;
}

/** One message of the compiler, placed in the file it is in. */
export interface CompilerMessage {
  severity: "error" | "warning";
  /** `0` when the compiler gives no number. */
  number: number;
  file: string;
  /** `null` when the path has no URI. */
  uri: string | null;
  range: { start: Place; end: Place };
  message: string;
}

/** A line of an XREF that names a line of a source file. */
export interface Link {
  outputLine: number;
  uri: string | null;
  file: string;
  /** From 0. */
  line: number;
}

/** The answer of `oxabl/compileView` and `oxabl/checkSyntax`. */
export interface CompileAnswer {
  unit: string;
  view: ViewName | "syntax";
  ok: boolean;
  /** `null` for check syntax, and when the compiler wrote no output. */
  text: string | null;
  messages: CompilerMessage[];
  links: Link[];
  notes: string[];
}

/** Whether a value is an answer of the two requests. A server without them answers an error instead. */
export function isCompileAnswer(value: unknown): value is CompileAnswer {
  if (typeof value !== "object" || value === null) {
    return false;
  }
  const answer = value as Partial<CompileAnswer>;
  return (
    typeof answer.unit === "string" &&
    typeof answer.ok === "boolean" &&
    (answer.text === null || typeof answer.text === "string") &&
    Array.isArray(answer.messages) &&
    Array.isArray(answer.links) &&
    Array.isArray(answer.notes)
  );
}

/** The name of a view: `a.p (listing).lst` for `src/a.p`. */
export function viewName(unit: string, view: ViewName): string {
  const base = unit.slice(Math.max(unit.lastIndexOf("/"), unit.lastIndexOf("\\")) + 1);
  return `${base} (${view}).${VIEWS[view].suffix}`;
}

/** The messages of an answer by the file they are in; one with no URI goes to `fallback`. */
export function messagesByFile(answer: CompileAnswer, fallback: string): Map<string, CompilerMessage[]> {
  const byFile = new Map<string, CompilerMessage[]>();
  for (const message of answer.messages) {
    const key = message.uri ?? fallback;
    byFile.set(key, [...(byFile.get(key) ?? []), message]);
  }
  return byFile;
}

/** `3 errors, 1 warning` for the messages of an answer. */
export function countsOf(messages: CompilerMessage[]): string {
  const errors = messages.filter((m) => m.severity === "error").length;
  const warnings = messages.length - errors;
  const plural = (n: number, word: string) => `${n} ${word}${n === 1 ? "" : "s"}`;
  return `${plural(errors, "error")}, ${plural(warnings, "warning")}`;
}

/** The text of a message as the Problems panel shows it. */
export function messageText(message: CompilerMessage): string {
  return message.number > 0 ? `${message.message} (${message.number})` : message.message;
}

/**
 * What to tell the person after a view: a compile with errors and no output
 * says why there is nothing to show, and the notes (a file that is not where a
 * build compiles it) are never dropped.
 */
export function plan(answer: CompileAnswer, view: ViewName): { open: boolean; warnings: string[] } {
  const warnings = [...answer.notes];
  const errors = answer.messages.filter((m) => m.severity === "error");
  if (answer.text === null) {
    const first = errors[0];
    warnings.push(
      first
        ? `the compiler wrote no ${view} for ${answer.unit}: ${first.message}`
        : `the compiler wrote no ${view} for ${answer.unit}`,
    );
    return { open: false, warnings };
  }
  if (!answer.ok) {
    warnings.push(`${answer.unit} has compile errors (${countsOf(answer.messages)}); the view may be incomplete`);
  }
  return { open: true, warnings };
}
