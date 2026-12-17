// The rules of the `oxabl_build` language model tool, free of any `vscode`
// import so that vitest runs them: which root a call builds, the arguments of
// the process, the question before it, and the bounded answer. The answer has
// the form of the one that `oxabl mcp` gives for its `build` tool.

import * as path from "node:path";

import { bound, codeSpan, envSummary, type Preparation } from "./lmToolsModel";
import { isInside } from "./roots";

/** The most failed units, and the most messages of one unit, that an answer lists. */
const MAX_FAILED_UNITS = 20;
const MAX_UNIT_MESSAGES = 20;
const MAX_NOTES = 10;

/** How long the build waits for the workspace lock of a build outside this window, in seconds. */
export const TOOL_LOCK_WAIT_SECONDS = 30;

/** A build root, as the window knows it and as the file system names it (links followed). */
export interface RootEntry {
  dir: string;
  real: string;
}

/**
 * The build root that a call builds: the one that holds each of `files` (real
 * paths), or, with none, the only root in the folder `folder` (a real path).
 */
export function pickBuildRoot(roots: RootEntry[], folder: string | undefined, files: string[]): { dir: string } | { error: string } {
  if (files.length > 0) {
    return pickByFiles(roots, files);
  }
  if (folder === undefined) {
    return { error: "the window has no workspace folder to build" };
  }
  const inFolder = roots.filter((root) => isInside(root.real, folder));
  if (inFolder.length === 1) {
    return { dir: inFolder[0].dir };
  }
  if (inFolder.length === 0) {
    return {
      error:
        `${folder} holds no project that builds: a project needs an oxabl.toml with [build.workers].command and ` +
        '[build].output or [build].rcode = "beside-source"',
    };
  }
  const names = inFolder.map((root) => path.relative(folder, root.real) || ".").join(", ");
  return { error: `${folder} holds ${inFolder.length} projects that build (${names}): name a file of one in \`files\`` };
}

function pickByFiles(roots: RootEntry[], files: string[]): { dir: string } | { error: string } {
  const owners = new Set<string>();
  for (const file of files) {
    const owner = roots.filter((root) => isInside(file, root.real)).sort((a, b) => b.real.length - a.real.length)[0];
    if (!owner) {
      return { error: `${file} is in no project that builds: a project needs an oxabl.toml with [build.workers].command and an output` };
    }
    owners.add(owner.dir);
  }
  if (owners.size > 1) {
    return { error: `the files belong to ${owners.size} projects (${[...owners].join(", ")}): build them in separate calls` };
  }
  return { dir: [...owners][0] };
}

/** The build setup of a root, read when the question is asked and again when the call runs. */
export interface ToolSetup {
  command: string[];
  env: Record<string, string>;
  output: string | undefined;
}

/** What the extension knows about a build before it asks the person. */
export interface BuildPlan {
  /** The project directory. */
  root: string;
  /** The worker command of the project, as `--print-config` reports it. */
  command: string[];
  /** The extra environment of the worker command, as `--print-config` reports it. */
  env: Record<string, string>;
  /** Where the r-code goes: a directory below the root, or `undefined` for beside the sources. */
  output: string | undefined;
  /** The files to treat as changed, real paths. */
  files: string[];
}

/**
 * What the extension shows before `oxabl_build` runs. A build starts the worker
 * command of `oxabl.toml` (an OpenEdge AVM, which can take a license seat and
 * database connections) and writes r-code, so the person is asked each time,
 * and the question names the folder, the command and where the r-code goes.
 * Every piece that the model can choose is in a code span that no text of it can
 * end. The command is the one that `oxabl build --print-config` reports with
 * the settings that the build itself uses (`oxabl.build.args`). A build that the
 * tool will refuse (an untrusted workspace, no project) asks nothing.
 */
export function buildPreparation(plan: BuildPlan | undefined, trusted: boolean, problem: string | undefined): Preparation {
  if (!trusted) {
    return { invocationMessage: "oxabl_build will not build: the workspace is not trusted" };
  }
  if (plan === undefined) {
    return { invocationMessage: `oxabl_build will not build: ${problem ?? "no project to build"}` };
  }
  const where = plan.output === undefined ? "beside the source files" : `to ${codeSpan(plan.output, "end")}`;
  const shown = plan.files.slice(0, 3).map((file) => codeSpan(path.relative(plan.root, file) || file, "end"));
  const files =
    plan.files.length === 0
      ? "It builds what changed."
      : `It treats ${plan.files.length} named file${plan.files.length === 1 ? "" : "s"} as changed (${shown.join(", ")}${plan.files.length > 3 ? ", …" : ""}).`;
  const env = envSummary(plan.env);
  return {
    invocationMessage: `Building ${plan.root} with the OpenEdge compiler`,
    complete: env.complete,
    confirmation: {
      title: "Build with OpenEdge?",
      message:
        `Build the project in ${codeSpan(plan.root, "end")} and write r-code ${where}? ` +
        `This runs ${codeSpan(plan.command.join(" "))} (an OpenEdge AVM, which may take a license seat). ${env.text} ${files}`,
    },
  };
}

/** Whether two plans build the same thing in the same way. */
export function samePlan(a: BuildPlan, b: BuildPlan): boolean {
  const same = (x: string[], y: string[]) => x.length === y.length && x.every((value, at) => value === y[at]);
  const envOf = (env: Record<string, string>) => Object.entries(env).sort(([x], [y]) => (x < y ? -1 : x > y ? 1 : 0)).flat();
  return a.root === b.root && a.output === b.output && same(a.command, b.command) && same(envOf(a.env), envOf(b.env)) && same(a.files, b.files);
}

/** The most questions that wait for their call. */
const MAX_REMEMBERED = 64;

/** How long a question waits for its call, in milliseconds. */
export const CONFIRMATION_TTL_MS = 5 * 60 * 1000;

/**
 * What the person was asked before each `oxabl_build` call: the call builds that
 * plan and no other. `prepareInvocation` remembers the plan of its question and
 * `invoke` takes it once. A call with no plan (the setup could not be read, no
 * question was asked) builds nothing, so a failure of the question never lets a
 * build through without it. The key is the input of the call, as the model gave it.
 * A plan is kept for `CONFIRMATION_TTL_MS`.
 *
 * A remembered plan means that a question was put, not that the person answered
 * it: VS Code puts no dialog for an auto-approved tool, and it gives the call no
 * signal that tells the two apart. The wait limit stops a question that the
 * person denied from approving a later call.
 */
export class BuildConfirmations {
  private readonly plans = new Map<string, { plan: BuildPlan; at: number }>();

  constructor(private readonly now: () => number = Date.now) {}

  /** The question of `input` asked about `plan`; `undefined` when it asked nothing that a build may follow. */
  remember(input: unknown, plan: BuildPlan | undefined): void {
    const key = JSON.stringify(canonical(input));
    this.plans.delete(key);
    if (plan === undefined) {
      return;
    }
    this.plans.set(key, { plan, at: this.now() });
    if (this.plans.size > MAX_REMEMBERED) {
      this.plans.delete(this.plans.keys().next().value as string);
    }
  }

  /** The plan that was asked for `input`; a plan is taken once, and not after its time. */
  take(input: unknown): BuildPlan | undefined {
    const key = JSON.stringify(canonical(input));
    const kept = this.plans.get(key);
    this.plans.delete(key);
    return kept !== undefined && this.now() - kept.at <= CONFIRMATION_TTL_MS ? kept.plan : undefined;
  }
}

/** `value` with the keys of each object in order, so that equal inputs have one text. */
function canonical(value: unknown): unknown {
  if (Array.isArray(value)) {
    return value.map(canonical);
  }
  if (typeof value === "object" && value !== null) {
    return Object.fromEntries(Object.entries(value).sort(([a], [b]) => (a < b ? -1 : a > b ? 1 : 0)).map(([key, item]) => [key, canonical(item)]));
  }
  return value;
}

/** The arguments of the `oxabl build` process of a tool call. The files go last: `--files` takes every argument up to the next option. */
export function buildArgs(root: string, report: string, extra: string[], files: string[]): string[] {
  const args = ["build", "--root", root, "--events", "--wait-lock", String(TOOL_LOCK_WAIT_SECONDS)];
  if (!extra.includes("--report")) {
    args.push("--report", report);
  }
  args.push(...extra);
  if (files.length > 0) {
    args.push("--files", ...files);
  }
  return args;
}

/** One failed unit of a report. */
export interface FailedUnit {
  path: string;
  messages: string[];
}

/** A unit that did not fail and has messages: `compiled`, `fetched` or `up to date`. */
export interface MessageUnit extends FailedUnit {
  state: string;
}

/** What the answer needs of the report of `oxabl build --report`. */
export interface BuildReportView {
  compiled: number;
  fetched: number;
  upToDate: number;
  failed: number;
  skipped: number;
  notes: string[];
  failedUnits: FailedUnit[];
  /** The other units with messages, up-to-date and fetched units included. */
  messageUnits: MessageUnit[];
}

const count = (value: unknown): number => (typeof value === "number" ? value : 0);

/** `file:row:column: severity: text (number)`, as `oxabl_compile` writes a message. */
function messageLine(message: Record<string, unknown>): string {
  const row = count(message.row);
  const place = row > 0 ? `:${row}:${count(message.column)}` : "";
  const number = count(message.number);
  const file = typeof message.file === "string" ? message.file : "?";
  const type = typeof message.type === "string" ? message.type : "error";
  const text = typeof message.text === "string" ? message.text : "";
  return `${file}${place}: ${type}: ${text}${number > 0 ? ` (${number})` : ""}`;
}

/** The report of a build, or `undefined` when `text` is not one. */
export function parseBuildReport(text: string): BuildReportView | undefined {
  let report: { summary?: Record<string, unknown>; notes?: unknown; units?: unknown };
  try {
    report = JSON.parse(text) as typeof report;
  } catch {
    return undefined;
  }
  if (typeof report !== "object" || report === null || typeof report.summary !== "object" || report.summary === null) {
    return undefined;
  }
  const units = Array.isArray(report.units) ? (report.units as Record<string, unknown>[]) : [];
  return {
    compiled: count(report.summary.compiled),
    fetched: count(report.summary.fetched),
    upToDate: count(report.summary.up_to_date),
    failed: count(report.summary.failed),
    skipped: count(report.summary.skipped),
    notes: Array.isArray(report.notes) ? report.notes.filter((note): note is string => typeof note === "string") : [],
    failedUnits: units
      .filter((unit) => unit.status === "fail")
      .map((unit) => ({
        path: typeof unit.path === "string" ? unit.path : "?",
        messages: (Array.isArray(unit.messages) ? (unit.messages as Record<string, unknown>[]) : []).map(messageLine),
      })),
    messageUnits: units
      .filter((unit) => unit.status !== "fail" && Array.isArray(unit.messages) && unit.messages.length > 0)
      .map((unit) => ({
        path: typeof unit.path === "string" ? unit.path : "?",
        state: unitState(unit),
        messages: (unit.messages as Record<string, unknown>[]).map(messageLine),
      })),
  };
}

/** What became of a unit that did not fail, as the answer names it. */
function unitState(unit: Record<string, unknown>): string {
  if (unit.status === "up-to-date") {
    return "up to date";
  }
  if (unit.status === "ok") {
    return unit.source === "compiled" ? "compiled" : "fetched";
  }
  return typeof unit.status === "string" ? unit.status : "?";
}

/**
 * The answer of a build that ran (exit 0 or 1): the counts, the notes, the
 * messages of each failed unit, and those of the other units, bounded. The lines are the ones of the `build`
 * tool of `oxabl mcp`.
 */
export function formatBuild(root: string, exit: number, report: BuildReportView, named: number): { text: string; truncated: boolean } {
  const skipped = report.skipped > 0 ? `, ${report.skipped} skipped (they cannot compile where they are)` : "";
  const lines = [
    `Build of ${root} ${exit === 0 ? "succeeded" : "failed"}: ${report.compiled} compiled, ${report.fetched} fetched from a cache, ` +
      `${report.upToDate} up to date, ${report.failed} failed${skipped}.`,
  ];
  let limited = false;
  if (named > 0) {
    lines.push(`${named} named file${named === 1 ? "" : "s"} treated as changed, with the units that reach ${named === 1 ? "it" : "them"}.`);
  }
  for (const note of report.notes.slice(0, MAX_NOTES)) {
    lines.push(`note: ${note}`);
  }
  if (report.notes.length > MAX_NOTES) {
    limited = true;
    lines.push(`note: ${report.notes.length - MAX_NOTES} more notes not shown`);
  }
  for (const unit of report.failedUnits.slice(0, MAX_FAILED_UNITS)) {
    lines.push(`failed: ${unit.path}`);
    lines.push(...unit.messages.slice(0, MAX_UNIT_MESSAGES).map((message) => `  ${message}`));
    if (unit.messages.length > MAX_UNIT_MESSAGES) {
      limited = true;
      lines.push(`  ${unit.messages.length - MAX_UNIT_MESSAGES} more messages not shown`);
    }
  }
  if (report.failedUnits.length > MAX_FAILED_UNITS) {
    limited = true;
    lines.push(`${report.failedUnits.length - MAX_FAILED_UNITS} more failed units not shown`);
  }
  for (const unit of report.messageUnits.slice(0, MAX_FAILED_UNITS)) {
    lines.push(`messages: ${unit.path} (${unit.state})`);
    lines.push(...unit.messages.slice(0, MAX_UNIT_MESSAGES).map((message) => `  ${message}`));
    if (unit.messages.length > MAX_UNIT_MESSAGES) {
      limited = true;
      lines.push(`  ${unit.messages.length - MAX_UNIT_MESSAGES} more messages not shown`);
    }
  }
  if (report.messageUnits.length > MAX_FAILED_UNITS) {
    limited = true;
    lines.push(`${report.messageUnits.length - MAX_FAILED_UNITS} more units with messages not shown`);
  }
  return bound(lines.join("\n"), "Fix the first failed units and build again.", limited);
}

/** What a build that did not run says: a lock held by another build is "a build is running", the rest is the reason. */
export function buildNotRun(exit: number, reason: string | undefined): string {
  const why = reason && reason !== "" ? reason : `oxabl build exited with code ${exit} and no message`;
  if (exit === 3 && why.includes("another oxabl build")) {
    return `a build of this project is running, so this call did not build: ${why}\nAsk again when it has ended.`;
  }
  if (exit === 130) {
    return `the build was stopped by another build or a signal: ${why}`;
  }
  return `the call did not build: ${why}`;
}

/** The answer of a call that finds a build of the root that another call of the tool started. */
export const BUSY = "a build of this project is running, started by another oxabl_build call, so this call did not build.\nAsk again when it has ended.";
