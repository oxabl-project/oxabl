// What the extension shows of a running build: counts for the status bar, the
// compiler messages per unit, and the text of the status bar and of the
// notifications. The input is the event stream of `oxabl build --events`
// (docs/build-output.md).
//
// Like `server.ts`, this module is free of any `vscode` import.

import * as path from "node:path";

export interface BuildMessage {
  type: "error" | "warning";
  file: string;
  row: number;
  column: number;
  number: number;
  text: string;
}

/** What one event changes outside the counts. */
export type Effect =
  | { kind: "messages"; unit: string; messages: BuildMessage[] }
  /** The build ended with every unit in place: no unit outside `units` has messages now. */
  | { kind: "only"; units: string[] };

/** Counts of one build, from its events. A unit counts once, even when the retry pass compiles it again. */
export class BuildProgress {
  /** `rebuild` of `build-started`; undefined before it. */
  total: number | undefined;
  /** Units of the workspace, from `build-started`. */
  units = 0;
  readonly fetched = new Map<string, "local" | "remote">();
  private readonly finished = new Map<string, "ok" | "fail">();
  private readonly pending = new Map<string, BuildMessage[]>();
  /** `build-started` says that the stream names every unit with messages, up-to-date units included. */
  private keptMessages = false;
  /** The units that this build gave messages. */
  private readonly withMessages = new Set<string>();
  /** The `summary` event, once it has come. */
  summary: { compiled: number; failed: number; fetched: number; exit: number } | undefined;

  /** Apply one event line (already parsed). Unknown events and shapes are ignored. */
  apply(event: unknown): Effect[] {
    const e = event as Record<string, unknown> | null;
    if (!e || typeof e !== "object") {
      return [];
    }
    const unit = typeof e.path === "string" ? e.path : undefined;
    switch (e.event) {
      case "build-started":
        this.total = typeof e.rebuild === "number" ? e.rebuild : 0;
        this.units = typeof e.units === "number" ? e.units : 0;
        this.keptMessages = e.kept_messages === true;
        return [];
      case "unit-started":
        if (unit) {
          this.pending.set(unit, []);
        }
        return [];
      case "message":
        if (unit) {
          const list = this.pending.get(unit) ?? [];
          list.push({
            type: e.type === "warning" ? "warning" : "error",
            file: typeof e.file === "string" && e.file !== "" ? e.file : unit,
            row: typeof e.row === "number" ? e.row : 0,
            column: typeof e.column === "number" ? e.column : 0,
            number: typeof e.number === "number" ? e.number : 0,
            text: typeof e.text === "string" ? e.text : "",
          });
          this.pending.set(unit, list);
        }
        return [];
      case "unit-finished":
        if (unit) {
          this.finished.set(unit, e.status === "ok" ? "ok" : "fail");
          return [this.take(unit)];
        }
        return [];
      case "unit-fetched":
        // The messages of the compile that made the set come before it; an
        // older oxabl sends none, which clears the unit.
        if (unit) {
          this.fetched.set(unit, e.cache === "remote" ? "remote" : "local");
          return [this.take(unit)];
        }
        return [];
      case "unit-up-to-date":
        return unit ? [this.take(unit)] : [];
      case "summary":
        this.summary = {
          compiled: num(e.compiled),
          failed: num(e.failed),
          fetched: num(e.fetched),
          exit: num(e.exit),
        };
        // Only a build that put every unit in place names every unit with
        // messages: after a failure or a cancel, a unit that did not run
        // keeps what an earlier build said.
        return this.keptMessages && this.summary.exit === 0 ? [{ kind: "only", units: [...this.withMessages] }] : [];
      default:
        return [];
    }
  }

  /** The messages that came for `unit` since its last effect, as one effect. */
  private take(unit: string): Effect {
    const messages = this.pending.get(unit) ?? [];
    this.pending.delete(unit);
    if (messages.length > 0) {
      this.withMessages.add(unit);
    } else {
      this.withMessages.delete(unit);
    }
    return { kind: "messages", unit, messages };
  }

  get done(): number {
    return this.fetched.size + this.finished.size;
  }

  get failedNow(): number {
    return [...this.finished.values()].filter((s) => s === "fail").length;
  }

  /** Units that needed no work: built before in this workspace and unchanged. */
  get upToDate(): number {
    return this.total === undefined ? 0 : Math.max(0, this.units - this.total);
  }

  /**
   * Percent of the workspace that needs no compile: up to date or from a cache;
   * undefined before `build-started`. Rounded down, so 100% means nothing compiles.
   */
  get cachedPercent(): number | undefined {
    if (this.total === undefined || this.units === 0) {
      return undefined;
    }
    return Math.floor((100 * Math.min(this.units, this.upToDate + this.fetched.size)) / this.units);
  }

  /**
   * Whether this build is the project's first: every unit is in the rebuild
   * set, none up to date, in a project large enough to take minutes.
   */
  get firstBuild(): boolean {
    return this.total !== undefined && this.total >= FIRST_BUILD_MIN_UNITS && this.upToDate === 0;
  }

  fetchedFrom(cache: "local" | "remote"): number {
    return [...this.fetched.values()].filter((c) => c === cache).length;
  }
}

/** Below this many units, a build that rebuilds everything is quick and needs no warning. */
const FIRST_BUILD_MIN_UNITS = 500;

const num = (v: unknown): number => (typeof v === "number" ? v : 0);

/**
 * The host path that a message's file names, or undefined when it names none.
 * A name under the root is relative to it. An absolute name (an include of the
 * worker's installation) stays as it is, and is never joined under the root. A
 * name in canonical form that no build resolved (`$DLC/...`, `$LIB:...`) is no
 * file here.
 */
export function messagePath(rootDir: string, file: string): string | undefined {
  if (file.startsWith("$")) {
    return undefined;
  }
  return path.isAbsolute(file) ? file : path.join(rootDir, file);
}

const sameMessage = (a: BuildMessage, b: BuildMessage): boolean =>
  a.type === b.type && a.file === b.file && a.row === b.row && a.column === b.column && a.number === b.number && a.text === b.text;

const sameMessages = (a: BuildMessage[], b: BuildMessage[]): boolean => a.length === b.length && a.every((m, i) => sameMessage(m, b[i]));

/**
 * Compiler messages per unit, and the files they are about. A message can be
 * about an include file. A second index by file makes `forFile` cost the
 * messages of that file, not of the workspace.
 */
export class MessageStore {
  private readonly byUnit = new Map<string, BuildMessage[]>();
  private readonly byFile = new Map<string, Map<string, BuildMessage[]>>();

  /** Replace the messages of `unit`; the files whose set changed, none when the set is equal. */
  set(unit: string, messages: BuildMessage[]): string[] {
    const old = this.byUnit.get(unit) ?? [];
    if (sameMessages(old, messages)) {
      return [];
    }
    const files = new Set(old.map((m) => m.file));
    messages.forEach((m) => files.add(m.file));
    for (const file of files) {
      const mine = messages.filter((m) => m.file === file);
      const units = this.byFile.get(file) ?? new Map<string, BuildMessage[]>();
      if (mine.length === 0) {
        units.delete(unit);
      } else {
        units.set(unit, mine);
      }
      if (units.size === 0) {
        this.byFile.delete(file);
      } else {
        this.byFile.set(file, units);
      }
    }
    if (messages.length === 0) {
      this.byUnit.delete(unit);
    } else {
      this.byUnit.set(unit, messages);
    }
    return [...files];
  }

  clear(unit: string): string[] {
    return this.set(unit, []);
  }

  /** The units that have messages. */
  units(): string[] {
    return [...this.byUnit.keys()];
  }

  forFile(file: string): BuildMessage[] {
    return [...(this.byFile.get(file)?.values() ?? [])].flat();
  }
}

/** Where a root's build stands, for the status bar. */
export type RootStatus =
  | { phase: "preparing" }
  | { phase: "building"; progress: BuildProgress; unkeyed?: number }
  | { phase: "elsewhere" }
  | { phase: "idle"; last: "none" | "ok" | { failed: number } | { warning: string } };

export interface StatusView {
  /** The text, without the spinner: `busy` asks for it, in an item of its own. */
  text: string;
  busy: boolean;
  tooltip: string;
  /** `problems` opens the Problems view, `log` the build log, `none` nothing. */
  action: "problems" | "log" | "none";
}

/** A count with thousands separators. */
export function count(n: number): string {
  return n.toLocaleString("en-US");
}

/**
 * What `build-started` fixes: the units this build rebuilds and the workspace,
 * most of which is usually up to date. Nothing in it changes while units
 * finish, since VS Code redraws an open hover at every change; the status bar
 * text counts them.
 */
function buildingTooltip(p: BuildProgress, unkeyed: number | undefined): string {
  const lines = [`This build: ${count(p.total ?? 0)} units to rebuild`];
  if (p.units > 0) {
    lines.push(`Workspace: ${count(p.units)} units, ${count(p.upToDate)} up to date before this build`);
  }
  if (p.firstBuild) {
    lines.push(
      "First build of this project: every unit is new to oxabl and compiles once, unless a cache holds it. " +
        "This can take 10 minutes or more on a large project. Later builds compile only what changed.",
    );
  }
  if (unkeyed) {
    lines.push(unkeyedTooltip(unkeyed));
  }
  lines.push("The status bar counts the units as they finish; the build log has each one.");
  return lines.join("\n");
}

export function buildingText(p: BuildProgress): string {
  const base = `oxabl ${count(p.done)}/${count(p.total ?? 0)}`;
  return p.cachedPercent === undefined ? base : `${base} · ${p.cachedPercent}% cached`;
}

/** The status bar item for the state of all roots, or `undefined` to hide it. The first root that builds wins. */
export function renderStatus(roots: RootStatus[]): StatusView | undefined {
  const building = roots.find((r) => r.phase === "building");
  if (building && building.phase === "building") {
    const p = building.progress;
    return {
      text: p.total === undefined ? "oxabl: preparing" : buildingText(p),
      busy: true,
      tooltip: buildingTooltip(p, building.unkeyed),
      action: "log",
    };
  }
  if (roots.some((r) => r.phase === "preparing")) {
    return { text: "oxabl: preparing", busy: true, tooltip: "oxabl build is starting", action: "log" };
  }
  if (roots.some((r) => r.phase === "elsewhere")) {
    return {
      text: "oxabl: build running elsewhere",
      busy: true,
      tooltip: "Another oxabl build took over the workspace; this one starts when it is done",
      action: "log",
    };
  }
  const idle = roots.flatMap((r) => (r.phase === "idle" ? [r.last] : []));
  const warning = idle.find((l): l is { warning: string } => typeof l === "object" && "warning" in l);
  if (warning) {
    return { text: "$(warning) oxabl", busy: false, tooltip: warning.warning, action: "log" };
  }
  const failed = idle.flatMap((l) => (typeof l === "object" && "failed" in l ? [l.failed] : []));
  if (failed.length > 0) {
    const n = failed.reduce((a, b) => a + b, 0);
    return { text: `$(error) oxabl: ${n} failed`, busy: false, tooltip: "Open the Problems view", action: "problems" };
  }
  if (idle.includes("ok")) {
    return { text: "$(check) oxabl", busy: false, tooltip: "The last oxabl build succeeded", action: "none" };
  }
  return undefined;
}

export function formatDuration(ms: number): string {
  const s = Math.max(0, Math.round(ms / 1000));
  if (s < 60) {
    return `${s}s`;
  }
  return `${Math.floor(s / 60)}m ${String(s % 60)}s`;
}

/** The notification for the first build of a window, from its `summary` counts. */
export function finishedText(p: BuildProgress, elapsedMs: number): string {
  const s = p.summary!;
  const total = s.fetched + s.compiled + s.failed;
  if (total === 0) {
    return `oxabl build finished: ${p.units} units up to date in ${formatDuration(elapsedMs)}`;
  }
  const local = p.fetchedFrom("local");
  const remote = p.fetchedFrom("remote");
  const pct = Math.round((100 * s.fetched) / total);
  const compiled = s.compiled + s.failed;
  const units = Math.max(p.units, total);
  return (
    `oxabl build finished in ${formatDuration(elapsedMs)}: ${count(total)} of ${count(units)} units rebuilt, ` +
    `${pct}% from cache (${count(local)} local, ${count(remote)} remote), ${count(compiled)} compiled`
  );
}

/** Units without a compile key, from the report of `oxabl build --report`. */
export interface Unkeyed {
  count: number;
  /** The most common reason, and how many units have it. */
  reason: string;
  reasonCount: number;
}

const NO_KEY_NOTE = /^(.+?): no key from what the compiler read: (.+?); the unit compiles at each build$/;

/**
 * The units of a report that have no compile key, so they compile at every
 * build: a plan reason `unkeyable` or `unverified`, or a note that the compile
 * gave no key. `undefined` when there is none or the report cannot be read.
 */
export function unkeyedFromReport(text: string): Unkeyed | undefined {
  let report: { units?: unknown; notes?: unknown };
  try {
    report = JSON.parse(text) as typeof report;
  } catch {
    return undefined;
  }
  const why = new Map<string, string>();
  for (const u of Array.isArray(report.units) ? report.units : []) {
    const { path, reason } = (u ?? {}) as { path?: unknown; reason?: unknown };
    const m = typeof reason === "string" ? /^(?:unkeyable|unverified): (.+)$/.exec(reason) : null;
    if (typeof path === "string" && m) {
      why.set(path, m[1]);
    }
  }
  for (const note of Array.isArray(report.notes) ? report.notes : []) {
    const m = typeof note === "string" ? NO_KEY_NOTE.exec(note) : null;
    if (m) {
      why.set(m[1], m[2]);
    }
  }
  if (why.size === 0) {
    return undefined;
  }
  const byReason = new Map<string, number>();
  for (const r of why.values()) {
    byReason.set(r, (byReason.get(r) ?? 0) + 1);
  }
  const [reason, reasonCount] = [...byReason].sort((a, b) => b[1] - a[1])[0];
  return { count: why.size, reason, reasonCount };
}

function unkeyedTooltip(n: number): string {
  return `${count(n)} ${n === 1 ? "unit has" : "units have"} no compile key and compile at every build.`;
}

/**
 * Whether units without a key deserve a warning: the reason names a setting
 * that is missing, or a tenth of the workspace or more has no key. A few units
 * with no key (such as encrypted source whose PROPATH has a directory that
 * the build cannot list) only show in the tooltip and the build log.
 */
export function shouldWarnUnkeyed(u: Unkeyed, units: number): boolean {
  return /needs \[/.test(u.reason) || (units > 0 && u.count * 10 >= units);
}

/** The warning for units without a compile key. */
export function unkeyedText(u: Unkeyed): string {
  const units = u.count === 1 ? "1 unit has" : `${count(u.count)} units have`;
  const share = u.reasonCount === u.count ? "" : ` (${count(u.reasonCount)} of them)`;
  const dlc = u.reason.includes("[workspace.sources].dlc")
    ? " Set it in oxabl.toml, or set OXABL_DLC_SOURCES and start VS Code again from a session that has it."
    : "";
  return (
    `oxabl: ${units} no compile key, so ${u.count === 1 ? "it compiles" : "they compile"} at every build and no cache can hold ` +
    `${u.count === 1 ? "it" : "them"}. ${/needs \[/.test(u.reason) ? "The setup of the project is not complete" : "The most common reason"}: ` +
    `${u.reason}${share}.${dlc}`
  );
}
