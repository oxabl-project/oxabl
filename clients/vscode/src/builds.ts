// The build loop: `oxabl build` for each root that has one, at open, on save
// and on changes on disk. The scheduling is in `scheduler.ts`, the event
// bookkeeping and the status text in `progress.ts`; this module holds the
// processes, the watchers and the UI.

import * as cp from "node:child_process";
import * as crypto from "node:crypto";
import * as fs from "node:fs";
import * as path from "node:path";
import * as readline from "node:readline";
import * as vscode from "vscode";

import { buildArgs, type RootEntry, type ToolSetup } from "./buildToolModel";
import { readRootConfig, type RootConfig } from "./cli";
import {
  BuildProgress,
  MessageStore,
  messagePath,
  finishedText,
  renderStatus,
  shouldWarnUnkeyed,
  unkeyedFromReport,
  unkeyedText,
  type BuildMessage,
  type RootStatus,
} from "./progress";
import { Memory, Once } from "./once";
import { isBuildInput, isConfigFile, isIgnored, ownerRoot } from "./roots";
import { Scheduler, type Claim } from "./scheduler";

const KILL_AFTER_MS = 5_000;
const OK_VISIBLE_MS = 3_000;
const STATUS_THROTTLE_MS = 100;
// VS Code hands file events to an extension in batches about half a second
// apart. A burst of writes on disk (an agent, a checkout) would otherwise
// outlast a debounce of that length between two batches.
const WATCHER_SLACK_MS = 600;
// A run waits this long for the build of its root, then starts anyway.
const RUN_WAIT_MS = 60_000;

/** The hash of the bytes of `file`, `undefined` when it cannot be read. */
async function contentDigest(file: string): Promise<string | undefined> {
  const bytes = await fs.promises.readFile(file).catch(() => undefined);
  return bytes && crypto.createHash("sha256").update(bytes).digest("hex");
}

/** What the controller needs from the extension. */
export interface BuildDeps {
  log: vscode.LogOutputChannel;
  /** The binary to build with, checked and up to date; `undefined` when there is none or it is too old. */
  prepare(): Promise<string | undefined>;
  /** The binary to read the configuration with, without the checks of `prepare`. */
  binary(): string | undefined;
  /** A directory of the extension's own, for the build reports. */
  storageDir: string;
  /** What the workspace remembers between two windows. */
  memory: Memory;
  /** How long a run waits for the build of its root; a test sets it short. */
  runWaitMs?: number;
}

interface SeenFile {
  /** The modification time and the size. */
  stamp: string;
  /** The hash of the content, when the last event was a save. */
  digest: string | undefined;
}

/** How an `oxabl build` process ended, when it ran. */
type Launched =
  | { kind: "no-binary" }
  | { kind: "cancelled" }
  | { kind: "ran"; exit: number; progress: BuildProgress; elapsedMs: number; reason: string | undefined; report: string | undefined };

/** What a tool call gets back from a build. */
export type ToolBuild =
  | { kind: "no-root" }
  | { kind: "busy" }
  | { kind: "cancelled" }
  | { kind: "no-binary" }
  | { kind: "refused"; reason: string }
  | { kind: "ran"; exit: number; reason: string | undefined; report: string | undefined; cancelled: boolean };

class Root {
  config: RootConfig | undefined;
  status: RootStatus = { phase: "idle", last: "none" };
  readonly messages = new MessageStore();
  readonly scheduler: Scheduler;
  child: cp.ChildProcess | undefined;
  /** Set when the extension asked the running build to stop. */
  cancelRequested = false;
  /** Units without a compile key in the last report. */
  unkeyed = 0;
  /**
   * A tool call that builds this root: `waiting` for the build of the loop to end, or
   * `running`. At most one at a time. A file change does not stop a running one.
   */
  tool: "waiting" | "running" | undefined;
  /** The claim of the waiting tool call, so that a cancel can give it up. */
  toolClaim: Claim | undefined;
  /** The waiting tool call was cancelled: it must not build when its turn comes. */
  toolAborted = false;
  constructor(
    readonly dir: string,
    hooks: ConstructorParameters<typeof Scheduler>[0],
  ) {
    this.scheduler = new Scheduler(hooks);
  }
}

export class BuildController implements vscode.Disposable {
  private readonly roots = new Map<string, Root>();
  private readonly output = vscode.window.createOutputChannel("oxabl build");
  private readonly diagnostics = vscode.languages.createDiagnosticCollection("oxabl build");
  private readonly item = vscode.window.createStatusBarItem("oxabl.build", vscode.StatusBarAlignment.Left, 0);
  // VS Code restarts an icon's animation each time an item's text changes, so
  // the spinner has an item of its own whose text never changes.
  private readonly spinner = vscode.window.createStatusBarItem("oxabl.build.spinner", vscode.StatusBarAlignment.Left, 0.001);
  private readonly subscriptions: vscode.Disposable[] = [];
  private readonly shownErrors = new Set<string>();
  /** The file events that are being read: a save is not in the scheduler until its event is done. */
  private readonly events = new Set<Promise<void>>();
  private readonly unkeyedNotices: Once;
  private readonly finishedNotices: Once;
  private started = false;
  private discovering: Promise<void> = Promise.resolve();
  /** Each input file at its last event. */
  private readonly seen = new Map<string, SeenFile>();
  private firstReported = false;
  private statusTimer: NodeJS.Timeout | undefined;

  constructor(private readonly deps: BuildDeps) {
    this.unkeyedNotices = new Once(deps.memory, "unkeyed");
    this.finishedNotices = new Once(deps.memory, "finished");
    this.item.name = "oxabl build";
    this.spinner.name = "oxabl build progress";
    this.spinner.text = "$(sync~spin)";
    this.spinner.tooltip = "oxabl build is running";
  }

  private enabled(): boolean {
    return vscode.workspace.getConfiguration("oxabl.build").get<boolean>("enable", true);
  }

  private extraArgs(): string[] {
    return vscode.workspace.getConfiguration("oxabl.build").get<string[]>("args", []);
  }

  /** Begin watching and build every root once. A second call does nothing. */
  async start(): Promise<void> {
    if (this.started) {
      return;
    }
    this.started = true;
    for (const glob of ["**/*.{p,w,cls,i,v,df}", "**/oxabl.toml", "**/.oxabl/cache.toml"]) {
      const w = vscode.workspace.createFileSystemWatcher(glob);
      this.subscriptions.push(
        w,
        w.onDidCreate((uri) => this.track(this.onFile(uri, "disk"))),
        w.onDidChange((uri) => this.track(this.onFile(uri, "disk"))),
        w.onDidDelete((uri) => this.track(this.onFile(uri, "disk", true))),
      );
    }
    this.subscriptions.push(
      vscode.workspace.onDidSaveTextDocument((doc) => {
        if (doc.uri.scheme === "file") {
          this.track(this.onFile(doc.uri, "save"));
        }
      }),
    );
    await this.discover();
    for (const root of this.roots.values()) {
      root.scheduler.requestNow();
    }
  }

  private track(work: Promise<void>): void {
    this.events.add(work);
    void work.finally(() => this.events.delete(work));
  }

  /**
   * Wait until the build loop of the root `dir` has no build running or wanted, so that a
   * run sees the r-code of the files on disk. Gives up after a minute (a build that keeps
   * being stopped by another process). `false` when the person cancelled the wait.
   */
  async settled(dir: string): Promise<boolean> {
    const root = this.roots.get(dir);
    if (!root || !this.enabled()) {
      return true;
    }
    await Promise.all([...this.events]);
    if (root.scheduler.isIdle()) {
      return true;
    }
    const waitMs = this.deps.runWaitMs ?? RUN_WAIT_MS;
    return vscode.window.withProgress(
      { location: vscode.ProgressLocation.Notification, title: "oxabl: waiting for the build before the run", cancellable: true },
      async (_progress, token) => {
        let timer: NodeJS.Timeout | undefined;
        let listener: vscode.Disposable | undefined;
        const outcome = await Promise.race([
          root.scheduler.whenIdle().then(() => "ready"),
          new Promise<string>((resolve) => (timer = setTimeout(() => resolve("timeout"), waitMs))),
          new Promise<string>((resolve) => (listener = token.onCancellationRequested(() => resolve("cancelled")))),
        ]);
        clearTimeout(timer);
        listener?.dispose();
        if (outcome === "timeout") {
          const text = `the build of ${dir} did not end in ${waitMs / 1000} s; the run starts with the r-code that is there, which may be old.`;
          this.deps.log.warn(`run: ${text}`);
          void vscode.window.showWarningMessage(`oxabl: ${text}`);
        }
        return outcome !== "cancelled";
      },
    );
  }

  /** Stop watching and stop every build; keeps the diagnostics. */
  stop(): void {
    if (!this.started) {
      return;
    }
    this.started = false;
    this.subscriptions.splice(0).forEach((d) => d.dispose());
    for (const root of this.roots.values()) {
      root.scheduler.cancelAll();
      this.interruptTool(root);
      root.status = { phase: "idle", last: "none" };
    }
    this.roots.clear();
    this.refreshStatus();
  }

  /** The binary or the configuration may have changed: read the roots again and build them. */
  async reconfigure(): Promise<void> {
    if (!this.started) {
      return;
    }
    await this.discover();
    for (const root of this.roots.values()) {
      root.scheduler.requestNow();
    }
  }

  /** The command `oxabl: Build`: build every root now, also when `oxabl.build.enable` is off. */
  async buildNow(): Promise<void> {
    await this.discover();
    if (this.roots.size === 0) {
      void vscode.window.showInformationMessage(
        "oxabl: no project to build. A build needs an oxabl.toml with [build.workers].command and [build].output or [build].rcode = \"beside-source\".",
      );
      return;
    }
    for (const root of this.roots.values()) {
      root.scheduler.requestNow();
    }
  }

  /** The command `oxabl: Cancel Build`: it stops a build that a tool started too. */
  cancelBuilds(): void {
    for (const root of this.roots.values()) {
      root.scheduler.cancelAll();
      this.interruptTool(root);
    }
  }

  /**
   * Stop the tool call of `root`, as the editor's cancel stops a build: a running
   * build gets `SIGINT`, and a call that still waits for its turn is given up, so that
   * it does not start a build after the cancel, the stop or the removal of the root.
   */
  private interruptTool(root: Root): void {
    if (root.tool === "running") {
      this.interrupt(root);
    } else if (root.tool === "waiting") {
      root.toolAborted = true;
      root.toolClaim?.abandon();
    }
  }

  showLog(): void {
    this.output.show(true);
  }

  /** The build roots of the window, read now, each with the directory that its links lead to. */
  async toolRoots(): Promise<RootEntry[]> {
    await this.discover();
    return Promise.all(
      [...this.roots.keys()].map(async (dir) => ({ dir, real: await fs.promises.realpath(dir).catch(() => dir) })),
    );
  }

  /**
   * The build setup of the root `dir`, read now with the settings that the build uses
   * (`oxabl.build.args`), so a question to the person names what will run.
   */
  async toolSetup(dir: string): Promise<ToolSetup | { error: string }> {
    const binary = this.deps.binary();
    if (!binary) {
      return { error: "the oxabl CLI is missing; install it with `oxabl: Install or Update the CLI`" };
    }
    const { config, error } = await readRootConfig(binary, dir, this.extraArgs());
    return config ? { command: config.command, env: config.env, output: config.output } : { error: error ?? `${dir} has no build setup any more` };
  }

  /**
   * Build the root `dir` for a tool call, treating `files` as changed. It takes the
   * root as the loop does: when the loop has a build running, the call waits for it
   * (the build is up to date work, so the call then finds little to do), and the
   * loop starts no build of the root while the call runs. A second call of the tool
   * for the root is told that a build runs. `token` stops the build as the editor's
   * cancel does. `recheck` runs once the root is granted, right before the build
   * starts, and a text it returns refuses the build (`refused`).
   */
  async runTool(dir: string, files: string[], token: vscode.CancellationToken, recheck?: () => Promise<string | undefined>): Promise<ToolBuild> {
    const root = this.roots.get(dir);
    if (!root) {
      return { kind: "no-root" };
    }
    if (root.tool) {
      return { kind: "busy" };
    }
    root.tool = "waiting";
    root.toolAborted = token.isCancellationRequested;
    const claim = root.scheduler.claim();
    root.toolClaim = claim;
    const cancelled = token.onCancellationRequested(() => this.interruptTool(root));
    try {
      const release = await claim.granted;
      if (!release) {
        return { kind: "cancelled" };
      }
      try {
        // The root may have been granted at once, or between the cancel and now.
        if (root.toolAborted) {
          return { kind: "cancelled" };
        }
        // The setup that the person was asked about may have changed during the wait.
        const reason = recheck ? await recheck() : undefined;
        if (reason !== undefined) {
          return { kind: "refused", reason };
        }
        return root.toolAborted ? { kind: "cancelled" } : await this.buildForTool(root, files, token);
      } finally {
        release();
      }
    } finally {
      root.tool = undefined;
      root.toolClaim = undefined;
      cancelled.dispose();
    }
  }

  private async buildForTool(root: Root, files: string[], token: vscode.CancellationToken): Promise<ToolBuild> {
    root.tool = "running";
    root.cancelRequested = token.isCancellationRequested;
    const launched = await this.launch(root, files);
    if (launched.kind !== "ran") {
      root.status = { phase: "idle", last: "none" };
      this.refreshStatus();
      return launched.kind === "cancelled" ? { kind: "cancelled" } : { kind: "no-binary" };
    }
    const stopped = root.cancelRequested;
    this.finish(root, launched.progress, launched.exit, launched.elapsedMs, launched.reason, true);
    const report = launched.report && (launched.exit === 0 || launched.exit === 1) ? await this.readText(path.resolve(root.dir, launched.report)) : undefined;
    return { kind: "ran", exit: launched.exit, reason: launched.reason, report, cancelled: stopped && launched.exit === 130 };
  }

  private async readText(file: string): Promise<string | undefined> {
    try {
      return await fs.promises.readFile(file, "utf8");
    } catch (err) {
      this.deps.log.warn(`build: cannot read the report ${file}: ${err instanceof Error ? err.message : String(err)}`);
      return undefined;
    }
  }

  /** Candidate roots: the workspace folders and every other folder with an `oxabl.toml`. */
  private async candidates(): Promise<string[]> {
    const dirs = new Set<string>();
    for (const uri of await vscode.workspace.findFiles("**/oxabl.toml", "**/{node_modules,.git}/**")) {
      dirs.add(path.dirname(uri.fsPath));
    }
    return [...dirs];
  }

  /** Read the configuration of every candidate; keep the roots that build. One run at a time. */
  private discover(): Promise<void> {
    this.discovering = this.discovering.then(() => this.readRoots());
    return this.discovering;
  }

  private async readRoots(): Promise<void> {
    const binary = this.deps.binary();
    const dirs = binary ? await this.candidates() : [];
    const found = await Promise.all(
      dirs.map(async (dir) => [dir, binary ? await readRootConfig(binary, dir, this.extraArgs()) : {}] as const),
    );
    for (const [dir, { config, error }] of found) {
      const existing = this.roots.get(dir);
      if (config && existing) {
        existing.config = config;
      } else if (config) {
        const root: Root = new Root(dir, {
          start: () => void this.run(root),
          cancel: () => this.cancel(root),
          debounceMs: () => vscode.workspace.getConfiguration("oxabl.build").get<number>("debounce", 500),
        });
        root.config = config;
        this.roots.set(dir, root);
        this.deps.log.info(`build root ${dir}`);
      } else if (existing) {
        existing.scheduler.cancelAll();
        this.interruptTool(existing);
        this.roots.delete(dir);
        this.deps.log.info(`${dir} does not build any more`);
      }
      if (config) {
        continue;
      }
      if (error) {
        this.deps.log.warn(`cannot read the build setup of ${dir}: ${error}; not building it`);
        this.output.appendLine(`${dir}: cannot read the build setup: ${error}`);
        const reason = `cannot read the build setup: ${error}`;
        if (!this.shownErrors.has(reason)) {
          this.shownErrors.add(reason);
          void vscode.window.showErrorMessage(`oxabl build: ${reason}`, "Show Build Log").then((choice) => choice && this.showLog());
        }
      } else if (!existing) {
        this.deps.log.info(`${dir} has an oxabl.toml but no build setup; not building it`);
      }
    }
    for (const dir of [...this.roots.keys()]) {
      if (!dirs.includes(dir)) {
        const gone = this.roots.get(dir)!;
        gone.scheduler.cancelAll();
        this.interruptTool(gone);
        this.roots.delete(dir);
      }
    }
  }

  /**
   * A file changed. A save and the watcher event it causes arrive apart; the
   * second one finds the same modification time and is dropped, so a build never
   * cancels itself. A save that writes the content of the save before it again
   * (the editor writes a file that has no change too) keeps the build that runs
   * or waits for that content.
   */
  private async onFile(uri: vscode.Uri, origin: "save" | "disk", deleted = false): Promise<void> {
    const file = uri.fsPath;
    if (!isBuildInput(file) || !this.enabled()) {
      return;
    }
    const dir = isConfigFile(file) ? undefined : ownerRoot(file, this.roots.keys());
    const root = dir && this.roots.get(dir);
    if (!isConfigFile(file) && (!root || isIgnored(file, root.config?.ignore ?? []))) {
      return;
    }
    const stat = deleted ? undefined : await fs.promises.stat(file).catch(() => undefined);
    let repeated = false;
    if (stat) {
      const stamp = `${stat.mtimeMs}:${stat.size}`;
      const last = this.seen.get(file);
      if (last?.stamp === stamp) {
        this.deps.log.debug(`build: a ${origin} event changes nothing: ${file}`);
        return;
      }
      const now: SeenFile = { stamp, digest: undefined };
      this.seen.set(file, now);
      if (origin === "save") {
        const digest = await contentDigest(file);
        // An event that came during the read may be about other content: it owns the entry.
        if (this.seen.get(file) === now) {
          now.digest = digest;
          repeated = digest !== undefined && digest === last?.digest;
        }
      }
    } else {
      this.seen.delete(file);
    }
    if (!root) {
      void this.discover().then(() => this.roots.get(path.dirname(file))?.scheduler.request());
      return;
    }
    if (!stat) {
      this.applyMessages(root, path.relative(root.dir, file), []);
    }
    if (repeated && !root.scheduler.isIdle()) {
      this.deps.log.debug(`build: a save with the same content keeps the build: ${file}`);
      return;
    }
    root.scheduler.request(origin === "disk" ? WATCHER_SLACK_MS : 0);
  }

  /**
   * The scheduler's cancel: a file changed while a build of the loop runs. A tool
   * build is not stopped by it, because the agent that called it waits for its
   * answer; the build of the loop that the change wants starts when it ends.
   */
  private cancel(root: Root): void {
    if (root.tool === "running") {
      return;
    }
    this.interrupt(root);
  }

  private interrupt(root: Root): void {
    root.cancelRequested = true;
    root.child?.kill("SIGINT");
  }

  /** The loop's build of a root: the scheduler says when. */
  private async run(root: Root): Promise<void> {
    root.cancelRequested = false;
    const launched = await this.launch(root, undefined);
    if (launched.kind === "no-binary") {
      root.status = { phase: "idle", last: { warning: "The oxabl CLI is missing or too old to build" } };
      this.refreshStatus();
      root.scheduler.exited();
    } else if (launched.kind === "cancelled") {
      root.scheduler.exited();
    } else {
      this.finish(root, launched.progress, launched.exit, launched.elapsedMs, launched.reason, false);
      if (launched.report && (launched.exit === 0 || launched.exit === 1)) {
        void this.readReport(root, path.resolve(root.dir, launched.report), launched.progress.units);
      }
    }
  }

  /**
   * One `oxabl build` process of a root, with its status and its diagnostics. The
   * loop passes no `files` and yields to a newer build; a tool call passes the
   * files to treat as changed (maybe none), does not yield, and waits a while for
   * a build outside this window. Resolves when the process has ended.
   */
  private async launch(root: Root, files: string[] | undefined): Promise<Launched> {
    root.status = { phase: "preparing" };
    this.refreshStatus();
    const binary = await this.deps.prepare();
    if (!binary) {
      return { kind: "no-binary" };
    }
    if (root.cancelRequested) {
      return { kind: "cancelled" };
    }

    const extra = this.extraArgs();
    // The report says which units have no compile key. A report the person asks
    // for in `oxabl.build.args` serves as well.
    const asked = extra.indexOf("--report");
    const report: string | undefined = asked >= 0 ? extra[asked + 1] : this.reportPath(root, files !== undefined);
    const own = asked >= 0 ? [] : ["--report", report];
    if (report) {
      const file = path.resolve(root.dir, report);
      await fs.promises.mkdir(path.dirname(file), { recursive: true }).catch(() => undefined);
      await fs.promises.rm(file, { force: true }).catch(() => undefined);
    }
    if (root.cancelRequested) {
      return { kind: "cancelled" };
    }
    const args =
      files === undefined
        ? ["build", "--root", root.dir, "--events", "--yield", "--wait-lock", "3600", ...own, ...extra]
        : buildArgs(root.dir, report ?? "", extra, files);
    this.deps.log.info(`build: ${binary} ${args.join(" ")}`);
    this.output.appendLine(`$ oxabl ${args.join(" ")}`);
    return new Promise<Launched>((resolve) => this.spawnBuild(root, binary, args, report, resolve));
  }

  private spawnBuild(root: Root, binary: string, args: string[], report: string | undefined, resolve: (launched: Launched) => void): void {
    const progress = new BuildProgress();
    const started = Date.now();
    let firstError: string | undefined;
    let spawnError: string | undefined;
    const child = cp.spawn(binary, args, { cwd: root.dir });
    root.child = child;
    root.status = { phase: "preparing" };

    readline.createInterface({ input: child.stdout }).on("line", (line) => {
      let event: unknown;
      try {
        event = JSON.parse(line);
      } catch {
        this.deps.log.warn(`build: not an event: ${line.slice(0, 200)}`);
        return;
      }
      for (const effect of progress.apply(event)) {
        if (effect.kind === "messages") {
          this.applyMessages(root, effect.unit, effect.messages);
        } else {
          const keep = new Set(effect.units);
          root.messages
            .units()
            .filter((unit) => !keep.has(unit))
            .forEach((unit) => this.applyMessages(root, unit, []));
        }
      }
      if (progress.total !== undefined) {
        root.status = { phase: "building", progress, unkeyed: root.unkeyed };
      }
      this.refreshStatus();
    });
    child.stderr.on("data", (chunk: Buffer) => {
      const text = chunk.toString("utf8");
      this.output.append(text);
      firstError ??= text.split("\n").find((l) => l.trim())?.trim();
    });
    child.on("error", (err) => {
      spawnError = err.message;
    });
    child.on("close", (code) => {
      root.child = undefined;
      const exit = code ?? progress.summary?.exit ?? -1;
      this.deps.log.info(`build: ${root.dir} exited ${exit}${root.cancelRequested ? " (cancelled)" : ""}`);
      resolve({ kind: "ran", exit, progress, elapsedMs: Date.now() - started, reason: spawnError ?? firstError, report });
    });
  }

  private reportPath(root: Root, tool: boolean): string {
    const id = crypto.createHash("sha256").update(root.dir).digest("hex").slice(0, 16);
    return path.join(this.deps.storageDir, "reports", `${id}${tool ? "-tool" : ""}.json`);
  }

  /** Warn once per workspace for each reason that units have no compile key: the project's setup is not complete. */
  private async readReport(root: Root, file: string, units: number): Promise<void> {
    let text: string;
    try {
      text = await fs.promises.readFile(file, "utf8");
    } catch (err) {
      this.deps.log.warn(`build: cannot read the report ${file}: ${err instanceof Error ? err.message : String(err)}`);
      return;
    }
    const unkeyed = unkeyedFromReport(text);
    root.unkeyed = unkeyed?.count ?? 0;
    if (!unkeyed) {
      return;
    }
    this.deps.log.warn(`build: ${unkeyed.count} units have no compile key; most often: ${unkeyed.reason}`);
    if (!shouldWarnUnkeyed(unkeyed, units) || this.unkeyedNotices.shown(root.dir, unkeyed.reason)) {
      return;
    }
    await this.unkeyedNotices.mark(root.dir, unkeyed.reason);
    const choice = await vscode.window.showWarningMessage(unkeyedText(unkeyed), "Show Build Log");
    if (choice) {
      this.showLog();
    }
  }

  /**
   * The build ended: show how. A tool build (`tool`) tells the person nothing in a
   * notification, since its caller reports to the agent, and leaves the scheduler to
   * the caller, which holds the root until it has the answer.
   */
  private finish(root: Root, progress: BuildProgress, exit: number, elapsedMs: number, reason: string | undefined, tool: boolean): void {
    const done = () => {
      if (!tool) {
        root.scheduler.exited();
      }
    };
    if (exit === 130) {
      if (root.cancelRequested || tool) {
        root.status = { phase: "idle", last: "none" };
        done();
      } else {
        root.status = { phase: "elsewhere" };
        root.scheduler.preempted();
      }
    } else if (exit === 0) {
      root.status = { phase: "idle", last: "ok" };
      setTimeout(() => {
        if (root.status.phase === "idle" && root.status.last === "ok") {
          root.status = { phase: "idle", last: "none" };
          this.refreshStatus();
        }
      }, OK_VISIBLE_MS);
      if (!tool) {
        this.reportFirst(root, progress, exit, elapsedMs);
      }
      done();
    } else if (exit === 1) {
      root.status = { phase: "idle", last: { failed: progress.summary?.failed ?? progress.failedNow } };
      if (!tool) {
        this.reportFirst(root, progress, exit, elapsedMs);
      }
      done();
    } else {
      root.status = { phase: "idle", last: { warning: reason ?? `oxabl build exited with code ${exit}` } };
      if (exit === 2 && reason && !tool && !this.shownErrors.has(reason)) {
        this.shownErrors.add(reason);
        void vscode.window
          .showErrorMessage(`oxabl build: ${reason}`, "Show Build Log")
          .then((choice) => choice && this.showLog());
      }
      done();
    }
    this.refreshStatus();
  }

  /**
   * The notification of the first build that ends in this window. Later builds
   * show the status bar only. A success is told once per workspace; a failure
   * is told in every window.
   */
  private reportFirst(root: Root, progress: BuildProgress, exit: number, elapsedMs: number): void {
    if (this.firstReported) {
      return;
    }
    this.firstReported = true;
    if (exit === 0) {
      if (!this.finishedNotices.shown(root.dir, "")) {
        void this.finishedNotices.mark(root.dir, "");
        void vscode.window.showInformationMessage(finishedText(progress, elapsedMs));
      }
    } else {
      const n = progress.summary?.failed ?? progress.failedNow;
      void vscode.window
        .showErrorMessage(`oxabl build failed: ${n} ${n === 1 ? "unit" : "units"} failed`, "Show Problems")
        .then((choice) => choice && vscode.commands.executeCommand("workbench.actions.view.problems"));
    }
  }

  /** Replace the messages of one unit and refresh the diagnostics of the files it touched. */
  private applyMessages(root: Root, unit: string, messages: BuildMessage[]): void {
    for (const file of root.messages.set(unit, messages)) {
      const where = messagePath(root.dir, file);
      if (where === undefined) {
        continue;
      }
      const uri = vscode.Uri.file(where);
      this.diagnostics.set(
        uri,
        root.messages.forFile(file).map((m) => {
          const line = Math.max(m.row, 1) - 1;
          const col = Math.max(m.column, 1) - 1;
          const d = new vscode.Diagnostic(
            new vscode.Range(line, col, line, col),
            m.text,
            m.type === "warning" ? vscode.DiagnosticSeverity.Warning : vscode.DiagnosticSeverity.Error,
          );
          d.source = "oxabl build";
          if (m.number) {
            d.code = m.number;
          }
          return d;
        }),
      );
    }
  }

  private refreshStatus(): void {
    if (this.statusTimer) {
      return;
    }
    this.statusTimer = setTimeout(() => {
      this.statusTimer = undefined;
      const view = renderStatus([...this.roots.values()].map((r) => r.status));
      if (!view) {
        this.item.hide();
        this.spinner.hide();
        return;
      }
      if (view.busy) {
        this.spinner.show();
      } else {
        this.spinner.hide();
      }
      this.item.text = view.text;
      this.item.tooltip = view.tooltip;
      this.item.command =
        view.action === "problems"
          ? "workbench.actions.view.problems"
          : view.action === "log"
            ? "oxabl.showBuildLog"
            : undefined;
      this.item.show();
    }, STATUS_THROTTLE_MS);
  }

  /** Stop every build: `SIGINT`, then `SIGKILL` after 5 s. Resolves when the processes are gone. */
  async dispose(): Promise<void> {
    this.subscriptions.splice(0).forEach((d) => d.dispose());
    clearTimeout(this.statusTimer);
    const running = [...this.roots.values()].flatMap((r) => (r.child ? [r.child] : []));
    for (const root of this.roots.values()) {
      root.scheduler.cancelAll();
      this.interruptTool(root);
    }
    await Promise.all(
      running.map(
        (child) =>
          new Promise<void>((resolve) => {
            if (child.exitCode !== null || child.signalCode !== null) {
              resolve();
              return;
            }
            const timer = setTimeout(() => child.kill("SIGKILL"), KILL_AFTER_MS);
            child.once("close", () => {
              clearTimeout(timer);
              resolve();
            });
          }),
      ),
    );
    this.item.dispose();
    this.spinner.dispose();
    this.diagnostics.dispose();
    this.output.dispose();
  }
}
