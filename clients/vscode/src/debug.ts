import * as fs from "node:fs";
import * as path from "node:path";
import * as vscode from "vscode";

import { readLaunch, readPasoe, supportsDebugAdapter, supportsReadPasoe } from "./cli";
import {
  checkConfig,
  DEFAULT_CONFIG,
  attachApprovalKey,
  attachApprovalText,
  attachHost,
  debugApprovalKey,
  debugApprovalText,
  derivedContainerProblem,
  derivedFields,
  effectiveEnv,
  hasHiddenParameterFile,
  isLoopbackHost,
  merge,
  NO_ADAPTER,
  notDebuggable,
  optionsBeforeAgent,
  parameterFileClosure,
  parameterFilesOf,
  pasoeOf,
  parameterFilesShown,
  PLACEHOLDER_PROGRAM,
  programFile,
  targetOf,
  type CommandSource,
  type DebugConfig,
  type PasoeAgent,
  type Target,
  unreadableNote,
  withAgent,
} from "./debugModel";
import { Once, type Memory } from "./once";
import { commandLine, findProjectRoot, hashFiles, runArgs } from "./runModel";

/** What the debugger needs from the extension. */
export interface DebugDeps {
  log: vscode.LogOutputChannel;
  /** The binary that reads the setup of a project and runs the adapter, or `undefined` when there is none. */
  binary(): string | undefined;
  /** What the workspace remembers between two windows. */
  memory: Memory;
  /** As `RunDeps.settled`: the build of the project in `root` has nothing running or wanted. */
  settled(root: string): Promise<boolean>;
}

/** The debug type of the extension, as `contributes.debuggers` names it. */
export const DEBUG_TYPE = "oxabl";

/** The message for an `oxabl` that cannot read a PASOE instance. */
const NO_READ_PASOE = "this oxabl cannot read a PASOE instance (`oxabl debug-adapter --read-pasoe`). Update oxabl.";

const hasConfig = (dir: string): boolean => fs.existsSync(path.join(dir, "oxabl.toml"));

/**
 * The debugger of classic AVM sessions. `oxabl debug-adapter` is the adapter. The extension fills in a
 * launch configuration from `oxabl run --print-command --json` (the command with the PROPATH, the
 * `.pf` files and the worker root of `oxabl.toml`), asks before the first launch of a command, as
 * `oxabl run` does, and starts the adapter with the binary that it already found. A workspace that is
 * not trusted starts no debugger: the command is code from the folder.
 */
export class Debugger implements vscode.DebugConfigurationProvider, vscode.DebugAdapterDescriptorFactory {
  private readonly approvals: Once;
  /** The questions that wait for an answer, by project and key (see `asked`). */
  private readonly asking = new Map<string, Promise<boolean>>();

  constructor(private readonly deps: DebugDeps) {
    this.approvals = new Once(deps.memory, "debug");
  }

  register(): vscode.Disposable[] {
    return [
      vscode.debug.registerDebugConfigurationProvider(DEBUG_TYPE, this),
      vscode.debug.registerDebugAdapterDescriptorFactory(DEBUG_TYPE, this),
    ];
  }

  /** Forget every approved debug command. Resolves with how many there were. */
  forgetApprovals(): Promise<number> {
    return this.approvals.forget();
  }

  /** Command `oxabl.debug`: debug the active ABL file. */
  async debugActiveFile(): Promise<void> {
    const document = vscode.window.activeTextEditor?.document;
    if (!document || document.uri.scheme !== "file" || document.languageId !== "abl") {
      void vscode.window.showInformationMessage("oxabl: open an ABL program to debug it.");
      return;
    }
    const why = notDebuggable(document.uri.fsPath);
    if (why) {
      void vscode.window.showInformationMessage(`oxabl: ${why}`);
      return;
    }
    if (!(await this.trusted())) {
      return;
    }
    if (document.isDirty && !(await document.save())) {
      return;
    }
    const folder = vscode.workspace.getWorkspaceFolder(document.uri);
    await vscode.debug.startDebugging(folder, {
      type: DEBUG_TYPE,
      request: "launch",
      name: `Debug ${path.basename(document.uri.fsPath)}`,
      program: document.uri.fsPath,
    });
  }

  /** F5 with no `launch.json`: debug the active ABL file. */
  resolveDebugConfiguration(_folder: vscode.WorkspaceFolder | undefined, config: vscode.DebugConfiguration): vscode.ProviderResult<vscode.DebugConfiguration> {
    if (config.type || config.request || config.name) {
      return config;
    }
    const document = vscode.window.activeTextEditor?.document;
    if (!document || document.languageId !== "abl") {
      void vscode.window.showInformationMessage("oxabl: open an ABL program to debug it.");
      return null;
    }
    return { ...DEFAULT_CONFIG };
  }

  /**
   * The configuration that the adapter gets. A trust check comes first and starts nothing else. A
   * configuration with no `command` gets the command of `oxabl.toml`; any command, derived or written
   * by the person, is approved before it starts.
   */
  async resolveDebugConfigurationWithSubstitutedVariables(
    folder: vscode.WorkspaceFolder | undefined,
    config: vscode.DebugConfiguration,
  ): Promise<vscode.DebugConfiguration | null> {
    if (!(await this.trusted())) {
      return null;
    }
    const problem = checkConfig(config);
    if (problem) {
      return this.refuse(problem);
    }
    const binary = this.deps.binary();
    if (!binary) {
      return this.refuse('the CLI is not installed. Run "oxabl: Install or Update the CLI" first.');
    }
    if (!(await supportsDebugAdapter(binary))) {
      return this.refuse(NO_ADAPTER);
    }
    if (config.request === "attach") {
      return (await this.attachApproved(config, folder)) ? config : null;
    }
    if (config.request !== "launch") {
      return this.refuse('the launch configuration needs "request": "launch" or "attach".');
    }
    const target = targetOf(config);
    if ("error" in target) {
      return this.refuse(target.error);
    }
    const runsMethodOfClass = "program" in target && target.method !== undefined && /\.cls$/i.test(target.program);
    const why = "program" in target && !runsMethodOfClass ? notDebuggable(programFile(target.program, folder?.uri.fsPath)) : undefined;
    if (why) {
      return this.refuse(why);
    }
    const root = this.rootOf(config, folder);
    if (!root) {
      return this.refuse("no oxabl.toml found above this file. Add one with [build.workers] to debug OpenEdge.");
    }
    const agent = await this.agentOf(config, binary);
    if (agent === null) {
      return null;
    }
    let resolved: DebugConfig;
    let source: CommandSource;
    let files: string[];
    let propathWordAt: number | undefined;
    let dropped: string[] = [];
    if (Array.isArray(config.command)) {
      resolved = { ...config, cwd: config.cwd ?? root };
      source = "launch.json";
      files = parameterFilesOf(config.command as string[], String(resolved.cwd), String(resolved.root ?? resolved.cwd));
    } else {
      const derived = await this.derive(root, config, target, agent !== undefined);
      if (!derived) {
        return null;
      }
      ({ resolved, files, propathWordAt, dropped } = derived);
      source = "oxabl.toml";
    }
    if (!(await this.approved(root, resolved, source, files, propathWordAt, agent, dropped))) {
      return null;
    }
    if (agent !== undefined) {
      // The adapter refuses an instance file or a -pf file of the agent that is not the one that the person was shown.
      resolved = { ...resolved, pasoe: { ...pasoeOf(resolved), expectSha256: agent.fileSha256, expectParameterFiles: parameterFilesShown(agent) } };
    }
    this.deps.log.info(`oxabl debug: ${commandLine({ command: resolved.command as string[], env: (resolved.env as Record<string, string>) ?? {} })}`);
    return resolved as vscode.DebugConfiguration;
  }

  createDebugAdapterDescriptor(): vscode.ProviderResult<vscode.DebugAdapterDescriptor> {
    // The configuration provider has checked this. A session that came another way gets the same answer.
    if (!vscode.workspace.isTrusted) {
      throw new Error("oxabl: debugging starts the command of oxabl.toml, so it needs a trusted workspace.");
    }
    const binary = this.deps.binary();
    if (!binary) {
      throw new Error('oxabl: the CLI is not installed. Run "oxabl: Install or Update the CLI" first.');
    }
    return new vscode.DebugAdapterExecutable(binary, ["debug-adapter"]);
  }

  private async trusted(): Promise<boolean> {
    if (vscode.workspace.isTrusted) {
      return true;
    }
    void vscode.window.showWarningMessage("oxabl: debugging starts the command of oxabl.toml, so it needs a trusted workspace.");
    return false;
  }

  /** Tells the person why nothing starts. `null` ends the launch with no second message. */
  private refuse(message: string): null {
    this.deps.log.warn(`oxabl debug: ${message}`);
    void vscode.window.showErrorMessage(`oxabl: ${message}`);
    return null;
  }

  /**
   * An attach to this machine needs the trust only. An attach to another host asks first (host and
   * port are the key) and shows where the debugger connects.
   */
  private async attachApproved(config: DebugConfig, folder: vscode.WorkspaceFolder | undefined): Promise<boolean> {
    if (isLoopbackHost(attachHost(config))) {
      return true;
    }
    const root = this.rootOf(config, folder) ?? folder?.uri.fsPath ?? "(no folder)";
    const key = attachApprovalKey(config);
    if (this.approvals.shown(root, key)) {
      return true;
    }
    return this.asked(`attach\n${root}\n${key}`, async () => {
      const { message, detail } = attachApprovalText(config);
      if ((await vscode.window.showWarningMessage(message, { modal: true, detail }, "Attach")) !== "Attach") {
        return false;
      }
      await this.approvals.mark(root, key);
      return true;
    });
  }

  /**
   * Two sessions that start together (a compound launch) can need the same question. One question
   * holds for the sessions that wait for it: the key is the whole of what runs (the command, the
   * variables, the directory and the `-pf` files), so an answer for one is an answer for the other.
   * A session with another key asks its own question, and no answer of one approves another.
   */
  private asked(id: string, question: () => Promise<boolean>): Promise<boolean> {
    const waiting = this.asking.get(id);
    if (waiting) {
      return waiting;
    }
    const started = question().finally(() => this.asking.delete(id));
    this.asking.set(id, started);
    return started;
  }

  /**
   * The agent that the `pasoe` field names, read by the binary (the instance is only read): `undefined`
   * when the configuration has none, `null` when it cannot be read (the person is told why).
   */
  private async agentOf(config: DebugConfig, binary: string): Promise<PasoeAgent | undefined | null> {
    const pasoe = pasoeOf(config);
    if (pasoe === undefined) {
      return undefined;
    }
    if (!(await supportsReadPasoe(binary))) {
      return this.refuse(NO_READ_PASOE);
    }
    const { agent, error } = await readPasoe(binary, pasoe);
    if (!agent) {
      return this.refuse(error ?? "oxabl could not read the PASOE instance");
    }
    for (const note of agent.notes) {
      this.deps.log.info(`oxabl debug: ${agent.file}: ${note}`);
    }
    return agent;
  }

  /** The project of the program, else of the directory of the configuration, of the active file, or the only project of the window. */
  private rootOf(config: DebugConfig, folder: vscode.WorkspaceFolder | undefined): string | undefined {
    const program = typeof config.program === "string" ? programFile(config.program, folder?.uri.fsPath) : undefined;
    const active = vscode.window.activeTextEditor?.document.uri;
    const cwd = typeof config.cwd === "string" && path.isAbsolute(config.cwd) ? path.join(config.cwd, "x") : undefined;
    const candidates = [program, cwd, active?.scheme === "file" ? active.fsPath : undefined, folder ? path.join(folder.uri.fsPath, "x") : undefined];
    for (const file of candidates) {
      const root = file && path.isAbsolute(file) ? findProjectRoot(file, hasConfig) : undefined;
      if (root) {
        return root;
      }
    }
    const roots = (vscode.workspace.workspaceFolders ?? []).map((one) => one.uri.fsPath).filter(hasConfig);
    return roots.length === 1 ? roots[0] : undefined;
  }

  /** The configuration with the command of `oxabl run`, and the `-pf` files it reads; `undefined` when there is none. */
  private async derive(
    root: string,
    config: DebugConfig,
    target: Target,
    agentPropath: boolean,
  ): Promise<{ resolved: DebugConfig; files: string[]; propathWordAt: number | undefined; dropped: string[] } | undefined> {
    const binary = this.deps.binary() as string;
    if (!(await this.deps.settled(root))) {
      return undefined;
    }
    const file = "program" in target && target.method === undefined ? programFile(target.program, root) : PLACEHOLDER_PROGRAM;
    const extra = vscode.workspace.getConfiguration("oxabl.build").get<string[]>("args", []);
    const { launch, error } = await readLaunch(binary, runArgs(root, extra, { file }, "batch"));
    if (!launch) {
      this.refuse(error ?? "oxabl run failed");
      return undefined;
    }
    const derived = derivedFields(launch, target, agentPropath);
    if ("error" in derived) {
      this.refuse(derived.error);
      return undefined;
    }
    for (const warning of launch.warnings) {
      this.deps.log.warn(`oxabl debug: ${warning}`);
      void vscode.window.showWarningMessage(`oxabl: ${warning}`);
    }
    const resolved = merge(config, derived.fields);
    const containerProblem = derivedContainerProblem(resolved);
    if (containerProblem !== undefined) {
      this.refuse(containerProblem);
      return undefined;
    }
    // `oxabl run` maps a worker path to its host file, which holds for the directory it chose.
    // Another `cwd` changes where a relative `-pf` is read, so the files come from the merged command.
    const files =
      resolved.cwd === launch.cwd && !agentPropath
        ? launch.parameterFiles
        : parameterFilesOf(resolved.command as string[], String(resolved.cwd), String(resolved.root ?? resolved.cwd));
    if (derived.dropped.length > 0) {
      this.deps.log.info(`oxabl debug: left out of the command of oxabl.toml (the agent connects the databases): ${derived.dropped.join("; ")}`);
    }
    if (agentPropath) {
      const options = optionsBeforeAgent(derived.fields.command as string[]);
      if (options.length > 0) {
        this.deps.log.info(`oxabl debug: these words of the command stay in front of the agent's words and can apply to the agent's first database: ${options.join(" ")}`);
      }
    }
    return { resolved, files, propathWordAt: derived.propathWordAt, dropped: derived.dropped };
  }

  /**
   * The first launch of a command asks; the answer holds until the command changes. A `-pf` file that
   * this machine cannot read, a `-pf` inside a shell string, or a limit of nested `-pf` files is a
   * change that no hash sees: the question is asked at every launch, says why, and no approval is kept.
   * The hashed files are the `-pf` files of the command, the file of a `PROSTARTUP` in `env`, and the
   * `-pf` files that those name.
   */
  private async approved(
    root: string,
    config: DebugConfig,
    source: CommandSource,
    files: string[],
    propathWordAt: number | undefined,
    agent: PasoeAgent | undefined,
    dropped: string[],
  ): Promise<boolean> {
    // The binary read the instance file and the `-pf` files of the agent, with the paths mapped as the AVM sees them: their hashes
    // are in `agent`, and so in the key. Reading those paths here could read another file.
    const closure = await parameterFileClosure(files, String(config.cwd ?? root), effectiveEnv(withAgent(config, agent)));
    const hashes = await hashFiles(closure.files);
    const unverified = new Set(closure.unverified);
    for (const [index, file] of closure.files.entries()) {
      if (hashes[index] === "unreadable") {
        unverified.add(unreadableNote(file));
      }
    }
    if (hasHiddenParameterFile((config.command as string[] | undefined) ?? [])) {
      unverified.add("A -pf or a PROSTARTUP inside a command string names a file that is not checked.");
    }
    for (const file of agent?.parameterFiles ?? []) {
      if (!file.readable) {
        unverified.add(`The -pf file ${file.path} of the agent cannot be read on this machine, so a change of it is not seen.`);
      }
    }
    return this.ask(root, config, source, hashes, [...unverified], propathWordAt, agent, dropped);
  }

  private async ask(
    root: string,
    config: DebugConfig,
    source: CommandSource,
    hashes: string[],
    unverified: string[],
    propathWordAt: number | undefined,
    agent: PasoeAgent | undefined,
    dropped: string[],
  ): Promise<boolean> {
    const key = debugApprovalKey(config, source, hashes, propathWordAt, agent);
    if (this.approvals.shown(root, key)) {
      return true;
    }
    return this.asked(`launch\n${root}\n${key}`, async () => {
      const { message, detail } = debugApprovalText(root, config, source, unverified, agent, dropped);
      const choice = await vscode.window.showWarningMessage(message, { modal: true, detail }, "Debug");
      if (choice !== "Debug") {
        return false;
      }
      if (unverified.length === 0) {
        await this.approvals.mark(root, key);
      }
      return true;
    });
  }
}
