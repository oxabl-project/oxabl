import * as fs from "node:fs";
import * as path from "node:path";
import * as vscode from "vscode";

import { readLaunch } from "./cli";
import { Once, type Memory } from "./once";
import { approvalKey, approvalText, commandLine, findProjectRoot, hashFiles, notRunnable, runArgs, terminalOptions, type Launch } from "./runModel";

/** What the commands need from the extension. */
export interface RunDeps {
  log: vscode.LogOutputChannel;
  /** The binary that reads the setup of a project, or `undefined` when there is none. */
  binary(): string | undefined;
  /** What the workspace remembers between two windows. */
  memory: Memory;
  /**
   * Resolves when the build of the project in `root` has nothing running or wanted, so the
   * run finds the r-code of what is on disk. `false` when the person cancelled the wait.
   */
  settled(root: string): Promise<boolean>;
}

/** The tools that a command opens, by the name that `oxabl run --tool` takes. */
export const TOOLS = {
  dictionary: "Data Dictionary",
  editor: "Procedure Editor",
  proenv: "ProEnv",
  /** Graphical, so the CLI refuses it outside Windows and says so. */
  appbuilder: "AppBuilder",
} as const;

export type ToolName = keyof typeof TOOLS;

const hasConfig = (dir: string): boolean => fs.existsSync(path.join(dir, "oxabl.toml"));

/**
 * Run a program, or open an OpenEdge tool, in a new OpenEdge session in a
 * terminal. The CLI builds the command from `[build.workers]` and `[run]`
 * (`oxabl run --print-command --json`); the extension shows it, asks before
 * the first run of a command that came from `oxabl.toml`, and starts it. The
 * terminal keeps the output and says the exit code. A workspace that is not
 * trusted runs nothing.
 */
export class Runner {
  private readonly approvals: Once;

  constructor(private readonly deps: RunDeps) {
    this.approvals = new Once(deps.memory, "run");
  }

  /** Command `oxabl.run`: the active ABL file. */
  async runActiveFile(): Promise<void> {
    const document = vscode.window.activeTextEditor?.document;
    if (!document || document.uri.scheme !== "file" || document.languageId !== "abl") {
      void vscode.window.showInformationMessage("oxabl: open an ABL program to run it.");
      return;
    }
    const why = notRunnable(document.uri.fsPath);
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
    await this.start(findProjectRoot(document.uri.fsPath, hasConfig), { file: document.uri.fsPath }, path.basename(document.uri.fsPath));
  }

  /** Command `oxabl.runStartup`: the `[run].startup` procedure of a project. */
  async runStartup(): Promise<void> {
    if (!(await this.trusted())) {
      return;
    }
    await this.start(await this.pickRoot(), undefined, "startup procedure");
  }

  /** Command `oxabl.clearRunApprovals`: the next run of each command asks again. `others` forgets what else the person approved, and says how many. */
  async clearApprovals(others: () => Promise<number> = async () => 0): Promise<void> {
    const count = (await this.approvals.forget()) + (await others());
    void vscode.window.showInformationMessage(
      count === 0 ? "oxabl: no run command was approved." : `oxabl: forgot ${count} approved run ${count === 1 ? "command" : "commands"}. Each asks again before it runs.`,
    );
  }

  /** The commands that open a tool. */
  async openTool(tool: ToolName): Promise<void> {
    if (!(await this.trusted())) {
      return;
    }
    await this.start(await this.pickRoot(), { tool }, TOOLS[tool]);
  }

  private async trusted(): Promise<boolean> {
    if (vscode.workspace.isTrusted) {
      return true;
    }
    void vscode.window.showWarningMessage("oxabl: running OpenEdge starts the command of oxabl.toml, so it needs a trusted workspace.");
    return false;
  }

  /** The project of the active file, else the only project of the window, else the one the person picks. */
  private async pickRoot(): Promise<string | undefined> {
    const active = vscode.window.activeTextEditor?.document.uri;
    const fromFile = active?.scheme === "file" ? findProjectRoot(active.fsPath, hasConfig) : undefined;
    if (fromFile) {
      return fromFile;
    }
    const roots = (vscode.workspace.workspaceFolders ?? []).map((folder) => folder.uri.fsPath).filter(hasConfig);
    if (roots.length <= 1) {
      return roots[0];
    }
    return vscode.window.showQuickPick(roots, { placeHolder: "Which project?" });
  }

  private extraArgs(): string[] {
    return vscode.workspace.getConfiguration("oxabl.build").get<string[]>("args", []);
  }

  private async start(root: string | undefined, what: Parameters<typeof runArgs>[2], title: string): Promise<void> {
    if (!root) {
      void vscode.window.showInformationMessage("oxabl: no oxabl.toml found above this file. Add one with [build.workers] to run OpenEdge.");
      return;
    }
    const binary = this.deps.binary();
    if (!binary) {
      void vscode.window.showErrorMessage('oxabl: the CLI is not installed. Run "oxabl: Install or Update the CLI" first.');
      return;
    }
    if (!(await this.deps.settled(root))) {
      return;
    }
    const { launch, error } = await readLaunch(binary, runArgs(root, this.extraArgs(), what));
    if (!launch) {
      this.deps.log.warn(`oxabl run: ${error}`);
      void vscode.window.showErrorMessage(`oxabl: ${error}`);
      return;
    }
    if (!(await this.approved(root, launch))) {
      return;
    }
    for (const warning of launch.warnings) {
      this.deps.log.warn(`oxabl run: ${warning}`);
      void vscode.window.showWarningMessage(`oxabl: ${warning}`);
    }
    this.deps.log.info(`oxabl run: ${commandLine(launch)}`);
    const terminal = vscode.window.createTerminal(terminalOptions(launch, `oxabl: ${title}`));
    terminal.show();
  }

  /** The first run of a command asks; the answer holds until the command changes. */
  private async approved(root: string, launch: Launch): Promise<boolean> {
    const key = approvalKey(launch, await hashFiles(launch.parameterFiles));
    if (this.approvals.shown(root, key)) {
      return true;
    }
    const { message, detail } = approvalText(root, launch);
    const choice = await vscode.window.showWarningMessage(message, { modal: true, detail }, "Run");
    if (choice !== "Run") {
      return false;
    }
    await this.approvals.mark(root, key);
    return true;
  }
}
