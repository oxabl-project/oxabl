// The `oxabl` binary: where it is, and getting it onto the machine. The
// download and the checks are in `install.ts`; this module holds the settings,
// the prompts and the progress.

import * as fs from "node:fs";
import * as path from "node:path";
import * as vscode from "vscode";

import {
  DONT_SHOW_AGAIN,
  KEEP_BUTTON,
  UPDATE_BUTTON,
  cliAction,
  cliUpdateTarget,
  decideNotices,
  effectiveMode,
  type Notice,
  type NoticeKind,
} from "./binaryModel";
import { binaryVersion, parseUpdateCheck, runCli, supportsSelfUpdate } from "./cli";
import { WSL_DOCS_URL, classifyHost, hostMessage, type HostClass } from "./host";
import { installCli, findCliRelease, installRecordPath, isManaged, managedBinaryPath } from "./install";
import { apiBaseFrom } from "./net";
import {
  bundledBinaryPath,
  defaultInstallPath,
  prepareBundledBinary,
  resolveServerBinary,
  sourceReason,
  splitPath,
  type DiscoveryResult,
} from "./server";

const DONT_ASK_KEY = "oxabl.install.dontAsk";
const CLI_SKIPPED_KEY = "oxabl.updates.cliSkipped";
const NOTICES_SHOWN_KEY = "oxabl.binary.noticesShown";
const NOTICES_MUTED_KEY = "oxabl.binary.noticesMuted";
const CLI_RELEASE_URL = "https://github.com/oxabl-project/oxabl/releases/tag/oxabl-v";
const CHECK_TIMEOUT_MS = 60_000;
const REOPEN_IN_WSL = "remote-wsl.reopenInWSL";
const SELF_UPDATE_TIMEOUT_MS = 180_000;
const LAST_CHECK_KEY = "oxabl.updates.lastCheck";
const CHECK_INTERVAL_MS = 24 * 60 * 60 * 1000;
const TIMER_INTERVAL_MS = 6 * 60 * 60 * 1000;

const EXTENSION_ID = "oxabl-project.oxabl";

/** Tells the person about a bundled binary that cannot run; set by the `CliManager`. */
let reportBundledProblem: (reason: string) => void = () => undefined;
let bundledProblemReported = false;

/**
 * The bundled binary of this extension (`<extension>/server/oxabl[.exe]`), made
 * executable when the VSIX unpack lost the bit. `undefined` when the extension
 * has none (the universal VSIX) or when it cannot run: that is reported once
 * and the lookup goes on with the install path and `PATH`.
 */
function usableBundledPath(): string | undefined {
  const extensionPath = vscode.extensions.getExtension(EXTENSION_ID)?.extensionPath;
  if (!extensionPath) {
    return undefined;
  }
  const file = bundledBinaryPath(extensionPath);
  if (!fs.existsSync(file)) {
    return undefined;
  }
  const prepared = prepareBundledBinary(file);
  if (prepared.ok) {
    return file;
  }
  if (!bundledProblemReported) {
    bundledProblemReported = true;
    reportBundledProblem(prepared.reason);
  }
  return undefined;
}

/** What `CliManager.measure` found: the binaries and their versions. The choice is made from it. */
interface Measured {
  bundledPath?: string;
  bundledVersion?: string;
  /** The binary of the install record, only measured when there is a bundled binary. */
  managed?: { path: string; version?: string };
  /** The first binary of the order without the bundled one, when the record does not name it. */
  unmanaged?: { path: string; version?: string };
}

let measured: Measured | undefined;

/**
 * The binary by the setting, then (with a bundled binary) the managed one when
 * it is not older, then the bundled one, then the install path, then `PATH`.
 * It reads what `CliManager.measure` stored. Before the first measurement it
 * finds nothing, so no binary starts too early.
 */
export function resolveBinary(): DiscoveryResult {
  if (!measured) {
    return { kind: "not-found" };
  }
  return resolveServerBinary({
    configuredPath: vscode.workspace.getConfiguration("oxabl").get<string>("server.path"),
    bundledPath: measured.bundledPath,
    bundledVersion: measured.bundledVersion,
    managed: measured.managed,
    installPath: defaultInstallPath(),
    pathDirs: splitPath(process.env.PATH),
  });
}

/** The first binary that the install path and `PATH` give, when the record does not name it and it is not the bundled one. */
async function findUnmanaged(bundled: string): Promise<{ path: string; version?: string } | undefined> {
  const first = resolveServerBinary({ installPath: defaultInstallPath(), pathDirs: splitPath(process.env.PATH) });
  if (first.kind !== "found") {
    return undefined;
  }
  const same = await fs.promises.realpath(first.command).then(
    async (a) => a === (await fs.promises.realpath(bundled).catch(() => undefined)),
    () => false,
  );
  if (same || (await isManaged(first.command, installRecordPath()))) {
    return undefined;
  }
  return { path: first.command, version: await binaryVersion(first.command) };
}

function currentHost(): HostClass {
  return classifyHost({ platform: process.platform, arch: process.arch, remoteName: vscode.env.remoteName });
}

export class CliManager {
  /** An automatic update check runs; the next one waits for its turn. */
  private checking = false;

  /**
   * `onChanged` runs after the binary was installed or updated on request, so the
   * language server and the build pick it up. The versions are measured again
   * first, so the choice follows the new binary.
   */
  constructor(
    private readonly context: vscode.ExtensionContext,
    private readonly log: vscode.LogOutputChannel,
    private readonly onChanged: () => Promise<void>,
  ) {
    reportBundledProblem = (reason) => {
      this.log.error(reason);
      void vscode.window.showErrorMessage(
        `oxabl: ${reason}. The extension does not start it. Reinstall the extension, or set oxabl.server.path.`,
      );
    };
  }

  /**
   * Read the versions of the bundled and the managed binary and store the
   * choice that `resolveBinary` reads. Runs before the first language client,
   * and again when the CLI changes or the server restarts. It writes nothing:
   * the only exception is the executable bit of the bundled binary.
   */
  async measure(): Promise<void> {
    const bundledPath = usableBundledPath();
    const next: Measured = {};
    if (bundledPath) {
      const managedPath = await managedBinaryPath(installRecordPath());
      const [bundledVersion, managedVersion, unmanaged] = await Promise.all([
        binaryVersion(bundledPath),
        managedPath ? binaryVersion(managedPath) : Promise.resolve(undefined),
        findUnmanaged(bundledPath),
      ]);
      next.bundledPath = bundledPath;
      next.bundledVersion = bundledVersion;
      next.managed = managedPath ? { path: managedPath, version: managedVersion } : undefined;
      next.unmanaged = unmanaged;
      if (bundledVersion === undefined) {
        this.log.warn(`the bundled oxabl ${bundledPath} did not report a version; the editor uses it anyway`);
      }
    }
    measured = next;
    const choice = resolveBinary();
    if (choice.kind !== "found") {
      this.log.info("oxabl binary: none found");
      return;
    }
    const version =
      choice.source === "bundled"
        ? next.bundledVersion
        : choice.source === "managed"
          ? next.managed?.version
          : await binaryVersion(choice.command);
    this.log.info(`oxabl binary: ${choice.command} (${version ?? "version unknown"}), ${sourceReason(choice.source)}`);
  }

  /** After an install or an update: measure again, then let the language server and the build pick the choice up. */
  private async changed(): Promise<void> {
    await this.measure();
    await this.onChanged();
  }

  /**
   * The notices of a bundled binary (see `decideNotices`). Each kind shows at
   * most once for each extensions folder, and never after Don't Show Again.
   * Resolves when the person has answered every notice, so the caller does not await it.
   */
  async showNotices(): Promise<void> {
    const choice = resolveBinary();
    const dir = path.dirname(this.context.extensionUri.fsPath);
    const shownByDir = this.context.globalState.get<Record<string, NoticeKind[]>>(NOTICES_SHOWN_KEY) ?? {};
    const configuration = vscode.workspace.getConfiguration();
    const notices = decideNotices({
      bundledInUse: choice.kind === "found" && choice.source === "bundled",
      bundledVersion: measured?.bundledVersion,
      managed: measured?.managed,
      unmanaged: measured?.unmanaged,
      mode: effectiveMode(configuration.get<string>("oxabl.updates"), configuration.get<unknown>("extensions.autoUpdate")),
      declinedCli: this.context.globalState.get<boolean>(DONT_ASK_KEY) === true,
      shown: new Set(shownByDir[dir] ?? []),
      muted: new Set(this.context.globalState.get<NoticeKind[]>(NOTICES_MUTED_KEY) ?? []),
    });
    const answers: Promise<void>[] = [];
    for (const notice of notices) {
      const latest = this.context.globalState.get<Record<string, NoticeKind[]>>(NOTICES_SHOWN_KEY) ?? {};
      await this.context.globalState.update(NOTICES_SHOWN_KEY, { ...latest, [dir]: [...(latest[dir] ?? []), notice.kind] });
      answers.push(this.showNotice(notice));
    }
    await Promise.all(answers);
  }

  private async showNotice(notice: Notice): Promise<void> {
    this.log.info(`notice: ${notice.kind}`);
    const choice = await vscode.window.showInformationMessage(notice.text, ...notice.buttons);
    if (choice === undefined || choice === KEEP_BUTTON) {
      return;
    }
    if (choice === DONT_SHOW_AGAIN) {
      const muted = this.context.globalState.get<NoticeKind[]>(NOTICES_MUTED_KEY) ?? [];
      await this.context.globalState.update(NOTICES_MUTED_KEY, [...muted, notice.kind]);
    } else if (choice === UPDATE_BUTTON) {
      const managed = measured?.managed?.path;
      if (managed) {
        await this.updateManaged(managed, true);
      }
    } else if (notice.kind === "unmanaged") {
      // The button opens the setting; the person writes it.
      await vscode.commands.executeCommand("workbench.action.openSettings", "oxabl.server.path");
    }
  }

  /**
   * The one prompt at open: no binary. The outline needs no `oxabl.toml`, so it
   * shows in any folder; whatever needs a project stays silent without one.
   */
  async offerInstall(): Promise<void> {
    if (resolveBinary().kind === "found" || this.context.globalState.get<boolean>(DONT_ASK_KEY)) {
      return;
    }
    const host = currentHost();
    if (host.kind !== "supported") {
      await this.offerOtherHost(host);
      return;
    }
    const choice = await vscode.window.showInformationMessage(
      "The oxabl CLI is not installed. Install it for the outline, breadcrumbs and Go to Symbol in ABL files.",
      "Install",
      "Not Now",
      "Don't Ask Again",
    );
    if (choice === "Install") {
      await this.install();
    } else if (choice === "Don't Ask Again") {
      await this.context.globalState.update(DONT_ASK_KEY, true);
    }
  }

  private async offerOtherHost(host: Exclude<HostClass, { kind: "supported" }>): Promise<void> {
    const wsl = host.kind === "windows" && (await vscode.commands.getCommands(true)).includes(REOPEN_IN_WSL);
    const action = host.kind === "windows" ? (wsl ? "Reopen Folder in WSL" : "Open Docs") : undefined;
    const buttons = [...(action ? [action] : []), "Don't Ask Again"];
    const choice = await vscode.window.showInformationMessage(hostMessage(host), ...buttons);
    if (choice === "Reopen Folder in WSL") {
      await vscode.commands.executeCommand(REOPEN_IN_WSL);
    } else if (choice === "Open Docs") {
      void vscode.env.openExternal(vscode.Uri.parse(WSL_DOCS_URL));
    } else if (choice === "Don't Ask Again") {
      await this.context.globalState.update(DONT_ASK_KEY, true);
    }
  }

  /** The command `oxabl: Install or Update the CLI`. */
  async installOrUpdate(): Promise<void> {
    const installPath = defaultInstallPath();
    const action = cliAction({ ...(await this.updateInput()), installPath, installPathExists: fs.existsSync(installPath) });
    if (action.kind === "update") {
      await this.updateManaged(action.path, true);
      return;
    }
    if (action.kind === "refuse") {
      void vscode.window.showInformationMessage(
        `oxabl: ${action.path} was not installed by the oxabl installer, so the extension does not update it. ` +
          "Update it the way you installed it (for example `cargo install oxabl`).",
      );
      return;
    }
    const host = currentHost();
    if (host.kind !== "supported") {
      await this.offerOtherHost(host);
      return;
    }
    await this.install();
  }

  /** What the update and install commands need to know: whether there is a bundled binary, the record's binary and the resolved one. */
  private async updateInput(): Promise<{
    bundled: boolean;
    managedPath?: string;
    resolved?: { command: string; managed: boolean };
  }> {
    const found = resolveBinary();
    const bundled = measured?.bundledPath !== undefined;
    return {
      bundled,
      managedPath: bundled ? await managedBinaryPath(installRecordPath()) : undefined,
      resolved:
        found.kind === "found"
          ? { command: found.command, managed: await isManaged(found.command, installRecordPath()) }
          : undefined,
    };
  }

  /**
   * Bring a managed binary up to date: `oxabl self-update` when it has the
   * command, else a fresh install over it. True when that succeeded.
   */
  async updateManaged(binary: string, announce: boolean): Promise<boolean> {
    if (await supportsSelfUpdate(binary)) {
      return this.selfUpdate(binary, announce);
    }
    this.log.info(`${binary} has no self-update; installing the newest release over it`);
    return this.install(binary, announce);
  }

  private async install(target = defaultInstallPath(), announce = true): Promise<boolean> {
    const env = {
      ...apiBaseFrom(process.env.OXABL_UPDATE_API_URL, (m) => this.log.warn(m)),
      installedVersion: this.context.extension.packageJSON.version as string,
    };
    try {
      const release = await vscode.window.withProgress(
        { location: vscode.ProgressLocation.Notification, title: "Installing the oxabl CLI" },
        async () => {
          const found = await findCliRelease(env, (m) => this.log.info(m));
          await installCli(found, env, { path: target, recordPath: installRecordPath() });
          return found;
        },
      );
      this.log.info(`installed oxabl ${release.version} to ${target}`);
      if (announce) {
        void vscode.window.showInformationMessage(`oxabl ${release.version} is installed in ${path.dirname(target)}.`);
        await this.changed();
      }
      return true;
    } catch (err) {
      const reason = err instanceof Error ? err.message : String(err);
      this.log.error(`install failed: ${reason}`);
      void vscode.window.showErrorMessage(`oxabl: could not install the CLI: ${reason}`);
      return false;
    }
  }

  /**
   * Start the automatic update check of the managed binary without awaiting
   * it. A timer repeats the check; the 24-hour stamp keeps it to one a day.
   * `oxabl.updates` and the extension mode are read at each check. The
   * promise is the first check; it never rejects.
   */
  startUpdateChecks(): Promise<void> {
    const timer = setInterval(() => void this.automaticCheck(), TIMER_INTERVAL_MS);
    this.context.subscriptions.push({ dispose: () => clearInterval(timer) });
    return this.automaticCheck();
  }

  /** One automatic check. Logs its own failure and shows no error: nobody asked for it. */
  private async automaticCheck(): Promise<void> {
    const configuration = vscode.workspace.getConfiguration();
    const mode = effectiveMode(configuration.get<string>("oxabl.updates"), configuration.get<unknown>("extensions.autoUpdate"));
    if (this.context.extensionMode !== vscode.ExtensionMode.Production || mode === "off" || this.checking) {
      return;
    }
    const last = this.context.globalState.get<number>(LAST_CHECK_KEY);
    const now = Date.now();
    // A stamp in the future (clock change) does not count as a recent check.
    if (typeof last === "number" && last <= now && now - last < CHECK_INTERVAL_MS) {
      return;
    }
    this.checking = true;
    try {
      // Written before the check: a failing check is not retried at once.
      await this.context.globalState.update(LAST_CHECK_KEY, now);
      await this.checkForUpdate(mode);
    } catch (err) {
      this.log.error(`CLI update check failed: ${err instanceof Error ? err.message : String(err)}`);
    } finally {
      this.checking = false;
    }
  }

  /**
   * Ask the managed binary (the one that the install record names, also when
   * the editor runs a bundled binary) with `oxabl self-update --check --json`.
   * `auto` installs a newer release and says so in the status bar; `notify`
   * asks first. Throws when the check gives no answer, so nothing is installed
   * on a guess.
   */
  private async checkForUpdate(mode: "auto" | "notify"): Promise<void> {
    const binary = cliUpdateTarget(await this.updateInput());
    if (!binary) {
      this.log.info("CLI update check: no oxabl binary that an oxabl installer manages; the extension does not update another");
      return;
    }
    if (process.env.OXABL_NO_SELF_UPDATE) {
      this.log.info("CLI update check: OXABL_NO_SELF_UPDATE is set");
      return;
    }
    if (!(await supportsSelfUpdate(binary))) {
      this.log.info(`CLI update check: ${binary} has no self-update; the build updates it when it needs to`);
      return;
    }
    const out = await runCli(binary, ["self-update", "--check", "--json"], CHECK_TIMEOUT_MS);
    const check = parseUpdateCheck(out.stdout);
    if (!check) {
      throw new Error(`unexpected answer from oxabl self-update --check: ${out.stdout.trim().slice(0, 200)}`);
    }
    if (!check.update) {
      this.log.info(`CLI update check: up to date (v${check.installed})`);
      return;
    }
    if (this.context.globalState.get<string>(CLI_SKIPPED_KEY) === check.latest) {
      this.log.info(`CLI update check: v${check.latest} was skipped`);
      return;
    }
    if (mode === "auto") {
      this.log.info(`CLI update check: install v${check.latest}`);
      await this.runSelfUpdate(binary);
      vscode.window.setStatusBarMessage(`$(check) oxabl CLI updated to v${check.latest}`, 30_000);
      await this.changed();
      return;
    }
    this.log.info(`CLI update check: offer v${check.latest}`);
    void this.offerUpdate(binary, check.installed, check.latest);
  }

  /** The `notify` prompt; not awaited, so the check does not wait for the answer. */
  private async offerUpdate(binary: string, installed: string, latest: string): Promise<void> {
    const choice = await vscode.window.showInformationMessage(
      `oxabl CLI v${latest} is available (installed: v${installed}).`,
      "Update",
      "Release Notes",
      "Skip This Version",
    );
    if (choice === "Update") {
      await this.selfUpdate(binary, true);
    } else if (choice === "Release Notes") {
      void vscode.env.openExternal(vscode.Uri.parse(`${CLI_RELEASE_URL}${latest}`));
    } else if (choice === "Skip This Version") {
      this.log.info(`CLI update check: skipping v${latest}`);
      await this.context.globalState.update(CLI_SKIPPED_KEY, latest);
    }
  }

  /** `oxabl self-update`; resolves with its last line of output. */
  private async runSelfUpdate(binary: string): Promise<string> {
    const out = await runCli(binary, ["self-update"], SELF_UPDATE_TIMEOUT_MS);
    const line = out.stdout.trim().split("\n").pop() ?? "oxabl self-update finished";
    this.log.info(`self-update: ${line}`);
    return line;
  }

  /**
   * Run `oxabl self-update` on a managed binary. `announce` shows the result and
   * runs `onChanged`; without it the caller continues on its own. True when the
   * command succeeded.
   */
  async selfUpdate(binary: string, announce: boolean): Promise<boolean> {
    return vscode.window.withProgress(
      { location: vscode.ProgressLocation.Notification, title: "Updating the oxabl CLI" },
      async () => {
        try {
          const line = await this.runSelfUpdate(binary);
          if (announce) {
            void vscode.window.showInformationMessage(line);
            await this.changed();
          }
          return true;
        } catch (err) {
          const reason = err instanceof Error ? err.message : String(err);
          this.log.error(`self-update failed: ${reason}`);
          void vscode.window.showErrorMessage(`oxabl: could not update the CLI: ${reason}`);
          return false;
        }
      },
    );
  }
}
