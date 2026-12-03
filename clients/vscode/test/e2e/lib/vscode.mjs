import cp from "node:child_process";
import fs from "node:fs";
import path from "node:path";
import {
  downloadAndUnzipVSCode,
  resolveCliArgsFromVSCodeExecutablePath,
} from "@vscode/test-electron";
import { _electron } from "playwright-core";
import { check, waitFor } from "./report.mjs";
import { VSCODE_CACHE, WORK_DIR, FIXTURES_DIR } from "./paths.mjs";

/** The line the extension logs when it starts without a server: it has run. */
export const NO_SERVER_LOG = "oxabl executable not found on PATH or in oxabl.server.path";

/** The log folders of a profile's VS Code sessions, oldest first (VS Code names them by start time). */
export function logSessions(profile) {
  const dir = path.join(profile.userData, "logs");
  return fs.existsSync(dir) ? fs.readdirSync(dir).sort() : [];
}

/** The `oxabl` output channel of one session, as VS Code writes it to disk ("" before it exists). */
function channelLog(profile, session) {
  const dir = path.join(profile.userData, "logs", session);
  return fs
    .readdirSync(dir)
    .filter((name) => name.startsWith("window"))
    .map((name) => path.join(dir, name, "exthost", "oxabl-project.oxabl", "oxabl.log"))
    .filter((file) => fs.existsSync(file))
    .map((file) => fs.readFileSync(file, "utf8"))
    .join("");
}

/** The `oxabl` output channel of the newest session. */
export function outputLog(profile) {
  const sessions = logSessions(profile);
  return sessions.length ? channelLog(profile, sessions[sessions.length - 1]) : "";
}

/** Waits until a session that is not in `before` logs `text` to the `oxabl` output channel. */
export async function waitForLog(profile, text, before = [], timeout = 30_000) {
  await waitFor(
    `"${text}" in the oxabl output channel`,
    () => logSessions(profile).some((s) => !before.includes(s) && channelLog(profile, s).includes(text)),
    { timeout, interval: 300 },
  );
}

// The one place the VS Code under test is pinned. OXABL_E2E_VSCODE_VERSION runs another version.
export const VSCODE_VERSION = process.env.OXABL_E2E_VSCODE_VERSION ?? "1.145.2";

export const THEME = "Default Dark Modern";

export function downloadVSCode() {
  return downloadAndUnzipVSCode({ version: VSCODE_VERSION, cachePath: VSCODE_CACHE });
}

// PATH without any directory that holds an `oxabl` executable (`oxabl.exe` on
// Windows, where the variable is `Path` and any case reaches it), so the run
// behaves like a machine with no language server.
const WINDOWS = process.platform === "win32";
const OXABL_NAMES = WINDOWS ? ["oxabl.exe", "oxabl.cmd", "oxabl.bat"] : ["oxabl"];

export function pathWithoutOxabl(rawPath = process.env.PATH ?? process.env.Path ?? "") {
  return rawPath
    .split(path.delimiter)
    .filter((dir) => {
      if (!dir) return false;
      return !OXABL_NAMES.some((name) => {
        try {
          // `X_OK` is the existence test on Windows, where every file is executable.
          fs.accessSync(path.join(dir, name), fs.constants.X_OK);
          return true;
        } catch {
          return false;
        }
      });
    })
    .join(path.delimiter);
}

// VSCODE_CLI=1 stops VS Code from loading the login shell's environment,
// which would put `oxabl` back on PATH.
function cleanEnv(extra = {}) {
  const env = { ...process.env, VSCODE_CLI: "1" };
  // Windows keeps one variable whatever its case; set the one that process.env resolves.
  env[WINDOWS && !("PATH" in env) ? "Path" : "PATH"] = pathWithoutOxabl();
  delete env.ELECTRON_RUN_AS_NODE;
  delete env.VSCODE_DEV;
  if (process.platform === "linux") {
    // The run is under xvfb-run: a Wayland session of the person must not take the window.
    delete env.WAYLAND_DISPLAY;
    env.OZONE_PLATFORM = "x11";
    env.ELECTRON_OZONE_PLATFORM_HINT = "x11";
    env.XDG_SESSION_TYPE = "x11";
  }
  delete env.OXABL_UPDATE_API_URL;
  return { ...env, ...extra };
}

/** Profile directories made since the last call; the runner checks them for leaked processes. */
const madeProfiles = [];
export const takeProfiles = () => madeProfiles.splice(0);

/** Kills (by PID) and returns the processes whose command line holds one of `dirs`. */
export async function leakedProcesses(dirs) {
  // The scan reads /proc. Without it (Windows, macOS) no leak can be established, so it reports none.
  if (!fs.existsSync("/proc")) return [];
  const find = () => {
    const found = [];
    for (const pid of fs.readdirSync("/proc").filter((d) => /^\d+$/.test(d))) {
      if (Number(pid) === process.pid) continue;
      let cmd;
      try {
        cmd = fs.readFileSync(`/proc/${pid}/cmdline`, "utf8").replaceAll("\0", " ");
      } catch {
        continue;
      }
      if (dirs.some((d) => cmd.includes(d))) found.push({ pid: Number(pid), cmd: cmd.trim() });
    }
    return found;
  };
  // Processes need a moment to exit after the window closed.
  for (let i = 0; i < 20 && find().length; i++) await new Promise((r) => setTimeout(r, 250));
  const left = find();
  for (const { pid } of left) {
    try {
      process.kill(pid, "SIGKILL");
    } catch {}
  }
  return left;
}

/** A fresh user data dir, extensions dir and workspace for one scenario. */
export function makeProfile(name, { settings = {}, files = [] } = {}) {
  const root = path.join(WORK_DIR, "profiles", name);
  fs.rmSync(root, { recursive: true, force: true });
  madeProfiles.push(root);
  const profile = {
    root,
    userData: path.join(root, "user-data"),
    extensions: path.join(root, "extensions"),
    workspace: path.join(root, "workspace"),
  };
  fs.mkdirSync(path.join(profile.userData, "User"), { recursive: true });
  fs.mkdirSync(profile.extensions, { recursive: true });
  fs.mkdirSync(profile.workspace, { recursive: true });
  fs.writeFileSync(
    path.join(profile.userData, "User", "settings.json"),
    JSON.stringify(
      {
        "workbench.colorTheme": THEME,
        "chat.disableAIFeatures": true,
        "workbench.startupEditor": "none",
        "security.workspace.trust.enabled": false,
        "update.mode": "none",
        "telemetry.telemetryLevel": "off",
        "editor.minimap.enabled": false,
        "git.enabled": false,
        ...settings,
      },
      null,
      2,
    ),
  );
  for (const f of files) fs.copyFileSync(path.join(FIXTURES_DIR, f), path.join(profile.workspace, f));
  return profile;
}

/** Adds settings to the profile's user settings. */
export function addSettings(profile, extra) {
  const file = path.join(profile.userData, "User", "settings.json");
  fs.writeFileSync(file, JSON.stringify({ ...JSON.parse(fs.readFileSync(file, "utf8")), ...extra }, null, 2));
}

/**
 * Registers a named VS Code profile in the user data dir. `storage.json` and
 * its `userDataProfiles` list are internal to VS Code: check them again when
 * VSCODE_VERSION changes.
 */
export function addNamedProfile(profile, named) {
  const dir = path.join(profile.userData, "User", "globalStorage");
  fs.mkdirSync(dir, { recursive: true });
  fs.writeFileSync(path.join(dir, "storage.json"), JSON.stringify({ userDataProfiles: [{ name: named, location: named }] }));
}

// VS Code keeps the trust of folders and the list of recent folders in a shared data directory
// (`~/.vscode-shared` by default), outside the user data directory. A scenario that grants trust
// must not leave it in the machine's.
const sharedArgs = (profile) => ["--shared-data-dir", path.join(profile.root, "shared-data")];

// `named` is a VS Code profile name; without it the default profile is used.
const profileArgs = (named) => (named ? ["--profile", named] : []);

/**
 * The program, the leading arguments and the environment of the VS Code CLI. On Windows the
 * CLI is `bin\code.cmd`, which Node refuses to start without a shell, and a shell would parse
 * the arguments again (a path with a space). `code.cmd` only runs `Code.exe` as Node on `cli.js`,
 * so the same is done here, with the arguments as they are.
 */
export function cliCommand(exe) {
  if (!WINDOWS) {
    const [command, ...args] = resolveCliArgsFromVSCodeExecutablePath(exe);
    return { command, args, env: {} };
  }
  const root = path.dirname(exe);
  const scripts = fs
    .readdirSync(root, { withFileTypes: true })
    .filter((entry) => entry.isDirectory())
    .map((entry) => path.join(root, entry.name, "resources", "app", "out", "cli.js"))
    .filter((file) => fs.existsSync(file));
  if (scripts.length !== 1) {
    throw new Error(`expected one VS Code CLI script (resources/app/out/cli.js) in ${root}, found ${scripts.length}`);
  }
  return { command: exe, args: [scripts[0]], env: { ELECTRON_RUN_AS_NODE: "1" } };
}

function runCli(exe, profile, args, named) {
  const { command, args: base, env } = cliCommand(exe);
  const res = cp.spawnSync(
    command,
    [...base, "--extensions-dir", profile.extensions, "--user-data-dir", profile.userData, ...sharedArgs(profile), ...profileArgs(named), ...args],
    { encoding: "utf8", env: cleanEnv(env), timeout: 120_000 },
  );
  if (res.error) throw new Error(`code ${args.join(" ")} did not run: ${res.error.message}`);
  if (res.status !== 0) {
    throw new Error(`code ${args.join(" ")} exited ${res.status}: ${res.stderr || res.stdout}`);
  }
  return res.stdout;
}

let vsixTemplate =
  process.env.OXABL_E2E_EXT_TEMPLATE && process.env.OXABL_E2E_EXT_TEMPLATE_VSIX
    ? {
        vsix: path.resolve(process.env.OXABL_E2E_EXT_TEMPLATE_VSIX),
        extensionsDir: path.resolve(process.env.OXABL_E2E_EXT_TEMPLATE),
      }
    : null;

/**
 * Installs `vsix` once into a template extensions directory so subsequent scenarios
 * can copy it instead of spawning `code --install-extension` 60+ times sequentially.
 */
export function prepareVsixTemplate(exe, vsix) {
  const resolvedVsix = path.resolve(vsix);
  if (vsixTemplate && vsixTemplate.vsix === resolvedVsix && fs.existsSync(vsixTemplate.extensionsDir)) {
    return vsixTemplate.extensionsDir;
  }
  const root = path.join(WORK_DIR, "vsix-template");
  fs.rmSync(root, { recursive: true, force: true });
  const profile = {
    root,
    userData: path.join(root, "user-data"),
    extensions: path.join(root, "extensions"),
    workspace: path.join(root, "workspace"),
  };
  fs.mkdirSync(path.join(profile.userData, "User"), { recursive: true });
  fs.mkdirSync(profile.extensions, { recursive: true });
  runCli(exe, profile, ["--install-extension", resolvedVsix]);
  vsixTemplate = { vsix: resolvedVsix, extensionsDir: profile.extensions };
  return profile.extensions;
}

/**
 * The three spellings of a folder in `extensions.json` on Windows: `fsPath` (JSON-escaped),
 * `path` and `external`, each with the drive letter in the case VS Code writes (lower case).
 */
function windowsLocationForms(dir) {
  const match = /^([A-Za-z]):(.*)$/.exec(path.resolve(dir));
  if (!match) throw new Error(`not a path with a drive letter: ${dir}`);
  const drive = match[1].toLowerCase();
  const slashed = match[2].replaceAll("\\", "/");
  return [
    JSON.stringify(`${drive}:${match[2]}`).slice(1, -1),
    `/${drive}:${slashed}`,
    `file:///${drive}%3A${encodeURI(slashed)}`,
  ];
}

const escapeRegExp = (text) => text.replace(/[.*+?^${}()|[\]\\]/g, "\\$&");

function copyTemplateExtensions(fromDir, toDir) {
  fs.cpSync(fromDir, toDir, { recursive: true });
  const manifest = path.join(toDir, "extensions.json");
  if (!fs.existsSync(manifest)) return;
  const fromJson = JSON.stringify(fromDir).slice(1, -1);
  const toJson = JSON.stringify(toDir).slice(1, -1);
  const fromEncoded = encodeURI(fromDir);
  const toEncoded = encodeURI(toDir);
  let text = fs.readFileSync(manifest, "utf8");
  if (WINDOWS) {
    // The drive letter is in either case, and the path is spelled three ways.
    const from = windowsLocationForms(fromDir);
    const to = windowsLocationForms(toDir);
    from.forEach((form, i) => {
      text = text.replace(new RegExp(escapeRegExp(form), "gi"), () => to[i]);
    });
    fs.writeFileSync(manifest, text);
    return;
  }
  text = text.replaceAll(fromJson, toJson);
  if (fromEncoded !== fromJson) text = text.replaceAll(fromEncoded, toEncoded);
  fs.writeFileSync(manifest, text);
}

export function installVsix(exe, profile, vsix, named) {
  const resolvedVsix = path.resolve(vsix);
  const targetManifest = path.join(profile.extensions, "extensions.json");
  if (!named && vsixTemplate && vsixTemplate.vsix === resolvedVsix && !fs.existsSync(targetManifest)) {
    copyTemplateExtensions(vsixTemplate.extensionsDir, profile.extensions);
    return "";
  }
  return runCli(exe, profile, ["--install-extension", vsix], named);
}

/** `publisher.name@version` lines of the profile's extensions (of the named VS Code profile, when given). */
export function listExtensions(exe, profile, named) {
  return runCli(exe, profile, ["--list-extensions", "--show-versions"], named)
    .split("\n")
    .map((l) => l.trim())
    .filter(Boolean);
}

const LOOPBACK = new Set(["127.0.0.1", "localhost", "[::1]"]);

/** Fails the launch unless the update API points at a loopback fake, so no scenario reaches api.github.com. */
function requireLoopbackApi(url) {
  let host = null;
  try {
    const u = new URL(url);
    if (u.protocol === "http:") host = u.hostname;
  } catch {}
  const ok = host !== null && LOOPBACK.has(host);
  check(`launch: OXABL_UPDATE_API_URL is a loopback fake server`, ok, `got ${url}`);
  if (!ok) throw new Error(`refusing to launch VS Code with OXABL_UPDATE_API_URL=${url}`);
}

/**
 * Starts VS Code on the profile and returns { app, page, close }. `env.OXABL_UPDATE_API_URL` is required.
 * The install directory and the data directory of oxabl are inside the profile, so no scenario
 * meets the `oxabl` of the machine or writes its install record. `untrusted` leaves the workspace
 * untrusted (the settings of the profile must then turn workspace trust on). `target` is the folder
 * or `.code-workspace` file VS Code opens (default: the profile's workspace folder). `devExtension` is
 * the folder of an extension that VS Code loads in development mode next to the installed ones.
 */
export async function launch(exe, profile, { open = [], env = {}, named, untrusted = false, target = profile.workspace, devExtension } = {}) {
  const launchEnv = cleanEnv({
    OXABL_INSTALL_DIR: path.join(profile.root, "bin"),
    XDG_DATA_HOME: path.join(profile.root, "data"),
    // No scenario reaches the Progress documentation site: the default is a closed loopback port.
    OXABL_DOCS_API_URL: "http://127.0.0.1:9",
    ...env,
  });
  requireLoopbackApi(launchEnv.OXABL_UPDATE_API_URL);
  const app = await _electron.launch({
    executablePath: exe,
    args: [
      "--user-data-dir", profile.userData,
      "--extensions-dir", profile.extensions,
      ...sharedArgs(profile),
      ...profileArgs(named),
      ...(untrusted ? [] : ["--disable-workspace-trust"]),
      ...(devExtension ? [`--extensionDevelopmentPath=${devExtension}`] : []),
      "--skip-welcome",
      "--skip-release-notes",
      "--disable-gpu",
      "--no-sandbox",
      "--password-store=basic",
      target,
      ...open.map((f) => path.join(profile.workspace, f)),
    ],
    env: launchEnv,
    timeout: 90_000,
  });
  const proc = app.process();
  const close = async () => {
    const closed = app.close().catch(() => {});
    const timer = new Promise((r) => setTimeout(r, 20_000, "timeout"));
    if ((await Promise.race([closed, timer])) === "timeout") proc.kill("SIGKILL");
    // Child processes of a killed VS Code may outlive it; make sure it is gone.
    if (proc.exitCode === null) {
      await new Promise((r) => {
        proc.once("exit", r);
        setTimeout(r, 5_000);
      });
    }
  };
  const page = await app.firstWindow();
  await page.setViewportSize({ width: 1280, height: 900 }).catch(() => {});
  await page.waitForSelector(".monaco-workbench", { timeout: 60_000 });
  return { app, page, close };
}
