// Binary discovery for the oxabl language server (KTD4).
//
// This module is deliberately free of any `vscode` import so the discovery
// logic is a pure function testable under vitest without an extension host.
// `extension.ts` reads the VS Code settings/environment and passes them in.

import * as fs from "node:fs";
import * as os from "node:os";
import * as path from "node:path";

/** Inputs to discovery — everything that would otherwise touch global state. */
export interface DiscoveryEnv {
  /** The `oxabl.server.path` setting, verbatim (may be undefined/blank). */
  configuredPath?: string;
  /** The binary inside the extension (`bundledBinaryPath`), tried after the setting. */
  bundledPath?: string;
  /** The default install path (`defaultInstallPath`), tried after the bundled binary and before `PATH`. */
  installPath?: string;
  /** Directories from `PATH`, in search order. */
  pathDirs: string[];
  /** Existence probe (injected so tests need no real filesystem). */
  fileExists?: (p: string) => boolean;
  /** Platform string; defaults to the host's. Controls executable names. */
  platform?: NodeJS.Platform;
}

/** Where a binary was found. */
export type BinarySource = "setting" | "bundled" | "install" | "path";

/** Result of resolving the server binary. */
export type DiscoveryResult =
  | { kind: "found"; command: string; source: BinarySource }
  | { kind: "not-found" };

/** Executable candidate names for the current platform. */
export function serverCandidateNames(platform: NodeJS.Platform = process.platform): string[] {
  return platform === "win32"
    ? ["oxabl.exe", "oxabl.cmd", "oxabl.bat", "oxabl"]
    : ["oxabl"];
}

/** Split a raw `PATH` value into directories for the given platform. */
export function splitPath(rawPath: string | undefined, platform: NodeJS.Platform = process.platform): string[] {
  if (!rawPath) {
    return [];
  }
  const sep = platform === "win32" ? ";" : ":";
  return rawPath.split(sep).filter((d) => d.length > 0);
}

/**
 * Resolve the `oxabl` binary. Precedence (KTD4, and the bundled binary of a
 * platform-specific VSIX):
 *   1. `oxabl.server.path` setting, when set to a non-blank value — trusted
 *      verbatim (highest precedence); a bad path surfaces at spawn time (R8).
 *   2. The binary bundled in the extension, `<extension>/server/oxabl[.exe]`.
 *   3. The default install path (see `defaultInstallPath`).
 *   4. `oxabl` discovered on `PATH`.
 *   5. Nothing found — the caller surfaces an actionable error (R8).
 */
export function resolveServerBinary(env: DiscoveryEnv): DiscoveryResult {
  const platform = env.platform ?? process.platform;
  const fileExists = env.fileExists ?? ((p: string) => fs.existsSync(p));

  const configured = env.configuredPath?.trim();
  if (configured) {
    return { kind: "found", command: configured, source: "setting" };
  }

  if (env.bundledPath && fileExists(env.bundledPath)) {
    return { kind: "found", command: env.bundledPath, source: "bundled" };
  }

  if (env.installPath && fileExists(env.installPath)) {
    return { kind: "found", command: env.installPath, source: "install" };
  }

  const candidates = serverCandidateNames(platform);
  for (const dir of env.pathDirs) {
    for (const name of candidates) {
      if (fileExists(path.join(dir, name))) {
        return { kind: "found", command: path.join(dir, name), source: "path" };
      }
    }
  }

  return { kind: "not-found" };
}

/** The path module of `platform`, so a Windows path is built right on any host. */
function pathFor(platform: NodeJS.Platform): path.PlatformPath {
  return platform === "win32" ? path.win32 : path.posix;
}

/** The name of the executable on `platform`. */
export function executableName(platform: NodeJS.Platform = process.platform): string {
  return platform === "win32" ? "oxabl.exe" : "oxabl";
}

/** `<extension>/server/oxabl` (`oxabl.exe` on Windows): where a platform-specific VSIX puts its binary. */
export function bundledBinaryPath(extensionPath: string, platform: NodeJS.Platform = process.platform): string {
  return pathFor(platform).join(extensionPath, "server", executableName(platform));
}

/**
 * Where the installer and the extension put `oxabl`:
 * `${OXABL_INSTALL_DIR:-$HOME/.local/bin}`, and on Windows
 * `${OXABL_INSTALL_DIR:-%LOCALAPPDATA%\oxabl\bin}` (`scripts/install.ps1`).
 */
export function defaultInstallDir(
  env: NodeJS.ProcessEnv = process.env,
  home: string = os.homedir(),
  platform: NodeJS.Platform = process.platform,
): string {
  if (env.OXABL_INSTALL_DIR) {
    return env.OXABL_INSTALL_DIR;
  }
  if (platform === "win32") {
    return path.win32.join(env.LOCALAPPDATA || path.win32.join(home, "AppData", "Local"), "oxabl", "bin");
  }
  return path.posix.join(home, ".local", "bin");
}

export function defaultInstallPath(
  env?: NodeJS.ProcessEnv,
  home?: string,
  platform: NodeJS.Platform = process.platform,
): string {
  return pathFor(platform).join(defaultInstallDir(env, home, platform), executableName(platform));
}

/** The file operations `prepareBundledBinary` needs, injected so a test needs no real file mode. */
export interface ModeOps {
  isExecutable: (file: string) => boolean;
  makeExecutable: (file: string) => void;
}

const REAL_MODE_OPS: ModeOps = {
  isExecutable: (file) => {
    try {
      fs.accessSync(file, fs.constants.X_OK);
      return true;
    } catch {
      return false;
    }
  },
  makeExecutable: (file) => fs.chmodSync(file, 0o755),
};

export type PrepareResult = { ok: true } | { ok: false; reason: string };

/**
 * A VSIX unpack can lose the executable bit of the bundled binary. On Unix,
 * restore it, and check that it holds. A failure is an error with a reason,
 * never a silent pass: the caller must not start a file that cannot run. On
 * Windows nothing is needed.
 */
export function prepareBundledBinary(
  file: string,
  platform: NodeJS.Platform = process.platform,
  ops: ModeOps = REAL_MODE_OPS,
): PrepareResult {
  if (platform === "win32" || ops.isExecutable(file)) {
    return { ok: true };
  }
  try {
    ops.makeExecutable(file);
  } catch (err) {
    return {
      ok: false,
      reason: `the bundled oxabl ${file} is not executable and chmod failed: ${err instanceof Error ? err.message : err}`,
    };
  }
  return ops.isExecutable(file)
    ? { ok: true }
    : { ok: false, reason: `the bundled oxabl ${file} is still not executable after chmod` };
}

/**
 * The bundled binary ships with the extension version, so a Marketplace or
 * VSIX update of the extension replaces it. Nothing else updates it: the
 * extension never installs over it and never offers to.
 */
export function updatesWithExtension(source: BinarySource): boolean {
  return source === "bundled";
}

export const BUNDLED_UPDATE_MESSAGE =
  "oxabl: the CLI is bundled with the oxabl extension and updates with the extension itself. " +
  "Update the extension to get a newer CLI.";
