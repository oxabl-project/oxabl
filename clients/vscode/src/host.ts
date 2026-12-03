// Which hosts can run a released oxabl binary.
//
// Like `server.ts`, this module is free of any `vscode` import. The caller
// passes `process.platform`, `process.arch` and `vscode.env.remoteName`.

export type HostClass =
  /** Linux x86_64 or Windows x86_64: a local window, WSL, SSH or a container. */
  | { kind: "supported" }
  /** A local Windows window with no released binary for its architecture: the binary runs in WSL. */
  | { kind: "windows"; arch: string }
  /** Any other platform or architecture: no binary is released for it. */
  | { kind: "unsupported"; platform: string; arch: string };

export interface HostInfo {
  platform: NodeJS.Platform;
  arch: string;
  remoteName?: string;
}

export function classifyHost(host: HostInfo): HostClass {
  if ((host.platform === "linux" || host.platform === "win32") && host.arch === "x64") {
    return { kind: "supported" };
  }
  if (host.platform === "win32" && !host.remoteName) {
    return { kind: "windows", arch: host.arch };
  }
  return { kind: "unsupported", platform: host.platform, arch: host.arch };
}

/** Whether the text of `/etc/os-release` names Alpine (`ID=alpine` or `ID="alpine"`; `ID_LIKE` does not count). */
export function isAlpine(osRelease: string | undefined): boolean {
  if (osRelease === undefined) {
    return false;
  }
  for (const line of osRelease.split(/\r?\n/)) {
    const m = /^ID=(?:"alpine"|'alpine'|alpine)\s*$/.exec(line);
    if (m) {
      return true;
    }
  }
  return false;
}

/**
 * The target of the platform-specific VSIX that carries a binary for this host
 * (`vsce package --target`), or `undefined` when none is released for it.
 * `osRelease` is the text of `/etc/os-release`, or `undefined` when it cannot
 * be read (that host is not Alpine). The caller reads the file once.
 */
export function vsixTarget(platform: NodeJS.Platform, arch: string, osRelease?: string): string | undefined {
  if (arch !== "x64") {
    return undefined;
  }
  if (platform === "linux") {
    return isAlpine(osRelease) ? "alpine-x64" : "linux-x64";
  }
  return platform === "win32" ? "win32-x64" : undefined;
}

/** The targets of the platform-specific VSIXs (`scripts/package-vsix.sh --target`). */
export const VSIX_TARGETS: readonly string[] = ["linux-x64", "alpine-x64", "win32-x64"];

/** The target that a platform VSIX records in `server/target`, or `undefined` when the text names none. */
export function parseTargetMarker(text: string | undefined): string | undefined {
  const target = text?.trim();
  return target !== undefined && VSIX_TARGETS.includes(target) ? target : undefined;
}

/**
 * The rule for the VSIX of an update (`TargetRule` in `update.ts`).
 * An install that carries a binary must keep it, so it requires the VSIX of
 * its own target: the one that its marker records, or, when the marker is
 * missing or unreadable, the host target. A host with no target and no marker
 * gives no rule. A universal install on a host that has a platform VSIX
 * prefers it. Any other host gets the universal VSIX.
 */
export function targetRuleFor(
  hostTarget: string | undefined,
  hasBundledBinary: boolean,
  marker: string | undefined,
): { require: string } | { prefer: string } | undefined {
  if (hasBundledBinary) {
    const target = parseTargetMarker(marker) ?? hostTarget;
    return target ? { require: target } : undefined;
  }
  return hostTarget ? { prefer: hostTarget } : undefined;
}

export const WSL_DOCS_URL = "https://github.com/oxabl-project/oxabl/tree/master/clients/vscode#windows-and-wsl";

const RELEASED = "Released oxabl binaries exist only for Linux x86_64 and Windows x86_64";

/** The message for a host that cannot install the binary. */
export function hostMessage(host: Exclude<HostClass, { kind: "supported" }>): string {
  if (host.kind === "windows") {
    return (
      `${RELEASED} (this is win32 ${host.arch}). ` +
      "Open this file in a window connected to WSL for ABL language features."
    );
  }
  return `${RELEASED} (this is ${host.platform} ${host.arch}). Run \`cargo install oxabl\` to build the CLI.`;
}
