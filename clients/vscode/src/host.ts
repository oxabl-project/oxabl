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

/**
 * The target of the platform-specific VSIX that carries a binary for this host
 * (`vsce package --target`), or `undefined` when none is released for it.
 */
export function vsixTarget(platform: NodeJS.Platform, arch: string): string | undefined {
  if (arch !== "x64") {
    return undefined;
  }
  return platform === "linux" ? "linux-x64" : platform === "win32" ? "win32-x64" : undefined;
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
