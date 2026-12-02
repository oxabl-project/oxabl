// The decisions about which `oxabl` binary the editor runs, which one the
// extension updates and which notices it shows. Pure functions: the `vscode`
// calls are in `binary.ts`.
//
// Like `server.ts`, this module is free of any `vscode` import.

/** `[major, minor, patch]` of `X.Y.Z`, or `undefined` for any other text. */
export function parseVersion(version: string | undefined): [number, number, number] | undefined {
  const match = version === undefined ? null : /^(\d+)\.(\d+)\.(\d+)$/.exec(version.trim());
  return match ? [Number(match[1]), Number(match[2]), Number(match[3])] : undefined;
}

/** Negative, zero or positive as `a` is older than, equal to or newer than `b`; `undefined` when one is not `X.Y.Z`. */
export function compareVersions(a: string | undefined, b: string | undefined): number | undefined {
  const x = parseVersion(a);
  const y = parseVersion(b);
  if (!x || !y) {
    return undefined;
  }
  return x[0] - y[0] || x[1] - y[1] || x[2] - y[2];
}

/**
 * Whether the editor runs the managed binary instead of the bundled one: only
 * when both versions are known and the managed one is not older. A managed
 * version that cannot be read, or a bundled version that cannot be read, gives
 * the bundled binary: it is what the extension shipped.
 */
export function managedIsPreferred(managedVersion: string | undefined, bundledVersion: string | undefined): boolean {
  const order = compareVersions(managedVersion, bundledVersion);
  return order !== undefined && order >= 0;
}

/** What the extension updates or installs over, and what it never does. */
export interface UpdateTargetInput {
  /** The extension carries a binary (a platform VSIX). */
  bundled: boolean;
  /** The binary that the install record names, when it exists. */
  managedPath?: string;
  /** The binary the editor resolved, and whether the record names it. */
  resolved?: { command: string; managed: boolean };
}

/**
 * The one binary that the CLI update check may write: the binary of the install
 * record. With a bundled binary the record names it whatever the editor runs.
 * Without one, the resolved binary is checked when the record names it, as
 * before. Never any other path.
 */
export function cliUpdateTarget(input: UpdateTargetInput): string | undefined {
  if (input.bundled) {
    return input.managedPath;
  }
  return input.resolved?.managed ? input.resolved.command : undefined;
}

/** What **oxabl: Install or Update the CLI** does. */
export type CliAction =
  | { kind: "update"; path: string }
  | { kind: "install" }
  | { kind: "refuse"; path: string };

export interface CliActionInput extends UpdateTargetInput {
  /** A file exists at the default install path. */
  installPathExists: boolean;
  installPath: string;
}

/**
 * Update a managed binary, install into the default path when nothing is
 * there, and refuse to write a file that the record does not name.
 */
export function cliAction(input: CliActionInput): CliAction {
  const target = cliUpdateTarget(input);
  if (target) {
    return { kind: "update", path: target };
  }
  if (input.bundled) {
    return input.installPathExists ? { kind: "refuse", path: input.installPath } : { kind: "install" };
  }
  return input.resolved ? { kind: "refuse", path: input.resolved.command } : { kind: "install" };
}

export type UpdateMode = "auto" | "notify" | "off";

/** The `oxabl.updates` mode as `updates.ts` reads it: without VS Code's own extension auto-update, `auto` becomes `notify`. */
export function effectiveMode(configured: string | undefined, extensionsAutoUpdate: unknown): UpdateMode {
  const mode: UpdateMode = configured === "notify" || configured === "off" ? configured : "auto";
  return mode === "auto" && extensionsAutoUpdate === false ? "notify" : mode;
}

export type NoticeKind = "older-managed" | "unmanaged" | "declined";

export interface Notice {
  kind: NoticeKind;
  text: string;
  /** Buttons in order; the person's answer comes back as one of these. */
  buttons: string[];
}

export const DONT_SHOW_AGAIN = "Don't Show Again";
export const UPDATE_BUTTON = "Update";
export const KEEP_BUTTON = "Keep";

/** The button that opens `oxabl.server.path` for `path`. */
export function useInEditorButton(path: string): string {
  return `Use ${path} in the Editor`;
}

export interface NoticeInput {
  /** The extension carries a binary that the editor runs (the choice is `bundled`). */
  bundledInUse: boolean;
  bundledVersion?: string;
  /** The managed binary that exists, with its version when it could be read. */
  managed?: { path: string; version?: string };
  /** The first binary that the order without the bundled binary would run, when the record does not name it. */
  unmanaged?: { path: string; version?: string };
  mode: UpdateMode;
  /** The person declined the CLI install earlier. */
  declinedCli: boolean;
  /** Kinds already shown for this extensions folder. */
  shown: ReadonlySet<NoticeKind>;
  /** Kinds the person muted with Don't Show Again. */
  muted: ReadonlySet<NoticeKind>;
}

/** Which notices to show now, in order. Each kind shows at most once for a folder and never after Don't Show Again. */
export function decideNotices(input: NoticeInput): Notice[] {
  if (!input.bundledInUse) {
    return [];
  }
  const out: Notice[] = [];
  const bundled = input.bundledVersion ?? "unknown";
  const { managed, unmanaged } = input;
  const order = compareVersions(managed?.version, input.bundledVersion);
  if (managed && order !== undefined && order < 0 && input.mode !== "auto") {
    out.push({
      kind: "older-managed",
      text:
        `oxabl ${managed.version} at ${managed.path} is older than the oxabl ${bundled} that the extension carries. ` +
        `The editor uses ${bundled}. Update the CLI so that the terminal and agents run the same version.`,
      buttons: [UPDATE_BUTTON, DONT_SHOW_AGAIN],
    });
  }
  if (unmanaged && (unmanaged.version === undefined || unmanaged.version !== input.bundledVersion)) {
    out.push({
      kind: "unmanaged",
      text:
        `The editor now uses the oxabl ${bundled} that the extension carries. ` +
        `${unmanaged.path} (oxabl ${unmanaged.version ?? "version unknown"}) is not used by the editor. ` +
        "If you or an agent run it on this folder while the editor is open (oxabl mcp, oxabl build), " +
        "the two stop each other's daemon and each build analyses the project again.",
      buttons: [useInEditorButton(unmanaged.path), KEEP_BUTTON, DONT_SHOW_AGAIN],
    });
  }
  if (input.declinedCli) {
    out.push({
      kind: "declined",
      text:
        "The oxabl extension now carries the oxabl CLI. Language features are on. " +
        "`oxabl.enable` and `oxabl.build.enable` turn them off.",
      buttons: [],
    });
  }
  return out.filter((notice) => !input.shown.has(notice.kind) && !input.muted.has(notice.kind));
}
