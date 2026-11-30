// Calls to the `oxabl` binary that the extension makes besides the language
// server and the build itself: its version, its capabilities and the
// effective build configuration of a root.
//
// Like `server.ts`, this module is free of any `vscode` import.

import * as cp from "node:child_process";
import * as path from "node:path";

export interface CliOutput {
  stdout: string;
  stderr: string;
}

/** Run `binary args` and resolve with its output; a non-zero exit or a timeout rejects. */
export function runCli(binary: string, args: string[], timeoutMs: number): Promise<CliOutput> {
  return new Promise((resolve, reject) => {
    cp.execFile(binary, args, { timeout: timeoutMs, maxBuffer: 4 * 1024 * 1024 }, (err, stdout, stderr) => {
      if (err) {
        reject(new Error(stderr.trim().split("\n")[0] || err.message));
      } else {
        resolve({ stdout, stderr });
      }
    });
  });
}

/** `X.Y.Z` from the output `oxabl X.Y.Z` of `oxabl --version`. */
export function parseVersionOutput(out: string): string | undefined {
  return /^oxabl (\d+\.\d+\.\d+)\s*$/m.exec(out)?.[1];
}

/** The version of `binary`, or `undefined` when it does not answer (an old binary has no `--version`). */
export async function binaryVersion(binary: string): Promise<string | undefined> {
  try {
    return parseVersionOutput((await runCli(binary, ["--version"], 15_000)).stdout);
  } catch {
    return undefined;
  }
}

/** Whether `oxabl build` knows `--yield` (the capability the build loop needs). */
export async function supportsYield(binary: string): Promise<boolean> {
  try {
    return (await runCli(binary, ["build", "--help"], 15_000)).stdout.includes("--yield");
  } catch {
    return false;
  }
}

/** Whether `binary` has `oxabl self-update` (a binary from before it has not). */
export async function supportsSelfUpdate(binary: string): Promise<boolean> {
  try {
    await runCli(binary, ["self-update", "--help"], 15_000);
    return true;
  } catch {
    return false;
  }
}

/** The answer of `oxabl self-update --check --json`. */
export interface CliUpdateCheck {
  installed: string;
  latest: string;
  update: boolean;
  managed: boolean;
}

/** `stdout` of `oxabl self-update --check --json`, or `undefined` for any other shape. */
export function parseUpdateCheck(stdout: string): CliUpdateCheck | undefined {
  let value: Partial<Record<keyof CliUpdateCheck, unknown>>;
  try {
    value = JSON.parse(stdout.trim()) as typeof value;
  } catch {
    return undefined;
  }
  const { installed, latest, update, managed } = value ?? {};
  return typeof installed === "string" &&
    typeof latest === "string" &&
    typeof update === "boolean" &&
    typeof managed === "boolean"
    ? { installed, latest, update, managed }
    : undefined;
}

/** What the extension needs to know about a root. */
export interface RootConfig {
  /** Absolute directories whose changes never trigger a build. */
  ignore: string[];
}

function textValue(settings: Record<string, { value?: unknown } | undefined>, key: string): string | undefined {
  const value = settings[key]?.value;
  return typeof value === "string" && value !== "" ? value : undefined;
}

/**
 * The root's build setup from `oxabl build --print-config --json`, or
 * `undefined` when the root does not build: no worker command, or no place for
 * the r-code (`build.output`, or `build.rcode = "beside-source"`). An unknown
 * `build.rcode` does not build. With r-code beside the source, the build writes
 * into the source directories, so they are not on the ignore list; the watcher
 * takes no `.r` file as a build input (`roots.ts`).
 */
export function parsePrintConfig(stdout: string, root: string): RootConfig | undefined {
  let settings: Record<string, { value?: unknown } | undefined>;
  try {
    settings = (JSON.parse(stdout) as { settings?: typeof settings }).settings ?? {};
  } catch {
    return undefined;
  }
  const rcode = textValue(settings, "build.rcode") ?? "directory";
  const output = rcode === "directory" ? textValue(settings, "build.output") : undefined;
  const command = settings["build.workers.command"]?.value;
  if (!(output || rcode === "beside-source") || !Array.isArray(command) || command.length === 0) {
    return undefined;
  }
  const dirs = [
    output,
    textValue(settings, "build.state"),
    textValue(settings, "build.store"),
    textValue(settings, "build.outputs.xref"),
    textValue(settings, "build.outputs.debug_list"),
    textValue(settings, "build.outputs.listing"),
  ];
  return { ignore: dirs.flatMap((d) => (d ? [path.resolve(root, d)] : [])) };
}

/** The worker command that `oxabl build --print-config --json` reports, or `undefined` when none is configured. */
export function parseWorkerCommand(stdout: string): string[] | undefined {
  try {
    const command = ((JSON.parse(stdout) as { settings?: Record<string, { value?: unknown } | undefined> }).settings ?? {})[
      "build.workers.command"
    ]?.value;
    return Array.isArray(command) && command.length > 0 && command.every((part) => typeof part === "string") ? (command as string[]) : undefined;
  } catch {
    return undefined;
  }
}

/** The worker command of `root`'s configuration, or `undefined` when none is configured or the binary cannot say. */
export async function readWorkerCommand(binary: string, root: string, extraArgs: string[]): Promise<string[] | undefined> {
  try {
    const out = await runCli(binary, ["build", "--root", root, "--print-config", "--json", ...extraArgs], 30_000);
    return parseWorkerCommand(out.stdout);
  } catch {
    return undefined;
  }
}

/**
 * `RootConfig` of `root`, or no `config` when it does not build. `error` is
 * set when the binary could not read the configuration, for example a binary
 * older than a key of the `oxabl.toml`.
 */
export async function readRootConfig(
  binary: string,
  root: string,
  extraArgs: string[],
): Promise<{ config?: RootConfig; error?: string }> {
  try {
    const out = await runCli(binary, ["build", "--root", root, "--print-config", "--json", ...extraArgs], 30_000);
    return { config: parsePrintConfig(out.stdout, root) };
  } catch (err) {
    return { error: err instanceof Error ? err.message : String(err) };
  }
}
