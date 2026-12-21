// The command `oxabl: Initialize Project`: run `oxabl init` with the resolved
// binary to create `oxabl.toml` for a workspace folder.
//
// Like `skill.ts` and `server.ts`, this module is free of any `vscode` import.

import * as path from "node:path";

import { runCli } from "./cli";

const INIT_TIMEOUT_MS = 30_000;

export type InitResult =
  | {
      ok: true;
      configPath: string;
      /** One-line outcome printed on stdout (`created ...` or `replaced ...`). */
      outcome: string;
      /** Report lines printed on stderr (`source:`, `imported:`, `warning:`, `note:`, ...). */
      lines: string[];
      /** Number of `warning:` lines in `lines`. */
      warnings: number;
    }
  | {
      ok: false;
      kind: "exists";
      configPath: string;
      message: string;
    }
  | {
      ok: false;
      kind: "too-old" | "error";
      message: string;
    };

export interface InitOptions {
  /** Replace an existing `oxabl.toml` (`--force`). */
  force?: boolean;
}

/** Arguments for `oxabl init` targeting `dir`. `--` guards folder names starting with `-`. */
export function initArgs(dir: string, options?: InitOptions): string[] {
  const args = ["init"];
  if (options?.force) {
    args.push("--force");
  }
  args.push("--", dir);
  return args;
}

/** Run `oxabl init` for `dir` with `binary`; never throws. */
export async function initProject(binary: string, dir: string, options?: InitOptions): Promise<InitResult> {
  const configPath = path.join(dir, "oxabl.toml");
  try {
    const out = await runCli(binary, initArgs(dir, options), INIT_TIMEOUT_MS);
    const lines = out.stderr
      .split(/\r?\n/)
      .map((line) => line.trimEnd())
      .filter((line) => line.trim() !== "");
    const outcome = out.stdout.trim() || `${options?.force ? "replaced" : "created"} ${configPath}`;
    const warnings = lines.filter((line) => line.startsWith("warning:")).length;
    return { ok: true, configPath, outcome, lines, warnings };
  } catch (err) {
    const message = err instanceof Error ? err.message : String(err);
    if (/unrecognized subcommand/.test(message)) {
      return {
        ok: false,
        kind: "too-old",
        message: `${binary} is too old for \`oxabl init\`. Run "oxabl: Install or Update the CLI".`,
      };
    }
    if (!options?.force && /exists; pass --force/.test(message)) {
      return { ok: false, kind: "exists", configPath, message };
    }
    return { ok: false, kind: "error", message };
  }
}

/** Short notification message for a successful `oxabl init`. */
export function initSummary(result: Extract<InitResult, { ok: true }>): string {
  const source = result.lines
    .find((line) => line.startsWith("source:"))
    ?.slice("source:".length)
    .trim();
  const action = result.outcome.startsWith("replaced") ? "Replaced" : "Created";
  const fromPart = source ? ` (${source})` : "";
  const warnPart =
    result.warnings === 0
      ? ""
      : ` with ${result.warnings} ${result.warnings === 1 ? "warning" : "warnings"}`;
  return `oxabl: ${action} oxabl.toml${fromPart}${warnPart}.`;
}
