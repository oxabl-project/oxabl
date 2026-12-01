// What the run commands need besides VS Code: the command that `oxabl run
// --print-command --json` reports, its text for the person, the key of the
// approval that the first run of a command asks, and the script that keeps the
// output and shows the exit code in the terminal.
//
// Like `server.ts`, this module is free of any `vscode` import.

import * as crypto from "node:crypto";
import * as path from "node:path";

/** The command of a session, as `oxabl run --print-command --json` reports it. */
export interface Launch {
  command: string[];
  /** The variables the session adds to the environment. */
  env: Record<string, string>;
  cwd: string;
  mode: string;
  /** The procedure the session starts, as the runtime finds it. */
  program: string | null;
  tool: string | null;
  propath: string[];
}

const isStrings = (value: unknown): value is string[] => Array.isArray(value) && value.every((item) => typeof item === "string");

function isStringMap(value: unknown): value is Record<string, string> {
  return typeof value === "object" && value !== null && !Array.isArray(value) && Object.values(value).every((item) => typeof item === "string");
}

/** The launch in `stdout`, or `undefined` for any other shape. */
export function parseLaunch(stdout: string): Launch | undefined {
  let value: Record<string, unknown>;
  try {
    value = JSON.parse(stdout.trim()) as Record<string, unknown>;
  } catch {
    return undefined;
  }
  const { command, env, cwd, mode, program, tool, propath } = value ?? {};
  if (!isStrings(command) || command.length === 0 || !isStringMap(env) || typeof cwd !== "string" || typeof mode !== "string" || !isStrings(propath)) {
    return undefined;
  }
  return {
    command,
    env,
    cwd,
    mode,
    program: typeof program === "string" ? program : null,
    tool: typeof tool === "string" ? tool : null,
    propath,
  };
}

/** One word of a shell command line, quoted when it needs it. */
function shellWord(word: string): string {
  return /^[A-Za-z0-9_\-./:=,@%+]+$/.test(word) ? word : `'${word.replace(/'/g, "'\\''")}'`;
}

/** The command as a person reads it: the variables it adds, then the program and its arguments. */
export function commandLine(launch: Launch): string {
  const env = Object.entries(launch.env).map(([name, value]) => `${name}=${shellWord(value)}`);
  return [...env, ...launch.command.map(shellWord)].join(" ");
}

/** The text of the question that the first run of a command asks. */
export function approvalText(root: string, launch: Launch): { message: string; detail: string } {
  return {
    message: "Run this command from oxabl.toml?",
    detail: `It starts in ${launch.cwd}. It comes from the [build.workers] and [run] tables of the oxabl.toml of ${root}, and runs with your rights.\n\n${commandLine(launch)}`,
  };
}

/**
 * The key of an approval: the command and the environment it adds, without
 * what changes with the program or the project's own directories (the program
 * name, the PROPATH). A change of the command, of the variables or of the
 * directory asks again.
 */
export function approvalKey(launch: Launch): string {
  const { PROPATH: _propath, ...env } = launch.env;
  const command = launch.command.map((word) => (launch.program !== null && word === launch.program ? "{program}" : word));
  return crypto.createHash("sha256").update(JSON.stringify({ command, env, cwd: launch.cwd })).digest("hex");
}

/**
 * The nearest directory at or above `file` that holds an `oxabl.toml`, as
 * `oxabl run` finds its root, or `undefined`.
 */
export function findProjectRoot(file: string, hasConfig: (dir: string) => boolean): string | undefined {
  let dir = path.dirname(file);
  for (;;) {
    if (hasConfig(dir)) {
      return dir;
    }
    const parent = path.dirname(dir);
    if (parent === dir) {
      return undefined;
    }
    dir = parent;
  }
}

/** The `--config-overlay` of the arguments of `oxabl.build.args`, in both spellings, for `oxabl run`. */
export function overlayArgs(extra: string[]): string[] {
  const kept: string[] = [];
  for (let at = 0; at < extra.length; at++) {
    if (extra[at] === "--config-overlay" && at + 1 < extra.length) {
      kept.push("--config-overlay", extra[at + 1]);
      at++;
    } else if (extra[at].startsWith("--config-overlay=")) {
      kept.push(extra[at]);
    }
  }
  return kept;
}

/** The arguments of `oxabl run` for a program, the startup procedure (no file) or a tool. */
export function runArgs(root: string, extra: string[], what: { file: string } | { tool: string } | undefined): string[] {
  const args = ["run", "--root", root, "--print-command", "--json", ...overlayArgs(extra)];
  if (what && "tool" in what) {
    args.push("--tool", what.tool);
  } else if (what) {
    args.push("--", what.file);
  }
  return args;
}

/** The message for a failed `oxabl run`: the line that the binary printed, with no `error:` prefix. */
export function launchError(message: string): string {
  const line = message.replace(/^error:\s*/i, "").trim();
  if (/unrecognized subcommand 'run'/.test(line)) {
    return "this oxabl has no `oxabl run`. Update oxabl.";
  }
  return line === "" ? "oxabl run failed with no message" : line;
}

/** A file that cannot start a session, with the reason; `undefined` for any other. */
export function notRunnable(file: string): string | undefined {
  return /\.i$/i.test(file) ? "an include file does not run on its own. Open a procedure." : undefined;
}

/**
 * The script of the terminal: it runs the command, which `sh -c` gets as its
 * arguments (so no word is read by a shell), then says the exit code and
 * waits for Enter, so a short program keeps its output on the screen.
 */
export const RUN_SCRIPT =
  '"$@"; code=$?; printf \'\\n[oxabl] exited with code %s. Press Enter to close the terminal.\\n\' "$code"; read -r _; exit "$code"';

/** The options of the terminal that runs `launch`. */
export function terminalOptions(launch: Launch, name: string): { name: string; shellPath: string; shellArgs: string[]; cwd: string; env: Record<string, string> } {
  return {
    name,
    shellPath: "/bin/sh",
    shellArgs: ["-c", RUN_SCRIPT, "oxabl-run", ...launch.command],
    cwd: launch.cwd,
    env: launch.env,
  };
}
