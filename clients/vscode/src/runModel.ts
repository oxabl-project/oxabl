// What the run commands need besides VS Code: the command that `oxabl run
// --print-command --json` reports, its text for the person, the key of the
// approval that the first run of a command asks, and the script that keeps the
// output and shows the exit code in the terminal.
//
// Like `server.ts`, this module is free of any `vscode` import.

import * as crypto from "node:crypto";
import * as fs from "node:fs";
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
  /** The workspace root as the AVM sees it, when `oxabl.toml` sets one: the AVM runs in a container or on another machine. */
  workerRoot: string | null;
  /** The indexes in `command` of the program name, where `oxabl run` put it. */
  programAt: number[];
  /** The files that `-pf` names, on this host: what they hold is part of what runs. */
  parameterFiles: string[];
  /** What the person should know before the session starts. */
  warnings: string[];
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
  const { command, env, cwd, mode, program, tool, propath, worker_root, program_at, parameter_files, warnings } = value ?? {};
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
    workerRoot: typeof worker_root === "string" ? worker_root : null,
    programAt: Array.isArray(program_at) ? program_at.filter((at): at is number => Number.isInteger(at)) : [],
    parameterFiles: isStrings(parameter_files) ? parameter_files : [],
    warnings: isStrings(warnings) ? warnings : [],
  };
}

/**
 * A character that a person cannot see as what it is: the Unicode categories Cc, Cf, Zl and Zp, and the variation
 * selectors. `test/hidden-characters.json` keeps this in step with `is_hidden` in `crates/oxabl/src/run_cmd.rs`.
 */
const HIDDEN = /[\p{Cc}\p{Cf}\p{Zl}\p{Zp}\p{Variation_Selector}]/u;

/** `text` with each hidden character written out as a `$'...'` string writes it. */
function escapeHidden(text: string): string {
  let out = "";
  for (const char of text) {
    const code = char.codePointAt(0) as number;
    if (char === "\\") {
      out += "\\\\";
    } else if (char === "'") {
      out += "\\'";
    } else if (char === "\n") {
      out += "\\n";
    } else if (char === "\r") {
      out += "\\r";
    } else if (char === "\t") {
      out += "\\t";
    } else if (!HIDDEN.test(char)) {
      out += char;
    } else if (code < 0x80) {
      out += `\\x${code.toString(16).padStart(2, "0")}`;
    } else if (code <= 0xffff) {
      out += `\\u${code.toString(16).padStart(4, "0")}`;
    } else {
      out += `\\U${code.toString(16).padStart(8, "0")}`;
    }
  }
  return out;
}

/** `text` for a line of the dialog: hidden characters written out, nothing quoted. */
export function visible(text: string): string {
  return HIDDEN.test(text) ? escapeHidden(text) : text;
}

/** One word of a shell command line, quoted when it needs it, with hidden characters written out. */
function shellWord(word: string): string {
  if (/^[A-Za-z0-9_\-./:=,@%+]+$/.test(word)) {
    return word;
  }
  return HIDDEN.test(word) ? `$'${escapeHidden(word)}'` : `'${word.replace(/'/g, "'\\''")}'`;
}

function envWord(name: string, value: string): string {
  return /^[A-Za-z_][A-Za-z0-9_]*$/.test(name) ? `${name}=${shellWord(value)}` : shellWord(`${name}=${value}`);
}

/** The command as a person reads it: the variables it adds, then the program and its arguments. */
export function commandLine(launch: Pick<Launch, "command" | "env">): string {
  const env = Object.entries(launch.env).map(([name, value]) => envWord(name, value));
  return [...env, ...launch.command.map(shellWord)].join(" ");
}

/** The text of the question that the first run of a command asks. */
export function approvalText(root: string, launch: Launch): { message: string; detail: string } {
  return {
    message: "Run this command from oxabl.toml?",
    detail: `It starts in ${visible(launch.cwd)}. It comes from the [build.workers] and [run] tables of the oxabl.toml of ${visible(root)}, and runs with your rights.\n\n${commandLine(launch)}`,
  };
}

/** A hash of the content of each file, or a fixed word for a file that cannot be read. */
export async function hashFiles(files: string[]): Promise<string[]> {
  return Promise.all(
    files.map(async (file) => {
      try {
        return crypto.createHash("sha256").update(await fs.promises.readFile(file)).digest("hex");
      } catch {
        return "unreadable";
      }
    }),
  );
}

/**
 * The key of an approval: the command, the environment it adds and the
 * directory, and the content of the `-pf` files (`fileHashes`). The program
 * name is hidden only where `oxabl run` put it, so a change of the startup
 * procedure or of the program's file never asks again, and a name anywhere
 * else in the command is part of the key. The PROPATH is left out, because it
 * follows the project's directories.
 *
 * The key does not cover: the program that is started and the r-code the
 * session finds on the PROPATH, a `.pf` that another `.pf` names, what a bare
 * program word finds on the `PATH` when the command starts, and the
 * environment of VS Code itself.
 */
export function approvalKey(launch: Launch, fileHashes: string[] = []): string {
  const { PROPATH: _propath, ...env } = launch.env;
  const hidden = new Set(launch.programAt.filter((at) => at > 0));
  const command = launch.command.map((word, index) => (hidden.has(index) ? "{program}" : word));
  return crypto.createHash("sha256").update(JSON.stringify({ command, env, cwd: launch.cwd, files: fileHashes })).digest("hex");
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

/** The arguments of `oxabl run` for a program, the startup procedure (no file) or a tool. `mode` overrides `[run].mode`. */
export function runArgs(root: string, extra: string[], what: { file: string } | { tool: string } | undefined, mode?: string): string[] {
  const args = ["run", "--root", root, "--print-command", "--json", ...overlayArgs(extra)];
  if (mode) {
    args.push("--mode", mode);
  }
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
 * The script of the terminal on a Unix system: it runs the command, which
 * `sh -c` gets as its arguments (so no word is read by a shell), then says
 * the exit code and waits for Enter, so a short program keeps its output on
 * the screen.
 */
export const RUN_SCRIPT =
  '"$@"; code=$?; printf \'\\n[oxabl] exited with code %s. Press Enter to close the terminal.\\n\' "$code"; read -r _; exit "$code"';

/**
 * A word as a PowerShell single-quoted string. Only the quote needs a second
 * quote, and PowerShell reads the typographic single quotes as quotes too.
 */
export function powershellWord(word: string): string {
  return `'${word.replace(/['\u2018\u2019\u201a\u201b]/g, (quote) => quote + quote)}'`;
}

/**
 * The script of the terminal on Windows: the same as `RUN_SCRIPT`. The words
 * are string literals, so PowerShell reads none of them as code. A graphical
 * client (`prowin.exe`) does not block PowerShell, so a `gui` session pipes to
 * `Out-Null`, which waits for the process; the exit code is still the process's.
 */
export function windowsScript(launch: Pick<Launch, "command" | "mode">): string {
  const words = launch.command.map(powershellWord).join(" ");
  const wait = launch.mode === "gui" ? " | Out-Null" : "";
  return [
    "$code = 0",
    `try { & ${words}${wait}; $code = $LASTEXITCODE } catch { [Console]::Error.WriteLine($_.Exception.Message); $code = 1 }`,
    "if ($null -eq $code) { $code = 0 }",
    "Write-Host ''",
    'Write-Host "[oxabl] exited with code $code. Press Enter to close the terminal."',
    "[void][Console]::ReadLine()",
    "exit $code",
  ].join("\n");
}

/** The options of the terminal that runs `launch`. `platform` is the system of the window. */
export function terminalOptions(
  launch: Launch,
  name: string,
  platform: NodeJS.Platform = process.platform,
): { name: string; shellPath: string; shellArgs: string[]; cwd: string; env: Record<string, string> } {
  if (platform === "win32") {
    // `-EncodedCommand` is the script as base64 of UTF-16LE: no quoting of a command line reaches it.
    const script = Buffer.from(windowsScript(launch), "utf16le").toString("base64");
    return { name, shellPath: "powershell.exe", shellArgs: ["-NoLogo", "-NoProfile", "-EncodedCommand", script], cwd: launch.cwd, env: launch.env };
  }
  return {
    name,
    shellPath: "/bin/sh",
    shellArgs: ["-c", RUN_SCRIPT, "oxabl-run", ...launch.command],
    cwd: launch.cwd,
    env: launch.env,
  };
}
