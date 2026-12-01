// What the debugger integration needs besides VS Code: the launch configuration that
// `oxabl run --print-command --json` gives for `oxabl debug-adapter`, the checks of a
// configuration, and the text and the key of the approval that the first launch of a command asks.
//
// Like `runModel.ts`, this module is free of any `vscode` import.

import * as crypto from "node:crypto";
import * as path from "node:path";

import { commandLine, notRunnable, visible, type Launch } from "./runModel";

/** A configuration of `launch.json`, as VS Code gives it to the provider. */
export type DebugConfig = Record<string, unknown>;

/**
 * The program that `oxabl run` is asked for when the person starts a class. The adapter
 * replaces the program word of the command with its wrapper, so the name is never run.
 */
export const PLACEHOLDER_PROGRAM = "oxabl-debug.p";

/** Where the command of a debug session comes from: the text that the approval shows. */
export type CommandSource = "oxabl.toml" | "launch.json";

/** What a launch configuration starts. */
export type Target = { program: string } | { class: string };

const isString = (value: unknown): value is string => typeof value === "string";
const isStrings = (value: unknown): value is string[] => Array.isArray(value) && value.every(isString);
const isStringMap = (value: unknown): value is Record<string, string> =>
  typeof value === "object" && value !== null && !Array.isArray(value) && Object.values(value).every(isString);

/** A file that cannot start a debug session, with the reason; `undefined` for any other. */
export function notDebuggable(file: string): string | undefined {
  if (/\.cls$/i.test(file)) {
    return "a class does not start on its own. Debug a procedure that creates it, or set `class` in a launch configuration.";
  }
  return notRunnable(file);
}

/**
 * Why a configuration cannot be used, or `undefined`. The checks cover what the extension itself reads
 * (the command that it shows and hashes); the adapter checks every field again.
 */
export function checkConfig(config: DebugConfig): string | undefined {
  const fields: [string, (value: unknown) => boolean, string][] = [
    ["command", isStrings, "a list of words"],
    ["env", isStringMap, "a table of text values"],
    ["propath", isStrings, "a list of directories"],
    ["terminateCommand", isStrings, "a list of words"],
    ["cwd", isString, "a directory"],
    ["root", isString, "a directory"],
    ["wrapperPath", isString, "a file name"],
    ["wrapperAvmPath", isString, "a file name"],
    ["host", isString, "a host name"],
  ];
  for (const [name, valid, expected] of fields) {
    if (config[name] !== undefined && !valid(config[name])) {
      return `"${name}" of the launch configuration must be ${expected}.`;
    }
  }
  if (Array.isArray(config.command) && config.command.length === 0) {
    return '"command" of the launch configuration is empty.';
  }
  if (config.request === "attach") {
    const port = config.port;
    if (typeof port !== "number" || !Number.isInteger(port) || port < 1 || port > 65535) {
      return 'an attach configuration needs "port", the number that -debugReady gave the AVM.';
    }
  }
  return undefined;
}

/** The program or the class that a launch configuration starts, or why it has none. */
export function targetOf(config: DebugConfig): Target | { error: string } {
  const program = isString(config.program) && config.program !== "" ? config.program : undefined;
  const klass = isString(config.class) && config.class !== "" ? config.class : undefined;
  if (program !== undefined && klass !== undefined) {
    return { error: 'a launch configuration names a "program" or a "class", not both.' };
  }
  if (program !== undefined) {
    return { program };
  }
  if (klass !== undefined) {
    return { class: klass };
  }
  return { error: 'a launch configuration needs a "program" (a procedure) or a "class".' };
}

/** `${file}` is substituted by VS Code before this runs, so a program is a path or a name on the PROPATH. */
export function programFile(program: string, folder: string | undefined): string {
  return path.isAbsolute(program) || folder === undefined ? program : path.resolve(folder, program);
}

/** The words of a container command that run the AVM in a container, which the process environment does not reach. */
function isContainerExec(command: string[]): boolean {
  return ["docker", "podman"].includes(path.basename(command[0] ?? "")) && command[1] === "exec";
}

/**
 * The fields of a launch configuration that come from `launch`, the answer of
 * `oxabl run --print-command --json --mode batch`: the command with the wrapper where the program
 * was, the directory, the PROPATH, the variables that are not the PROPATH, and the program. A command
 * whose program word is not the one that `oxabl run` placed after `-p` gives an error: the adapter
 * cannot tell which word to replace.
 */
export function derivedFields(launch: Launch, target: Target): { fields: DebugConfig } | { error: string } {
  const at = launch.programAt.length === 1 ? launch.programAt[0] : undefined;
  if (at === undefined || at < 1 || launch.command[at - 1] !== "-p") {
    return {
      error:
        'oxabl run did not place the program after "-p" in this command (a [run].command with another form). Set "command" in the launch configuration, with {wrapper} where the program goes.',
    };
  }
  const command = launch.command.map((word, index) => (index === at ? "{wrapper}" : word));
  // The variables of the process stay on this machine when the AVM runs behind `docker exec`.
  if (isContainerExec(command) && launch.propath.length > 0) {
    command.splice(2, 0, "-e", "PROPATH={propath}");
  }
  const { PROPATH: _propath, ...env } = launch.env;
  const fields: DebugConfig = { command, cwd: launch.cwd, env, propath: launch.propath };
  if ("class" in target) {
    fields.class = target.class;
  } else if (launch.program === null) {
    return { error: "oxabl run gave no program name." };
  } else {
    fields.program = launch.program;
  }
  return { fields };
}

/**
 * The configuration of the person with the derived fields below it: a field that the person set wins,
 * except `program`, which the derivation replaced by the name that the AVM sees, and `env`, which adds.
 */
export function merge(config: DebugConfig, derived: DebugConfig): DebugConfig {
  const { program: _program, env, ...own } = config;
  const set = Object.fromEntries(Object.entries(own).filter(([, value]) => value !== undefined && value !== null));
  return { ...derived, ...set, env: { ...(derived.env as Record<string, string> | undefined), ...(isStringMap(env) ? env : {}) } };
}

/** The `-pf` files of a command, as paths on this machine: a relative path is read from `cwd`. */
export function parameterFilesOf(command: string[], cwd: string, root: string): string[] {
  const files: string[] = [];
  for (let at = 0; at + 1 < command.length; at++) {
    if (command[at] === "-pf") {
      const named = command[at + 1].replaceAll("{root}", root);
      files.push(path.resolve(cwd, named));
    }
  }
  return files;
}

/** The fields of the command that the approval covers. The PROPATH and the program are not part of it. */
function commandPart(config: DebugConfig) {
  return {
    command: config.command,
    env: config.env ?? {},
    cwd: config.cwd,
    root: config.root,
    wrapperPath: config.wrapperPath,
    wrapperAvmPath: config.wrapperAvmPath,
    terminateCommand: config.terminateCommand,
  };
}

/**
 * The key of an approval of a debug session: the command, the variables and the directory, the
 * places where the adapter writes and the terminate command, and the content of the `-pf` files.
 * The program is not part of it (the adapter adds it after the command), so the same command debugs
 * another program with no question. A key of a debug session never equals the key of a run: the
 * kind is part of it, and the command holds `{wrapper}`.
 */
export function debugApprovalKey(config: DebugConfig, fileHashes: string[] = []): string {
  return crypto.createHash("sha256").update(JSON.stringify({ kind: "debug", ...commandPart(config), files: fileHashes })).digest("hex");
}

/** The text of the question that the first launch of a command asks. */
export function debugApprovalText(root: string, config: DebugConfig, source: CommandSource): { message: string; detail: string } {
  const command = (config.command as string[] | undefined) ?? [];
  const env = (config.env as Record<string, string> | undefined) ?? {};
  const origin =
    source === "oxabl.toml"
      ? `the [build.workers] and [run] tables of the oxabl.toml of ${visible(root)}`
      : `the launch configuration of ${visible(root)}`;
  const terminate = Array.isArray(config.terminateCommand)
    ? `\n\nIf the debugger cannot stop the AVM, it also runs:\n${commandLine({ command: config.terminateCommand as string[], env: {} })}`
    : isContainerExec(command)
      ? "\n\nIf the debugger cannot stop the AVM, it runs `kill -KILL` in the container."
      : "";
  return {
    message: `Debug with this command from ${source}?`,
    detail:
      `It starts in ${visible(String(config.cwd ?? root))}. It comes from ${origin}, and runs with your rights. ` +
      "The debugger writes a wrapper program for {wrapper} and adds -debugReady <port> and -param <program> at the end.\n\n" +
      `${commandLine({ command, env })}${terminate}`,
  };
}

/** The configuration that F5 uses when the person has no `launch.json`. */
export const DEFAULT_CONFIG = { type: "oxabl", request: "launch", name: "Debug the current program", program: "${file}" } as const;

/** The message for an `oxabl` that has no `debug-adapter`. */
export const NO_ADAPTER = "this oxabl has no `oxabl debug-adapter`. Update oxabl.";
