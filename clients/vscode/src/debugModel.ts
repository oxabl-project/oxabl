// What the debugger integration needs besides VS Code: the launch configuration that
// `oxabl run --print-command --json` gives for `oxabl debug-adapter`, the checks of a
// configuration, and the text and the key of the approval that the first launch of a command asks.
//
// Like `runModel.ts`, this module is free of any `vscode` import.

import * as crypto from "node:crypto";
import * as fs from "node:fs";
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
  if (isString(config.cwd) && !path.isAbsolute(config.cwd)) {
    return '"cwd" of the launch configuration must be an absolute directory: a relative one is read from the directory of the editor, not of the adapter.';
  }
  if (isString(config.wrapperPath) && !path.isAbsolute(config.wrapperPath)) {
    return '"wrapperPath" of the launch configuration must be an absolute file name: a relative one is read from the directory of the adapter, which the question cannot show.';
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
 * cannot tell which word to replace. `propathWordAt` is the index of the `PROPATH={propath}` word
 * that the derivation added to a container command; no other word is that word.
 */
export function derivedFields(launch: Launch, target: Target): { fields: DebugConfig; propathWordAt?: number } | { error: string } {
  const at = launch.programAt.length === 1 ? launch.programAt[0] : undefined;
  if (at === undefined || at < 1 || launch.command[at - 1] !== "-p") {
    return {
      error:
        'oxabl run did not place the program after "-p" in this command (a [run].command with another form). Set "command" in the launch configuration, with {wrapper} where the program goes.',
    };
  }
  const command = launch.command.map((word, index) => (index === at ? "{wrapper}" : word));
  // The variables of the process stay on this machine when the AVM runs behind `docker exec`.
  let propathWordAt: number | undefined;
  if (isContainerExec(command) && launch.propath.length > 0) {
    command.splice(2, 0, "-e", "PROPATH={propath}");
    propathWordAt = 3;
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
  return propathWordAt === undefined ? { fields } : { fields, propathWordAt };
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
      const named = expandPlaceholders(command[at + 1], { wrapper: "{wrapper}", root, propath: "{propath}" });
      files.push(path.resolve(cwd, named));
    }
  }
  return files;
}

/**
 * True when a word other than `-pf` itself holds a `-pf` or sets `PROSTARTUP`: a shell string that
 * names a file that no hash covers.
 */
export function hasHiddenParameterFile(command: string[]): boolean {
  return command.some((word) => word !== "-pf" && (/(^|[\s;&|'"])-pf([\s=]|$)/.test(word) || /(^|[\s;&|'"])PROSTARTUP=/.test(word)));
}

/** At most this many levels of `-pf` inside `-pf`, and this many files, are read; more is unverified. */
export const MAX_PARAMETER_FILE_DEPTH = 8;
export const MAX_PARAMETER_FILES = 64;
/** A parameter file larger than this is not read. */
const MAX_PARAMETER_FILE_BYTES = 1 << 20;

/** The sentence for a file that no hash can cover. */
export const unreadableNote = (file: string): string => `The -pf file ${file} cannot be read on this machine, so a change of it is not seen.`;

/** The words of a parameter file: white space separates them, a quote groups, `#` starts a comment line. */
function parameterFileWords(text: string): string[] {
  const words: string[] = [];
  for (const line of text.split(/\r?\n/)) {
    if (/^\s*#/.test(line)) {
      continue;
    }
    for (const [, quoted, single, plain] of line.matchAll(/"([^"]*)"|'([^']*)'|(\S+)/g)) {
      words.push(quoted ?? single ?? plain);
    }
  }
  return words;
}

/** The `-pf` words of a parameter file as paths, read from `cwd`. */
export function nestedParameterFiles(text: string, cwd: string): string[] {
  const words = parameterFileWords(text);
  return words.flatMap((word, at) => (word === "-pf" && at + 1 < words.length ? [path.resolve(cwd, words[at + 1])] : []));
}

/**
 * Every parameter file that a launch reads: the files named by the command and by `PROSTARTUP`, and the
 * files that those name with `-pf`, down to `MAX_PARAMETER_FILE_DEPTH` levels and `MAX_PARAMETER_FILES`
 * files. `unverified` says what no hash covers: a file that cannot be read as a plain file of a
 * bounded size, and a limit that was reached. Such a launch asks at every start.
 */
export async function parameterFileClosure(
  start: string[],
  cwd: string,
  env: Record<string, string>,
): Promise<{ files: string[]; unverified: string[] }> {
  const files: string[] = [];
  const unverified: string[] = [];
  const seen = new Set<string>();
  let level = [...start, ...(env.PROSTARTUP === undefined || env.PROSTARTUP === "" ? [] : [path.resolve(cwd, env.PROSTARTUP)])];
  for (let depth = 0; level.length > 0; depth++) {
    const next: string[] = [];
    for (const file of level) {
      if (seen.has(file)) {
        continue;
      }
      if (seen.size >= MAX_PARAMETER_FILES) {
        unverified.push(`More than ${MAX_PARAMETER_FILES} -pf files: a change of ${file} is not seen.`);
        return { files, unverified };
      }
      seen.add(file);
      files.push(file);
      const text = await readSmallFile(file);
      if (text === undefined) {
        unverified.push(unreadableNote(file));
      } else if (depth + 1 >= MAX_PARAMETER_FILE_DEPTH) {
        if (nestedParameterFiles(text, cwd).length > 0) {
          unverified.push(`The -pf file ${file} names more -pf files than ${MAX_PARAMETER_FILE_DEPTH} levels deep: a change of them is not seen.`);
        }
      } else {
        next.push(...nestedParameterFiles(text, cwd));
      }
    }
    level = next;
  }
  return { files, unverified };
}

/** The text of a plain file of at most `MAX_PARAMETER_FILE_BYTES`, or `undefined`. */
async function readSmallFile(file: string): Promise<string | undefined> {
  try {
    const handle = await fs.promises.open(file, "r");
    try {
      const meta = await handle.stat();
      if (!meta.isFile() || meta.size > MAX_PARAMETER_FILE_BYTES) {
        return undefined;
      }
      return await handle.readFile("utf8");
    } finally {
      await handle.close();
    }
  } catch {
    return undefined;
  }
}

/** The values that the adapter puts in place of `{wrapper}`, `{root}` and `{propath}`. */
export interface Placeholders {
  wrapper: string;
  root: string;
  propath: string;
}

/** What the wrapper is called when the configuration names no path: the adapter makes a new file. */
export const TEMPORARY_WRAPPER = "(a new file in a private temporary directory)";

/**
 * Replaces the three placeholders in one pass, as the adapter does: a value is copied as it is and
 * never scanned again, so a `root` that holds `{propath}` stays text.
 */
export function expandPlaceholders(word: string, values: Placeholders): string {
  return word.replace(/\{(wrapper|root|propath)\}/g, (_, name: keyof Placeholders) => values[name]);
}

/** The values of the placeholders for a configuration, as the adapter computes them. */
export function placeholdersOf(config: DebugConfig, rootDefault: string): Placeholders {
  const cwd = isString(config.cwd) ? config.cwd : rootDefault;
  return {
    wrapper: String(config.wrapperAvmPath ?? config.wrapperPath ?? TEMPORARY_WRAPPER),
    root: String(config.root ?? cwd),
    propath: isStrings(config.propath) ? config.propath.join(",") : "",
  };
}

/** The environment of the AVM process: the variables, and the PROPATH of `propath`, which wins over a `PROPATH` of `env`. */
export function effectiveEnv(config: DebugConfig): Record<string, string> {
  const env: Record<string, string> = { ...(isStringMap(config.env) ? config.env : {}) };
  const propath = isStrings(config.propath) ? config.propath.join(",") : "";
  if (propath !== "") {
    env.PROPATH = propath;
  }
  return env;
}

/** The words of the command as the adapter starts them. */
export function expandedCommand(config: DebugConfig, rootDefault: string): string[] {
  const values = placeholdersOf(config, rootDefault);
  return ((config.command as string[] | undefined) ?? []).map((word) => expandPlaceholders(word, values));
}

/**
 * True when the PROPATH changes what runs: a command word holds `{propath}` (only the word at
 * `exceptAt`, which `derivedFields` added as `PROPATH={propath}`, is excepted: it is one argument
 * of `-e` and holds no shell text), the command is the person's own (`launch.json`), or `env`
 * names a PROPATH that `propath` overrides.
 */
function propathMatters(config: DebugConfig, source: CommandSource, exceptAt: number | undefined): boolean {
  const words = (config.command as string[] | undefined) ?? [];
  const inCommand = words.some((word, index) => word.includes("{propath}") && !(source === "oxabl.toml" && index === exceptAt && word === "PROPATH={propath}" && words[index - 1] === "-e"));
  const inEnv = isStringMap(config.env) && "PROPATH" in config.env;
  return source === "launch.json" || inCommand || inEnv;
}

/** The fields of the command that the approval covers. */
function commandPart(config: DebugConfig, source: CommandSource, exceptAt: number | undefined) {
  return {
    command: config.command,
    env: config.env ?? {},
    cwd: config.cwd,
    root: config.root,
    wrapperPath: config.wrapperPath,
    wrapperAvmPath: config.wrapperAvmPath,
    terminateCommand: config.terminateCommand,
    host: config.host,
    pathMappings: config.pathMappings,
    localRoot: config.localRoot,
    remoteRoot: config.remoteRoot,
    propath: propathMatters(config, source, exceptAt) ? (config.propath ?? []) : undefined,
  };
}

/**
 * The key of an approval of a debug session: the command, the variables and the directory, the
 * places where the adapter writes, the host it connects to, the path map (it changes the file that
 * the AVM runs for a `program`), the terminate command, the PROPATH
 * when it can change what runs, and the content of the `-pf` files. The program is not part of it
 * (the adapter adds it after the command), so the same command debugs another program with no
 * question. `propathWordAt` is the index that `derivedFields` gave. A key of a debug session never
 * equals the key of a run: the kind is part of it, and the command holds `{wrapper}`.
 */
export function debugApprovalKey(config: DebugConfig, source: CommandSource, fileHashes: string[] = [], propathWordAt?: number): string {
  return crypto.createHash("sha256").update(JSON.stringify({ kind: "debug", ...commandPart(config, source, propathWordAt), files: fileHashes })).digest("hex");
}

/**
 * The text of the question that the first launch of a command asks. It shows what runs: the command
 * with `{wrapper}`, `{root}` and `{propath}` replaced as the adapter replaces them, the variables
 * that the process gets, and each place that the adapter writes to or connects to. `unverified`
 * says why the approval holds for this launch only.
 */
export function debugApprovalText(root: string, config: DebugConfig, source: CommandSource, unverified: string[] = []): { message: string; detail: string } {
  const rawCommand = (config.command as string[] | undefined) ?? [];
  const command = expandedCommand(config, root);
  const values = placeholdersOf(config, root);
  const origin =
    source === "oxabl.toml"
      ? `the [build.workers] and [run] tables of the oxabl.toml of ${visible(root)}`
      : `the launch configuration of ${visible(root)}`;
  const terminate = Array.isArray(config.terminateCommand)
    ? `\n\nIf the debugger cannot stop the AVM, it also runs:\n${commandLine({ command: config.terminateCommand as string[], env: {} })}`
    : isContainerExec(rawCommand)
      ? "\n\nIf the debugger cannot stop the AVM, it runs `kill -KILL` in the container."
      : "";
  const pairs = Array.isArray(config.pathMappings) ? config.pathMappings : [];
  const mapped = [
    ...pairs.map((pair) => `${visible(String(pair?.localRoot))} -> ${visible(String(pair?.remoteRoot))}`),
    ...(config.localRoot !== undefined || config.remoteRoot !== undefined ? [`${visible(String(config.localRoot))} -> ${visible(String(config.remoteRoot))}`] : []),
  ];
  const lines = [
    `root (for {root}): ${visible(values.root)}`,
    `wrapperPath (where the debugger writes the wrapper program, on this machine): ${isString(config.wrapperPath) ? visible(config.wrapperPath) : TEMPORARY_WRAPPER}`,
    `wrapperAvmPath (the wrapper for {wrapper}, as the AVM sees it): ${visible(values.wrapper)}`,
    `propath (for {propath}): ${visible(values.propath)}`,
    `host (where the debugger connects): ${isString(config.host) ? visible(config.host) : "127.0.0.1"}`,
    ...(mapped.length === 0 ? [] : [`path map (this machine -> the AVM, which changes the program that runs): ${mapped.join("; ")}`]),
  ];
  const why = unverified.length === 0 ? "" : `\n\nIt asks again at every launch: ${unverified.map(visible).join(" ")}`;
  return {
    message: `Debug with this command from ${source}?`,
    detail:
      `It starts in ${visible(String(config.cwd ?? root))}. It comes from ${origin}, and runs with your rights. ` +
      "The debugger writes a wrapper program (it removes an existing file there only when that file is an old wrapper of its own) " +
      "and adds -debugReady <port> and -param <program> at the end.\n\n" +
      `${lines.join("\n")}\n\n${commandLine({ command, env: effectiveEnv(config) })}${terminate}${why}`,
  };
}

/** True for a host name that stays on this machine: no name that resolves elsewhere, no empty text. */
export function isLoopbackHost(host: string): boolean {
  const name = host.replace(/^\[(.*)\]$/, "$1").toLowerCase();
  const octets = name.match(/^127\.(\d{1,3})\.(\d{1,3})\.(\d{1,3})$/);
  return name === "localhost" || name === "::1" || (octets !== null && octets.slice(1).every((part) => Number(part) <= 255));
}

/** The host of an attach configuration, as the adapter reads it. */
export const attachHost = (config: DebugConfig): string => (isString(config.host) ? config.host : "127.0.0.1");

/** The key of an approval of an attach to a host that is not this machine: the host and the port. */
export function attachApprovalKey(config: DebugConfig): string {
  return crypto.createHash("sha256").update(JSON.stringify({ kind: "debug-attach", host: attachHost(config), port: config.port })).digest("hex");
}

/** The question for an attach to another machine: the debugger sends it the paths of your breakpoints and shows the source paths that it names. */
export function attachApprovalText(config: DebugConfig): { message: string; detail: string } {
  return {
    message: "Attach the debugger to another machine?",
    detail:
      `The debugger connects to ${visible(attachHost(config))} port ${visible(String(config.port))}. ` +
      "It sends the paths of your breakpoint files to that host, and shows the source paths that the host names. It starts no process on this machine.",
  };
}

/** The configuration that F5 uses when the person has no `launch.json`. */
export const DEFAULT_CONFIG = { type: "oxabl", request: "launch", name: "Debug the current program", program: "${file}" } as const;

/** The message for an `oxabl` that has no `debug-adapter`. */
export const NO_ADAPTER = "this oxabl has no `oxabl debug-adapter`. Update oxabl.";
