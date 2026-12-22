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
 * The program that `oxabl run` is asked for when the person starts a class or a method. The adapter
 * replaces the program word of the command with its wrapper, so the name is never run.
 */
export const PLACEHOLDER_PROGRAM = "oxabl-debug.p";

/** Where the command of a debug session comes from: the text that the approval shows. */
export type CommandSource = "oxabl.toml" | "launch.json";

/** The `pasoe` field of a launch configuration: the agent whose settings the AVM takes. */
export interface PasoeConfig {
  instance: string;
  application: string;
  avmInstance?: string;
  variables?: Record<string, string>;
  /** The SHA-256 of `openedge.properties` that the person approved: the adapter refuses a file that changed since. */
  expectSha256?: string;
  /** The `-pf` files of the agent that the person approved: the SHA-256 of each, or `null` for a file that was not read. The adapter refuses other files. */
  expectParameterFiles?: Record<string, string | null>;
}

/** What `oxabl debug-adapter --read-pasoe` read from the instance: the agent of one ABL application. */
export interface PasoeAgent {
  file: string;
  /** The SHA-256 of the file as the binary read it. */
  fileSha256: string;
  application: string;
  sessionManager: string;
  sections: { name: string; line: number }[];
  propath: string[];
  propathFrom: string;
  /** The words of `agentStartupParam`, with the value of `-P` hidden. */
  startupParameters: string[];
  startupFrom: string | null;
  parameterFiles: { path: string; readable: boolean; why?: string; sha256?: string }[];
  connections: { text: string; source: string }[];
  variables: { name: string; value: string; from: string }[];
  workDir: string | null;
  notes: string[];
}

/** What a launch configuration starts; a `method` makes `program` the `.cls` file of the class that has it. */
export type Target = { program: string; method?: string } | { class: string };

const isString = (value: unknown): value is string => typeof value === "string";
const isStrings = (value: unknown): value is string[] => Array.isArray(value) && value.every(isString);
const isStringMap = (value: unknown): value is Record<string, string> =>
  typeof value === "object" && value !== null && !Array.isArray(value) && Object.values(value).every(isString);

/** A file that cannot start a debug session, with the reason; `undefined` for any other. */
export function notDebuggable(file: string): string | undefined {
  if (/\.cls$/i.test(file)) {
    return "a class does not start on its own. Debug a procedure that creates it, or set `class`, or `program` with `method`, in a launch configuration.";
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
  const pasoeProblem = checkPasoe(config);
  if (pasoeProblem) {
    return pasoeProblem;
  }
  if (config.request === "attach") {
    const port = config.port;
    if (typeof port !== "number" || !Number.isInteger(port) || port < 1 || port > 65535) {
      return 'an attach configuration needs "port", the number that -debugReady gave the AVM.';
    }
  }
  return undefined;
}

/** Why the `pasoe` field cannot be used, or `undefined` when it is absent or well formed. */
function checkPasoe(config: DebugConfig): string | undefined {
  if (config.pasoe === undefined) {
    return undefined;
  }
  if (config.request === "attach") {
    return '"pasoe" is for a launch: an attach starts no AVM, so there is no PROPATH to set.';
  }
  const pasoe = config.pasoe;
  if (typeof pasoe !== "object" || pasoe === null || Array.isArray(pasoe)) {
    return '"pasoe" of the launch configuration must be an object with "instance" and "application".';
  }
  const known = ["instance", "application", "avmInstance", "variables", "expectSha256", "expectParameterFiles"];
  const unknown = Object.keys(pasoe).find((key) => !known.includes(key));
  if (unknown !== undefined) {
    return `"pasoe" of the launch configuration has a field that is not known: ${unknown}. The fields are ${known.join(", ")}.`;
  }
  const fields = pasoe as Record<string, unknown>;
  if (!isString(fields.instance) || !path.isAbsolute(fields.instance)) {
    return '"pasoe.instance" must be the absolute directory of the PASOE instance on this machine.';
  }
  if (!isString(fields.application) || fields.application === "") {
    return '"pasoe.application" must be the name of an ABL application of the instance.';
  }
  if (fields.avmInstance !== undefined && !isString(fields.avmInstance)) {
    return '"pasoe.avmInstance" must be a directory.';
  }
  if (fields.variables !== undefined && !isStringMap(fields.variables)) {
    return '"pasoe.variables" must be a table of text values.';
  }
  if (fields.expectSha256 !== undefined && (!isString(fields.expectSha256) || !/^[0-9a-f]{64}$/.test(fields.expectSha256))) {
    return '"pasoe.expectSha256" must be the SHA-256 of openedge.properties, as 64 lower case hex digits.';
  }
  const files = fields.expectParameterFiles;
  if (
    files !== undefined &&
    (typeof files !== "object" || files === null || Array.isArray(files) || !Object.values(files).every((hash) => hash === null || (isString(hash) && /^[0-9a-f]{64}$/.test(hash))))
  ) {
    return '"pasoe.expectParameterFiles" must be a table from a -pf path to its SHA-256 (64 lower case hex digits), or to null for a file that was not read.';
  }
  return undefined;
}

const isPasoe = (value: unknown): value is PasoeConfig =>
  typeof value === "object" && value !== null && isString((value as PasoeConfig).instance) && isString((value as PasoeConfig).application);

/** The `pasoe` field of a configuration that `checkConfig` accepted. */
export const pasoeOf = (config: DebugConfig): PasoeConfig | undefined => (config.pasoe === undefined ? undefined : (config.pasoe as PasoeConfig));

/**
 * The `-pf` files of the agent as the question showed them, for the adapter to compare at launch: the
 * hash of each file that the binary read, and `null` for each that it could not read. A file that was
 * read and has no hash is shown as `null`, so the adapter, which reads it, refuses the launch.
 */
export function parameterFilesShown(agent: PasoeAgent): Record<string, string | null> {
  return Object.fromEntries(agent.parameterFiles.map((file) => [file.path, file.readable && file.sha256 !== undefined ? file.sha256 : null]));
}

/** The arguments of `oxabl debug-adapter` that read the agent that a `pasoe` field names. */
export function readPasoeArgs(pasoe: PasoeConfig): string[] {
  const args = ["debug-adapter", "--read-pasoe", pasoe.instance, "--application", pasoe.application];
  if (pasoe.avmInstance !== undefined) {
    args.push("--avm-instance", pasoe.avmInstance);
  }
  for (const [name, value] of Object.entries(pasoe.variables ?? {})) {
    args.push("--variable", `${name}=${value}`);
  }
  return args;
}

/** The agent from the JSON that the binary printed, or `undefined` for an answer of another shape. */
export function parsePasoeAgent(text: string): PasoeAgent | undefined {
  let value: unknown;
  try {
    value = JSON.parse(text);
  } catch {
    return undefined;
  }
  const agent = value as Partial<PasoeAgent> | null;
  const files = agent?.parameterFiles;
  const connections = agent?.connections;
  const variables = agent?.variables;
  const valid =
    agent !== null &&
    typeof agent === "object" &&
    isString(agent.file) &&
    isString(agent.fileSha256) &&
    isString(agent.application) &&
    isString(agent.propathFrom) &&
    isStrings(agent.propath) &&
    isStrings(agent.startupParameters) &&
    isStrings(agent.notes) &&
    Array.isArray(files) &&
    files.every((file) => isString(file?.path) && typeof file?.readable === "boolean" && (file.sha256 === undefined || isString(file.sha256))) &&
    Array.isArray(connections) &&
    connections.every((one) => isString(one?.text) && isString(one?.source)) &&
    Array.isArray(variables) &&
    variables.every((one) => isString(one?.name) && isString(one?.value) && isString(one?.from));
  return valid ? (agent as PasoeAgent) : undefined;
}

/** What a launch configuration starts, or why it has nothing to start. */
export function targetOf(config: DebugConfig): Target | { error: string } {
  const program = isString(config.program) && config.program !== "" ? config.program : undefined;
  const klass = isString(config.class) && config.class !== "" ? config.class : undefined;
  if (program !== undefined && klass !== undefined) {
    return { error: 'a launch configuration names a "program" or a "class", not both.' };
  }
  const method = isString(config.method) && config.method !== "" ? config.method : undefined;
  if (method !== undefined && program === undefined) {
    return { error: 'a "method" needs "program", the .cls file of its class.' };
  }
  if (program !== undefined) {
    return method === undefined ? { program } : { program, method };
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
 * that the derivation added to a container command; no other word is that word. `agentPropath` says
 * that the PROPATH and the connections come from an agent (the `pasoe` field): a container command
 * needs the `{propath}` word whatever oxabl.toml gives, and the `-pf` and `-db` words of the
 * command and a `PROSTARTUP` (in the command or in `env`) are left out (`dropped` lists them), because
 * the AVM keeps the first connection of a database and only warns about a second, so the command's
 * connection would win over the agent's. A `-U` or `-P`, and an `--env-file` or a `PROSTARTUP` without
 * a value of a container command, a group of short options with an `e` before the container name, and
 * an option that a dropped `-db` leaves that is not known, are errors. Every other word stays, and it
 * comes before the agent's: an option that comes before a `-db` joins that connection, so such a word
 * can apply to the agent's first database. The question and the console list those words
 * (`optionsBeforeAgent`).
 */
export function derivedFields(
  launch: Launch,
  target: Target,
  agentPropath = false,
): { fields: DebugConfig; propathWordAt?: number; dropped: string[] } | { error: string } {
  const at = launch.programAt.length === 1 ? launch.programAt[0] : undefined;
  if (at === undefined || at < 1 || launch.command[at - 1] !== "-p") {
    return {
      error:
        'oxabl run did not place the program after "-p" in this command (a [run].command with another form). Set "command" in the launch configuration, with {wrapper} where the program goes.',
    };
  }
  const mapped = launch.command.map((word, index) => (index === at ? "{wrapper}" : word));
  const left = agentPropath ? withoutConnections(mapped) : { command: mapped, dropped: [] };
  if ("error" in left) {
    return { error: left.error };
  }
  const { command, dropped } = left;
  // The variables of the process stay on this machine when the AVM runs behind `docker exec`.
  let propathWordAt: number | undefined;
  if (isContainerExec(command) && (launch.propath.length > 0 || agentPropath)) {
    command.splice(2, 0, "-e", "PROPATH={propath}");
    propathWordAt = 3;
  }
  const { PROPATH: _propath, ...environment } = launch.env;
  // A PROSTARTUP file connects its databases before the agent's, as a -pf of the command does.
  const { PROSTARTUP: startup, ...withoutStartup } = environment;
  if (agentPropath && startup !== undefined) {
    dropped.push(`PROSTARTUP=${startup}`);
  }
  const env = agentPropath ? withoutStartup : environment;
  // With an agent, the PROPATH is the agent's: the PROPATH of oxabl.toml is not part of the session.
  const fields: DebugConfig = agentPropath ? { command, cwd: launch.cwd, env } : { command, cwd: launch.cwd, env, propath: launch.propath };
  Object.assign(fields, containerMap(launch));
  if ("class" in target) {
    fields.class = target.class;
  } else if (target.method !== undefined) {
    // `oxabl run` was asked for a placeholder: the adapter reads the class and runs the method.
    fields.program = target.program;
    fields.method = target.method;
  } else if (launch.program === null) {
    return { error: "oxabl run gave no program name." };
  } else {
    fields.program = launch.program;
  }
  return propathWordAt === undefined ? { fields, dropped } : { fields, propathWordAt, dropped };
}

/** The path map of a session whose AVM names the project directory as another one: none for a root that the adapter cannot map. */
function containerMap({ cwd, workerRoot }: Launch): DebugConfig {
  const absolute = workerRoot !== null && (path.posix.isAbsolute(workerRoot) || path.win32.isAbsolute(workerRoot));
  return absolute && workerRoot !== cwd ? { root: workerRoot, pathMappings: [{ localRoot: cwd, remoteRoot: workerRoot }] } : {};
}

/** The words that open a connection and take a value or not, as the AVM reads them after `-db`. */
const CONNECTION_VALUE_WORDS = ["-H", "-S", "-N", "-ld"];
const CONNECTION_FLAG_WORDS = ["-1", "-RO"];
/** Words that can follow a `-db` and are not options of its connection. */
const NOT_CONNECTION_WORDS = ["-b", "-q", "-p", "-pf", "-db", "-param", "-debugReady"];
/** The user and the password of a connection: the AVM gives an option that comes before a `-db` to that connection. */
const USER_WORDS = ["-U", "-P"];
/** The options of `docker exec` and `podman exec` that take the next word as their value. */
const EXEC_VALUE_WORDS = ["-e", "--env", "-u", "--user", "-w", "--workdir", "--env-file", "--detach-keys"];

/** The index of the container name in a `docker exec` or `podman exec` command: the first word after the options of `exec`. `undefined` for any other command, or when no name follows. */
export function containerNameAt(command: string[]): number | undefined {
  if (!isContainerExec(command)) {
    return undefined;
  }
  for (let at = 2; at < command.length; at++) {
    const word = command[at];
    if (!word.startsWith("-")) {
      return at;
    }
    if (EXEC_VALUE_WORDS.includes(word)) {
      at += 1;
    }
  }
  return undefined;
}

/**
 * The options of a command with their values, as the question and the console show them: the
 * program (`-p <wrapper>`) is left out, and so are the words of a container command before the
 * container name (they are the options of `docker exec`, and the AVM does not see them).
 */
export function optionsBeforeAgent(command: string[]): string[] {
  const options: string[] = [];
  for (let at = (containerNameAt(command) ?? -1) + 1; at < command.length; at++) {
    const word = command[at];
    const next = command[at + 1];
    if (!word.startsWith("-") || word.length < 2) {
      continue;
    }
    if (next === undefined || next === "" || next.startsWith("-")) {
      options.push(word);
      continue;
    }
    at += 1;
    if (word !== "-p") {
      options.push(`${word} ${next}`);
    }
  }
  return options;
}

/** The value of a `PROSTARTUP` that an environment option of a container command sets, in the four forms `-e X`, `-eX`, `--env X` and `--env=X`. `none` for any other word. */
function environmentValue(command: string[], at: number): { value: string; width: number } | { value?: undefined } {
  const word = command[at];
  if (word === "-e" || word === "--env") {
    return command[at + 1] === undefined ? {} : { value: command[at + 1], width: 2 };
  }
  if (word.startsWith("--env=")) {
    return { value: word.slice("--env=".length), width: 1 };
  }
  // `-errorstack` and the like are not an environment option: only a word that names PROSTARTUP is.
  if (word.startsWith("-ePROSTARTUP")) {
    return { value: word.slice(2), width: 1 };
  }
  return {};
}

/**
 * True when the words of a command can set `PROSTARTUP` for the AVM: a word `PROSTARTUP=<file>`, a
 * `PROSTARTUP` with no value after `-e` or `--env`, the forms `--env=PROSTARTUP` and `-ePROSTARTUP`,
 * and any `--env-file` (a file of variables that nothing reads here).
 */
export function commandSetsProstartup(command: string[]): boolean {
  return command.some(
    (word, at) =>
      word.includes("PROSTARTUP=") ||
      word.startsWith("--env=PROSTARTUP") ||
      word.startsWith("-ePROSTARTUP") ||
      (word === "PROSTARTUP" && (command[at - 1] === "-e" || command[at - 1] === "--env")) ||
      word === "--env-file" ||
      word.startsWith("--env-file="),
  );
}

/**
 * The command without its `-pf <file>` and `-db <name> [options]` words, and without a `PROSTARTUP`
 * (a word `PROSTARTUP=<file>`, or the pair of `-e`, `--env`, `--env=` or `-e` joined to it), and what
 * was left out, each as the text that it had. A `-pf` file can hold other parameters than
 * connections; the agent's own parameters replace them. The words of a dropped `-db` that this list
 * knows (`-H`, `-S`, `-N`, `-ld`, `-1`, `-RO`) go with it. A word of a dropped `-db` that it does not
 * know (and that is not `-b`, `-q`, `-p`, `-pf`, `-db`) is an error: left in the command it would
 * apply to the agent's first database. Any other word stays, in front of the agent's words
 * (`optionsBeforeAgent` lists them for the question). A `-U` or `-P` is an error: which user the
 * agent's first database gets was not established. So is a `PROSTARTUP` without a value (the
 * container takes the one of this machine), an `--env-file` (a file that no hash covers) and a group
 * of short options with an `e` before the container name (`-ie`: it may be `-i -e`).
 */
export function withoutConnections(command: string[]): { command: string[]; dropped: string[] } | { error: string } {
  const kept: string[] = [];
  const dropped: string[] = [];
  const containerAt = containerNameAt(command);
  for (let at = 0; at < command.length; at++) {
    const word = command[at];
    const environment = environmentValue(command, at);
    if (word === "-pf" && at + 1 < command.length) {
      dropped.push(`-pf ${command[at + 1]}`);
      at += 1;
    } else if (environment.value !== undefined && /^PROSTARTUP(=|$)/.test(environment.value)) {
      if (environment.value === "PROSTARTUP") {
        return { error: `the command of oxabl.toml sets PROSTARTUP with no value (${word}): the container takes the PROSTARTUP of this machine, and its connections would come before the agent's. Give the value in the command or leave it out, or set "command" in the launch configuration.` };
      }
      dropped.push(environment.value);
      at += environment.width - 1;
    } else if (word === "--env-file" || word.startsWith("--env-file=")) {
      return { error: `the command of oxabl.toml has ${word}: a file of variables can set PROSTARTUP, and no hash covers it. Set "command" in the launch configuration without it.` };
    } else if (word.startsWith("PROSTARTUP=")) {
      dropped.push(word);
    } else if (containerAt !== undefined && at < containerAt && /^-[a-zA-Z]{2,}$/.test(word) && word.includes("e")) {
      return { error: `the command of oxabl.toml has the option group ${word} before the container name: it may hold -e, and then it sets a variable (PROSTARTUP) that the extension cannot read in this form. Write the options one by one (-i -e X), or set "command" in the launch configuration.` };
    } else if (USER_WORDS.includes(word)) {
      return { error: `the command of oxabl.toml has ${word}: the AVM gives the options that come before a -db to that connection, so it would reach the first database of the agent. Set "command" in the launch configuration.` };
    } else if (word === "-db" && at + 1 < command.length) {
      const start = at;
      at += 1;
      while (at + 1 < command.length) {
        const next = command[at + 1];
        if (CONNECTION_FLAG_WORDS.includes(next)) {
          at += 1;
        } else if (CONNECTION_VALUE_WORDS.includes(next) && at + 2 < command.length) {
          at += 2;
        } else if (next.startsWith("-") && !NOT_CONNECTION_WORDS.includes(next)) {
          return {
            error: `the -db of the command of oxabl.toml has the option ${next}, which the extension does not know. Left in the command it would apply to the first database of the agent. Move it into a -pf file, or set "command" in the launch configuration.`,
          };
        } else {
          break;
        }
      }
      dropped.push(command.slice(start, at + 1).join(" "));
    } else {
      kept.push(word);
    }
  }
  return { command: kept, dropped };
}

/**
 * The configuration of the person with the derived fields below it: a field that the person set wins,
 * except `program`, which the derivation replaced by the name that the AVM sees, and `env`, which adds.
 */
export function merge(config: DebugConfig, derived: DebugConfig): DebugConfig {
  const { program: _program, env, ...own } = config;
  const set = Object.fromEntries(Object.entries(own).filter(([, value]) => value !== undefined && value !== null));
  // A pair of the person is their whole map: a derived pair beside it could name another root for the same directory.
  const { pathMappings, ...rest } = derived;
  const base = "localRoot" in set || "remoteRoot" in set || pathMappings === undefined ? rest : derived;
  return { ...base, ...set, env: { ...(derived.env as Record<string, string> | undefined), ...(isStringMap(env) ? env : {}) } };
}

/**
 * Why a launch whose command comes from `oxabl.toml` cannot start as it is, or `undefined`. A
 * `docker exec` or `podman exec` command gives the AVM no way to read the wrapper program that the
 * adapter writes in the temporary directory of this machine, and a container on a bridge network
 * does not serve the debug port on `127.0.0.1`. A `wrapperPath` of `launch.json` (the command still
 * comes from `oxabl.toml`) is the person's answer, and a command of `launch.json` never comes here.
 */
export function derivedContainerProblem(config: DebugConfig): string | undefined {
  const command = isStrings(config.command) ? config.command : [];
  if (!isContainerExec(command) || isString(config.wrapperPath)) {
    return undefined;
  }
  return (
    "the command of oxabl.toml starts the AVM in a container, and the launch configuration has no " +
    '"wrapperPath": the AVM in the container cannot read the wrapper program that the debugger writes in the temporary directory of this machine, ' +
    'and the debugger connects to 127.0.0.1. Add a launch.json configuration with "wrapperPath" (the wrapper on this machine), ' +
    '"wrapperAvmPath" (the same file as the AVM in the container sees it), "host" and "port" (the address of the container and the debug port it publishes), ' +
    'for example the "Debug in a container" configuration (the "oxabl: Launch in a container" snippet of Add Configuration).'
  );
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
  return command.some((word) => word !== "-pf" && (/(^|[\s;&|'"])-pf([\s=]|$)/.test(word) || /(^|[\s;&|'"=]|^-e)PROSTARTUP=/.test(word)));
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

/** What the ini file is called when the configuration names no wrapper path. */
export const TEMPORARY_INI = "(a new file beside the wrapper, in its private temporary directory)";

/** True for a path with a drive (`C:\` or `C:/`) or a share (`\\server\share`): the adapter takes such a path of the wrapper as the sign of a Windows AVM. */
export function isWindowsPath(path: string): boolean {
  return /^[A-Za-z]:[\\/]/.test(path) || path.startsWith("\\\\");
}

/**
 * The ini file that the adapter writes for a Windows AVM, as the AVM sees it. `_progres.exe` on
 * Windows ignores the PROPATH variable, so the adapter writes the PROPATH to the wrapper's path with
 * `.ini` added and puts `-basekey INI -ininame <file>` before `-p <wrapper>`, as `oxabl run` does.
 * `undefined` when there is no PROPATH, or when the AVM is not a Windows AVM: the path of the
 * wrapper as the AVM sees it has no drive and is no share. A temporary wrapper is on the machine
 * of the adapter, which is this one.
 */
export function propathIniOf(config: DebugConfig, rootDefault: string, platform: string = process.platform): string | undefined {
  const values = placeholdersOf(config, rootDefault);
  if (values.propath === "") {
    return undefined;
  }
  if (values.wrapper === TEMPORARY_WRAPPER) {
    return platform === "win32" ? TEMPORARY_INI : undefined;
  }
  return isWindowsPath(values.wrapper) ? `${values.wrapper}.ini` : undefined;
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

/** The configuration with the PROPATH that the AVM gets: the entries of the launch, then those of the agent. */
export function withAgent(config: DebugConfig, agent: PasoeAgent | undefined): DebugConfig {
  if (agent === undefined) {
    return config;
  }
  return { ...config, propath: [...(isStrings(config.propath) ? config.propath : []), ...agent.propath] };
}

/** The fields of the command that the approval covers. */
function commandPart(config: DebugConfig, source: CommandSource, exceptAt: number | undefined, agent: PasoeAgent | undefined) {
  return {
    command: config.command,
    env: config.env ?? {},
    cwd: config.cwd,
    root: config.root,
    wrapperPath: config.wrapperPath,
    wrapperAvmPath: config.wrapperAvmPath,
    method: config.method,
    terminateCommand: config.terminateCommand,
    host: config.host,
    pathMappings: config.pathMappings,
    localRoot: config.localRoot,
    remoteRoot: config.remoteRoot,
    propath: agent !== undefined || propathMatters(config, source, exceptAt) ? (config.propath ?? []) : undefined,
    // What the reader found in the instance is what runs: a changed file, PROPATH or connection asks again.
    pasoe: config.pasoe === undefined && agent === undefined ? undefined : { config: config.pasoe, agent },
  };
}

/**
 * The key of an approval of a debug session: the command, the variables and the directory, the
 * places where the adapter writes, the host it connects to, the path map (it changes the file that
 * the AVM runs for a `program`), the terminate command, the PROPATH
 * when it can change what runs, and the content of the `-pf` files. The program is not part of it
 * (the adapter adds it after the command), so the same command debugs another program with no
 * question. `propathWordAt` is the index that `derivedFields` gave. `agent` is what the reader found in a PASOE instance. A key of a debug session never
 * equals the key of a run: the kind is part of it, and the command holds `{wrapper}`.
 */
export function debugApprovalKey(config: DebugConfig, source: CommandSource, fileHashes: string[] = [], propathWordAt?: number, agent?: PasoeAgent): string {
  return crypto
    .createHash("sha256")
    .update(JSON.stringify({ kind: "debug", ...commandPart(withAgent(config, agent), source, propathWordAt, agent), files: fileHashes }))
    .digest("hex");
}

/**
 * The text of the question that the first launch of a command asks. It shows what runs: the command
 * with `{wrapper}`, `{root}` and `{propath}` replaced as the adapter replaces them, the variables
 * that the process gets, and each place that the adapter writes to or connects to. `unverified`
 * says why the approval holds for this launch only.
 */
export function debugApprovalText(
  root: string,
  base: DebugConfig,
  source: CommandSource,
  unverified: string[] = [],
  agent?: PasoeAgent,
  dropped: string[] = [],
): { message: string; detail: string } {
  const config = withAgent(base, agent);
  const rawCommand = (config.command as string[] | undefined) ?? [];
  const command = [...expandedCommand(config, root), ...(agent?.startupParameters ?? [])];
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
    ...(isString(config.method) ? [`method (the method that the AVM runs, of the class in program): ${visible(config.method)}`] : []),
    `root (for {root}): ${visible(values.root)}`,
    `wrapperPath (where the debugger writes the wrapper program, on this machine): ${isString(config.wrapperPath) ? visible(config.wrapperPath) : TEMPORARY_WRAPPER}`,
    `wrapperAvmPath (the wrapper for {wrapper}, as the AVM sees it): ${visible(values.wrapper)}`,
    `propath (for {propath}): ${visible(values.propath)}`,
    `host (where the debugger connects): ${isString(config.host) ? visible(config.host) : "127.0.0.1"}`,
    ...(isPasoe(config.pasoe)
      ? [`pasoe (the agent whose PROPATH and startup parameters the AVM takes): instance ${visible(config.pasoe.instance)}, application ${visible(config.pasoe.application)}${config.pasoe.avmInstance === undefined ? "" : `, as the AVM sees it ${visible(config.pasoe.avmInstance)}`}`]
      : []),
    ...(mapped.length === 0 ? [] : [`path map (this machine -> the AVM, which changes the program that runs): ${mapped.join("; ")}`]),
  ];
  const ini = propathIniOf(config, root);
  if (ini !== undefined) {
    lines.push(`ini file (the PROPATH for a Windows AVM, which ignores the PROPATH variable; written beside the wrapper): ${visible(ini)}`);
  }
  const iniWords = ini === undefined ? "" : `-basekey INI -ininame ${visible(ini)} (the ini file that holds the PROPATH), `;
  const why = unverified.length === 0 ? "" : `\n\nIt asks again at every launch: ${unverified.map(visible).join(" ")}`;
  const read = agent === undefined ? "" : `${agentText(agent, rawCommand, dropped, effectiveEnv(config))}\n\n`;
  return {
    message: `Debug with this command from ${source}?`,
    detail:
      `It starts in ${visible(String(config.cwd ?? root))}. It comes from ${origin}, and runs with your rights. ` +
      "The debugger writes a wrapper program (it removes an existing file there only when that file is an old wrapper of its own) " +
      `and adds ${iniWords}-p <wrapper>, -debugReady <port> and -param <program> at the end (the AVM takes the last -p, so the wrapper always runs).\n\n` +
      `${lines.join("\n")}\n\n${read}${commandLine({ command, env: effectiveEnv(config) })}${terminate}${why}`,
  };
}

/**
 * What the reader found in the PASOE instance, for the question: the file, the PROPATH, the startup
 * parameters (the value of `-P` hidden), the connections, the `-pf` files and the notes. The command
 * line below it ends with the same startup parameters.
 */
export function agentText(agent: PasoeAgent, command: string[] = [], dropped: string[] = [], env: Record<string, string> = {}): string {
  const lines = [
    `The PASOE agent of ${visible(agent.application)} (session manager ${visible(agent.sessionManager)}), read from ${visible(agent.file)}. The reader only reads: it starts, stops and changes nothing in the instance, and it does not attach to the agent.`,
    `agent PROPATH (${visible(agent.propathFrom)}, after the propath entries of the configuration): ${agent.propath.map(visible).join(", ")}`,
    agent.startupFrom === null
      ? "startup parameters: none (the file sets no agentStartupParam)"
      : `startup parameters (${visible(agent.startupFrom)}; the value of -P is hidden): ${agent.startupParameters.map(visible).join(" ")}`,
    ...agent.connections.map((one) => `database connection: ${visible(one.text)} (${visible(one.source)})`),
    ...agent.parameterFiles.map((file) => `-pf file: ${visible(file.path)}${file.readable ? "" : ` (not read here: ${visible(file.why ?? "it cannot be read")})`}`),
    ...agent.variables.map((one) => `\${${visible(one.name)}} = ${visible(one.value)} (${one.from})`),
    ...(agent.workDir === null ? [] : [`workDir (shown, not used): ${visible(agent.workDir)}`]),
    ...agent.notes.map((note) => `not understood, not used: ${visible(note)}`),
  ];
  if (dropped.length > 0) {
    lines.push(`Left out of the command of oxabl.toml, because the agent's parameters connect the databases (the AVM keeps the first connection of a database): ${dropped.map(visible).join("; ")}`);
  }
  const options = optionsBeforeAgent(command);
  if (options.length > 0) {
    lines.push(
      `These words of the command stay in front of the agent's words and can apply to the agent's first database (the AVM gives an option that comes before a -db to that connection): ${options.map(visible).join(" ")}`,
    );
  }
  if (command.some((word) => word === "-db" || word === "-pf")) {
    lines.push("The command of the configuration also holds -db or -pf, and they come before the agent's: the AVM keeps the first connection of a database and only warns about the second, so the command's connection wins.");
  }
  if (commandSetsProstartup(command) || "PROSTARTUP" in env) {
    lines.push("The configuration sets PROSTARTUP (or can: an --env-file or a PROSTARTUP with no value). The AVM reads a PROSTARTUP file before the command line, and keeps the first connection of a database, so a connection in that file wins over the agent's.");
  }
  if (command.some((word) => word === "-U" || word === "-P")) {
    lines.push("The command of the configuration holds -U or -P before the agent's parameters: the AVM gives the options that come before a -db to that connection, so they can reach the first database of the agent.");
  }
  if (agent.parameterFiles.some((file) => !file.readable)) {
    lines.push(
      "A -pf file of the agent that this machine cannot read is not checked here: its connections are not in the list above, and the debugger cannot show what else it sets. A -p in it cannot change the program: the debugger puts -p <wrapper> after the agent's words, and the AVM takes the last -p.",
    );
  }
  return lines.join("\n");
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
