import * as fs from "node:fs";
import * as path from "node:path";

import * as vscode from "vscode";
import { type LanguageClient, ResponseError, State } from "vscode-languageclient/node";

import { type CompileAnswer, isCompileAnswer } from "./compileViewModel";
import { BUSY, buildNotRun, buildPreparation, formatBuild, parseBuildReport, pickBuildRoot } from "./buildToolModel";
import type { RootEntry } from "./buildToolModel";
import type { ToolBuild } from "./builds";
import {
  type BuildFacts,
  FOLDER,
  type ViewKind,
  WORKER_TOOLS,
  formatView,
  type Place,
  type Request,
  type Schema,
  TOOLS,
  type ToolName,
  bound,
  buildFailure,
  findName,
  formatCompile,
  isToolAnswer,
  parseCompileCommand,
  parseSymbols,
  pickDeclaration,
  plan,
  preparation,
  validate,
  type Preparation,
} from "./lmToolsModel";
import { resolveInside } from "./toolPath";

/** The longest wait for a language server that is still starting. The server gives up on its daemon after 60 s. */
const START_WAIT_MS = 15_000;

/** JSON-RPC `MethodNotFound`: the server is older than the tools. */
const METHOD_NOT_FOUND = -32601;

const TOO_OLD =
  "the oxabl language server does not know the language model tools: update the CLI with `oxabl: Install or Update the CLI` and restart the server";

interface Target {
  client: LanguageClient;
  /** The folder that relative paths are relative to. */
  root: string | undefined;
}

/** The part of the build loop that `oxabl_build` uses (`BuildController`). */
export interface ToolBuilds {
  toolRoots(): Promise<RootEntry[]>;
  toolSetup(dir: string): Promise<{ command: string[]; output: string | undefined } | { error: string }>;
  runTool(dir: string, files: string[], token: vscode.CancellationToken): Promise<ToolBuild>;
}

/** The part of the clients that the tools use. */
export interface ToolClients {
  forTool(folder: string | undefined, file: string | undefined): Promise<Target | { error: string }>;
  /** The root of the workspace that a tool asks, with no client started. */
  toolRoot(folder: string | undefined, file: string | undefined): string | undefined | { error: string };
}

/**
 * The language model tools of the extension (`contributes.languageModelTools`,
 * `vscode.lm.registerTool`): an agent in the editor asks oxabl what the language
 * server knows. A tool sends `oxabl/tool` to the language server, which answers
 * with the code of `oxabl mcp`, over the open buffers of the editor; `build`
 * sends `oxabl/checkSyntax`. The input schemas are the ones of `package.json`,
 * the answers are bounded text, and a failure is an error of the tool.
 */
export function registerLmTools(clients: ToolClients, schemas: Record<ToolName, Schema>, builds: ToolBuilds): vscode.Disposable[] {
  // `engines.vscode` asks for 1.95, which has the API, so this cannot fail in VS Code itself. A fork that
  // installs the extension without the API has nothing to register with, and the extension still works.
  if (typeof vscode.lm?.registerTool !== "function") {
    return [];
  }
  return TOOLS.map((name) =>
    vscode.lm.registerTool<Record<string, unknown>>(name, {
      invoke: (options, token) => invoke(clients, builds, schemas[name], name, options.input, token),
      prepareInvocation: (options, token) => prepare(clients, builds, name, options.input, token),
    }),
  );
}

/** The schemas that `package.json` declares for the tools, by name. */
export function schemasOf(manifest: unknown): Record<ToolName, Schema> {
  const declared = (manifest as { contributes?: { languageModelTools?: { name: string; inputSchema: Schema }[] } }).contributes
    ?.languageModelTools;
  const byName = new Map((declared ?? []).map((tool) => [tool.name, tool.inputSchema]));
  const schemas = {} as Record<ToolName, Schema>;
  for (const name of TOOLS) {
    const schema = byName.get(name);
    if (!schema) {
      throw new Error(`package.json declares no language model tool ${name}`);
    }
    schemas[name] = schema;
  }
  return schemas;
}

/**
 * The message and the question before a tool runs. The input is the model's and
 * has not been checked yet, so nothing of it is trusted: a compile asks about the
 * file after its links are followed, in the folder, and with the worker command
 * that the language server, which will compile, reports. An untrusted workspace
 * gets no question and no request.
 */
async function prepare(
  clients: ToolClients,
  builds: ToolBuilds,
  name: ToolName,
  input: Record<string, unknown>,
  token: vscode.CancellationToken,
): Promise<vscode.PreparedToolInvocation> {
  let prepared: Preparation;
  if (name === "oxabl_build") {
    prepared = await prepareBuild(clients, builds, input);
  } else {
    let facts: BuildFacts | undefined;
    if (WORKER_TOOLS.includes(name)) {
      const given = typeof input.path === "string" ? input.path : "";
      const folderName = typeof input[FOLDER] === "string" ? (input[FOLDER] as string) : undefined;
      const trusted = vscode.workspace.isTrusted;
      const root = clients.toolRoot(folderName, given);
      const folder = typeof root === "string" ? root : undefined;
      const inside = given ? await resolveInside(folder, given) : { error: "no path" };
      facts = {
        given,
        file: "path" in inside ? inside.path : undefined,
        folder,
        command: trusted && folder && "path" in inside ? await compileCommand(clients, folderName, given, token) : undefined,
        trusted,
      };
    }
    prepared = preparation(name, input, facts);
  }
  return {
    invocationMessage: prepared.invocationMessage,
    ...(prepared.confirmation
      ? { confirmationMessages: { title: prepared.confirmation.title, message: new vscode.MarkdownString(prepared.confirmation.message) } }
      : {}),
  };
}

/** The question before a build: the project, the command it runs (as `--print-config` reports it now) and where the r-code goes. */
async function prepareBuild(clients: ToolClients, builds: ToolBuilds, input: Record<string, unknown>): Promise<Preparation> {
  if (!vscode.workspace.isTrusted) {
    return buildPreparation(undefined, false, undefined);
  }
  const resolved = await resolveBuild(clients, builds, input);
  if ("error" in resolved) {
    return buildPreparation(undefined, true, resolved.error);
  }
  const setup = await builds.toolSetup(resolved.root);
  if ("error" in setup) {
    return buildPreparation(undefined, true, setup.error);
  }
  return buildPreparation({ root: resolved.root, command: setup.command, output: setup.output, files: resolved.files }, true, undefined);
}

/**
 * The project that a build call builds and the files it names, as real paths
 * below the folder. A file outside the folder is refused before anything else.
 */
async function resolveBuild(
  clients: ToolClients,
  builds: ToolBuilds,
  input: Record<string, unknown>,
): Promise<{ root: string; files: string[] } | { error: string }> {
  const given = Array.isArray(input.files) ? input.files.filter((file): file is string => typeof file === "string") : [];
  const folderName = typeof input[FOLDER] === "string" ? (input[FOLDER] as string) : undefined;
  const folder = clients.toolRoot(folderName, given.find((file) => path.isAbsolute(file)));
  if (typeof folder !== "string") {
    return { error: folder ? folder.error : "the window has no workspace folder to build" };
  }
  const files: string[] = [];
  for (const file of given) {
    const inside = await resolveInside(folder, file);
    if ("error" in inside) {
      return inside;
    }
    files.push(inside.path);
  }
  const real = await fs.promises.realpath(folder).catch(() => folder);
  const picked = pickBuildRoot(await builds.toolRoots(), real, files);
  return "error" in picked ? picked : { root: picked.dir, files };
}

/** The worker command that the server of the folder starts for a compile, or `undefined` when none is configured or it cannot say. */
async function compileCommand(
  clients: ToolClients,
  folder: string | undefined,
  file: string,
  token: vscode.CancellationToken,
): Promise<string[] | undefined> {
  try {
    const target = await clients.forTool(folder, file);
    if ("error" in target) {
      return undefined;
    }
    await started(target.client, token);
    if (!target.client.isRunning()) {
      return undefined;
    }
    return parseCompileCommand(await target.client.sendRequest("oxabl/compileCommand", {}, token));
  } catch {
    return undefined;
  }
}

async function invoke(
  clients: ToolClients,
  builds: ToolBuilds,
  schema: Schema,
  name: ToolName,
  input: unknown,
  token: vscode.CancellationToken,
): Promise<vscode.LanguageModelToolResult> {
  const bad = validate(schema, input);
  if (bad) {
    throw new Error(`${name}: ${bad}`);
  }
  const fields = input as Record<string, unknown>;
  const planned = plan(name, fields);
  if ("error" in planned) {
    throw new Error(`${name}: ${planned.error}`);
  }
  if (planned.request.kind === "build") {
    return text(await buildTool(clients, builds, fields, token));
  }
  const file = typeof fields.path === "string" ? fields.path : undefined;
  const folder = typeof fields[FOLDER] === "string" ? (fields[FOLDER] as string) : undefined;
  const target = await clients.forTool(folder, file);
  if ("error" in target) {
    throw new Error(`${name}: ${target.error}`);
  }
  await started(target.client, token);
  if (!target.client.isRunning()) {
    throw new Error(`${name}: the oxabl language server is not running; see the \`oxabl\` output channel`);
  }
  try {
    return text(await run(target, planned.request, name, token));
  } catch (err) {
    if (err instanceof ResponseError && err.code === METHOD_NOT_FOUND) {
      throw new Error(`${name}: ${TOO_OLD}`);
    }
    throw err instanceof Error ? new Error(`${name}: ${err.message}`) : err;
  }
}

const text = (answer: string): vscode.LanguageModelToolResult => new vscode.LanguageModelToolResult([new vscode.LanguageModelTextPart(answer)]);

/** Wait until a client that is starting runs, for at most {@link START_WAIT_MS}. */
async function started(client: LanguageClient, token: vscode.CancellationToken): Promise<void> {
  const deadline = Date.now() + START_WAIT_MS;
  while (client.state === State.Starting && Date.now() < deadline && !token.isCancellationRequested) {
    await new Promise((resolve) => setTimeout(resolve, 100));
  }
}

async function run(target: Target, request: Request, name: ToolName, token: vscode.CancellationToken): Promise<string> {
  switch (request.kind) {
    case "daemon":
      return daemon(target.client, request.call, token);
    case "named":
      return named(target, request, token);
    case "compile":
      return compile(target, name, request.path, undefined, token);
    case "view":
      return compile(target, name, request.path, request.view, token);
    case "build":
      throw new Error(`${name}: a build is not sent to the language server`);
  }
}

/** One `oxabl/tool` call: its text, or an error carrying the reason when the question has no answer. */
async function daemon(client: LanguageClient, call: Record<string, unknown>, token: vscode.CancellationToken): Promise<string> {
  const answer: unknown = await client.sendRequest("oxabl/tool", call, token);
  if (!isToolAnswer(answer)) {
    throw new Error(TOO_OLD);
  }
  if (answer.is_error) {
    throw new Error(answer.text.trim());
  }
  return bound(answer.text, "Ask for less.", answer.truncated).text;
}

/**
 * `references` or `definition` of a name: its position is where the name first
 * stands in `path`, or, with no path, where the workspace declares it (the
 * answer of `workspace_symbols`). The language server answers about the position.
 */
async function named(target: Target, request: Extract<Request, { kind: "named" }>, token: vscode.CancellationToken): Promise<string> {
  const found = await placeOf(target, request, token);
  const call: Record<string, unknown> = { tool: request.verb, path: found.place.path, line: found.place.line, column: found.place.column };
  if (request.includeDeclaration !== undefined) {
    call.include_declaration = request.includeDeclaration;
  }
  const text = await daemon(target.client, call, token);
  return found.note ? `${found.note}\n${text}` : text;
}

async function placeOf(
  target: Target,
  request: Extract<Request, { kind: "named" }>,
  token: vscode.CancellationToken,
): Promise<{ place: Place; note?: string }> {
  if (request.path !== undefined) {
    const source = await readInside(target.root, request.path);
    const at = findName(source, request.name);
    if (!at) {
      throw new Error(`\`${request.name}\` does not appear as code in ${request.path}`);
    }
    return { place: { path: request.path, ...at } };
  }
  const symbols = await target.client.sendRequest(
    "oxabl/tool",
    { tool: "workspace_symbols", query: request.name, limit: 200, exact: true },
    token,
  );
  if (!isToolAnswer(symbols) || symbols.is_error) {
    throw new Error(isToolAnswer(symbols) ? symbols.text.trim() : TOO_OLD);
  }
  const picked = pickDeclaration(parseSymbols(symbols.text), request.name, symbols.truncated);
  if ("error" in picked) {
    throw new Error(picked.error);
  }
  return picked;
}

/**
 * The text of `file`, which must be below the folder `root` once its links are
 * followed: the unsaved text when the editor has it open, else the disk's. The
 * check comes before any read, so the answer never tells whether a file outside
 * the folder exists, and no document outside it is opened.
 */
async function readInside(root: string | undefined, file: string): Promise<string> {
  const inside = await resolveInside(root, file);
  if ("error" in inside) {
    throw new Error(inside.error);
  }
  const open = await openDocument(inside.path);
  if (open) {
    return open.getText();
  }
  try {
    return await fs.promises.readFile(inside.path, "utf8");
  } catch {
    throw new Error(`cannot read ${file}`);
  }
}

/**
 * The open document of the file `real` (a real path). A folder that is reached
 * through a link opens its files under the linked path, so each candidate is
 * compared by its real path too.
 */
async function openDocument(real: string): Promise<vscode.TextDocument | undefined> {
  const name = path.basename(real);
  for (const document of vscode.workspace.textDocuments) {
    if (document.uri.scheme !== "file" || path.basename(document.uri.fsPath) !== name) {
      continue;
    }
    if (document.uri.fsPath === real) {
      return document;
    }
    try {
      if ((await fs.promises.realpath(document.uri.fsPath)) === real) {
        return document;
      }
    } catch {
      // A document whose file is gone cannot be the one.
    }
  }
  return undefined;
}

/**
 * Compile one file for its messages (`view` undefined) or for one view of it. The
 * compiler needs a trusted workspace: it runs the worker command of `oxabl.toml`.
 */
async function compile(target: Target, name: ToolName, file: string, view: ViewKind | undefined, token: vscode.CancellationToken): Promise<string> {
  if (!vscode.workspace.isTrusted) {
    return `${name} did not compile: compiling runs the worker command of oxabl.toml, so it needs a trusted workspace. Use oxabl_check instead.`;
  }
  const inside = await resolveInside(target.root, file);
  if ("error" in inside) {
    throw new Error(inside.error);
  }
  const uri = vscode.Uri.file(inside.path);
  const textDocument = { uri: uri.toString() };
  let answer: unknown;
  try {
    answer =
      view === undefined
        ? await target.client.sendRequest("oxabl/checkSyntax", { textDocument }, token)
        : await target.client.sendRequest("oxabl/compileView", { textDocument, view }, token);
  } catch (err) {
    const failure = buildFailure(err instanceof Error ? err.message : String(err), name);
    if ("text" in failure) {
      return failure.text;
    }
    throw err;
  }
  if (!isCompileAnswer(answer)) {
    throw new Error(TOO_OLD);
  }
  return (view === undefined ? formatCompile(answer as CompileAnswer) : formatView(answer as CompileAnswer, view)).text;
}

/**
 * `oxabl_build`: build the project with the process of the build loop, joined to it so
 * that two builds of a root never run at once. The answer is the counts and the
 * messages of the failed units. A project that does not build is an answer, as a
 * missing worker command is for a compile, because the model can act on it.
 */
async function buildTool(clients: ToolClients, builds: ToolBuilds, input: Record<string, unknown>, token: vscode.CancellationToken): Promise<string> {
  if (!vscode.workspace.isTrusted) {
    return "oxabl_build did not build: building runs the worker command of oxabl.toml, so it needs a trusted workspace. Use oxabl_check instead.";
  }
  const resolved = await resolveBuild(clients, builds, input);
  if ("error" in resolved) {
    if (resolved.error.includes("outside the workspace folder")) {
      throw new Error(resolved.error);
    }
    return `oxabl_build did not build: ${resolved.error}. Use oxabl_check for the findings of oxabl itself, which need no OpenEdge.`;
  }
  const outcome = await builds.runTool(resolved.root, resolved.files, token);
  switch (outcome.kind) {
    case "busy":
      return BUSY;
    case "no-root":
      return `oxabl_build did not build: ${resolved.root} does not build any more`;
    case "no-binary":
      throw new Error("oxabl_build: the oxabl CLI is missing or too old to build; install or update it with `oxabl: Install or Update the CLI`");
    case "cancelled":
      throw new vscode.CancellationError();
    case "ran":
      return builtAnswer(resolved, outcome);
  }
}

function builtAnswer(resolved: { root: string; files: string[] }, outcome: Extract<ToolBuild, { kind: "ran" }>): string {
  if (outcome.cancelled) {
    throw new vscode.CancellationError();
  }
  const report = outcome.report ? parseBuildReport(outcome.report) : undefined;
  if ((outcome.exit === 0 || outcome.exit === 1) && report) {
    return formatBuild(resolved.root, outcome.exit, report, resolved.files.length).text;
  }
  if (outcome.exit === 0 || outcome.exit === 1) {
    return "the build ran, but its report could not be read; see the `oxabl build` output channel";
  }
  return buildNotRun(outcome.exit, outcome.reason);
}
