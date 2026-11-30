import * as fs from "node:fs";
import * as path from "node:path";

import * as vscode from "vscode";
import { type LanguageClient, ResponseError, State } from "vscode-languageclient/node";

import { type CompileAnswer, isCompileAnswer } from "./compileViewModel";
import {
  type BuildFacts,
  FOLDER,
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
export function registerLmTools(clients: ToolClients, schemas: Record<ToolName, Schema>): vscode.Disposable[] {
  // `engines.vscode` asks for 1.95, which has the API, so this cannot fail in VS Code itself. A fork that
  // installs the extension without the API has nothing to register with, and the extension still works.
  if (typeof vscode.lm?.registerTool !== "function") {
    return [];
  }
  return TOOLS.map((name) =>
    vscode.lm.registerTool<Record<string, unknown>>(name, {
      invoke: (options, token) => invoke(clients, schemas[name], name, options.input, token),
      prepareInvocation: (options, token) => prepare(clients, name, options.input, token),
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
  name: ToolName,
  input: Record<string, unknown>,
  token: vscode.CancellationToken,
): Promise<vscode.PreparedToolInvocation> {
  let facts: BuildFacts | undefined;
  if (name === "oxabl_build") {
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
  const prepared = preparation(name, input, facts);
  return {
    invocationMessage: prepared.invocationMessage,
    ...(prepared.confirmation
      ? { confirmationMessages: { title: prepared.confirmation.title, message: new vscode.MarkdownString(prepared.confirmation.message) } }
      : {}),
  };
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
    const answer = await run(target, planned.request, token);
    return new vscode.LanguageModelToolResult([new vscode.LanguageModelTextPart(answer)]);
  } catch (err) {
    if (err instanceof ResponseError && err.code === METHOD_NOT_FOUND) {
      throw new Error(`${name}: ${TOO_OLD}`);
    }
    throw err instanceof Error ? new Error(`${name}: ${err.message}`) : err;
  }
}

/** Wait until a client that is starting runs, for at most {@link START_WAIT_MS}. */
async function started(client: LanguageClient, token: vscode.CancellationToken): Promise<void> {
  const deadline = Date.now() + START_WAIT_MS;
  while (client.state === State.Starting && Date.now() < deadline && !token.isCancellationRequested) {
    await new Promise((resolve) => setTimeout(resolve, 100));
  }
}

async function run(target: Target, request: Request, token: vscode.CancellationToken): Promise<string> {
  switch (request.kind) {
    case "daemon":
      return daemon(target.client, request.call, token);
    case "named":
      return named(target, request, token);
    case "build":
      return build(target, request.path, token);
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

/** Compile one file for its messages. The compiler needs a trusted workspace: it runs the worker command of `oxabl.toml`. */
async function build(target: Target, file: string, token: vscode.CancellationToken): Promise<string> {
  if (!vscode.workspace.isTrusted) {
    return "oxabl_build did not compile: compiling runs the worker command of oxabl.toml, so it needs a trusted workspace. Use oxabl_check instead.";
  }
  const inside = await resolveInside(target.root, file);
  if ("error" in inside) {
    throw new Error(inside.error);
  }
  const uri = vscode.Uri.file(inside.path);
  let answer: unknown;
  try {
    answer = await target.client.sendRequest("oxabl/checkSyntax", { textDocument: { uri: uri.toString() } }, token);
  } catch (err) {
    const failure = buildFailure(err instanceof Error ? err.message : String(err));
    if ("text" in failure) {
      return failure.text;
    }
    throw err;
  }
  if (!isCompileAnswer(answer)) {
    throw new Error(TOO_OLD);
  }
  return formatCompile(answer as CompileAnswer).text;
}
