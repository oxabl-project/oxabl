import { spawnSync } from "node:child_process";
import fs from "node:fs";
import path from "node:path";
import { E2E_DIR } from "../lib/paths.mjs";
import { waitForLanguage } from "../lib/editor.mjs";
import { stopDaemons } from "../lib/daemon.mjs";
import { startFakeGitHub } from "../lib/fake-github.mjs";
import { check, sleep, waitFor } from "../lib/report.mjs";
import { installVsix, launch, makeProfile } from "../lib/vscode.mjs";

// A real `oxabl` (OXABL_E2E_OXABL) in a real VS Code: each language model tool of the extension is
// invoked through `vscode.lm.invokeTool` (by the driver extension, `driver-extension/`, which runs in the
// extension host) against the real language server. The tools give the answers of the daemon's tools
// (`oxabl mcp` gives the same ones), bounded; a bad input is an error that names the input; `oxabl_build`
// compiles with the fake AVM, says so when no worker command is configured, and does not compile in an
// untrusted workspace. A file outside the folder, or a link to one, is refused before it is read or compiled. OXABL_E2E_RUNTIME names a short directory: VS Code's own socket must fit in 107 characters.

const MAIN = [
  "{defs.i}",
  "PROCEDURE greet:",
  "    FOR EACH Customer NO-LOCK:",
  "        MESSAGE Customer.CustNum.",
  "    END.",
  "END PROCEDURE.",
  "RUN greet.",
  "",
].join("\n");

const SCHEMA = [
  'ADD TABLE "Customer"',
  '  AREA "Data"',
  "",
  'ADD FIELD "CustNum" OF "Customer" AS integer',
  '  FORMAT ">>>>9"',
  "",
].join("\n");

const MANY = Array.from({ length: 2000 }, (_, n) => `DEFINE VARIABLE viUnused${String(n).padStart(4, "0")} AS INTEGER NO-UNDO.`).join("\n");

const files = (config) => ({
  ...(config ? { "oxabl.toml": config } : {}),
  "shop.df": SCHEMA,
  // The worker must connect the database that `[workspace.schema]` stands for.
  "env.json": JSON.stringify({ databases: [{ ldb: "shop", schema: [["db", "_db-type=PROGRESS"], ["table", "Customer"]] }] }),
  "main.p": MAIN,
  "defs.i": "DEFINE VARIABLE giCount AS INTEGER NO-UNDO.\n",
  "lint.p": "DEFINE VARIABLE iUnused AS INTEGER NO-UNDO.\nMESSAGE 1.\n",
  "fail.p": "/* FAKE-FAIL */\nMESSAGE 1.\n",
  "many.p": `${MANY}\n`,
});

/** The fake AVM, built next to the `oxabl` binary under test. */
function fakeAvm(oxabl) {
  const profileDir = path.dirname(path.resolve(oxabl));
  const target = path.dirname(profileDir);
  const built = spawnSync("cargo", ["build", "--quiet", "-p", "oxabl_fake_avm", "--target-dir", target], { stdio: "inherit" });
  if (built.status !== 0) throw new Error("cargo build -p oxabl_fake_avm failed");
  return path.join(profileDir, "oxabl_fake_avm");
}

const configWith = (fake) =>
  [
    '[workspace]\nname = "lm-tools"\n[workspace.preprocessor]\nproversion = "12.8"\n',
    '[workspace.sources]\ninclude_paths = ["."]\n',
    '[workspace.schema]\nfiles = ["shop.df"]\n',
    '[build]\noutput = "build/r"\n',
    `[build.workers]\ncommand = [${JSON.stringify(fake)}, "{program}", "--env", "{root}/env.json"]\ncount = 1\n`,
  ].join("\n");

const NO_BUILD_CONFIG = '[workspace]\nname = "lm-tools"\n[workspace.sources]\ninclude_paths = ["."]\n[workspace.schema]\nfiles = ["shop.df"]\n';

/** The 1-based line and column of `needle` in `text`, plus `into` characters. */
function lineCol(text, needle, into = 0) {
  const at = text.indexOf(needle);
  const before = text.slice(0, at);
  return { line: before.split("\n").length, column: at - before.lastIndexOf("\n") + into };
}

/** Asks the driver extension for a tool and waits for its answer. */
function driver(dir) {
  let next = 0;
  const ask = async (request, timeout = 120_000) => {
    const id = `r${next++}`;
    fs.writeFileSync(path.join(dir, `${id}.request.json.tmp`), JSON.stringify(request));
    fs.renameSync(path.join(dir, `${id}.request.json.tmp`), path.join(dir, `${id}.request.json`));
    const file = path.join(dir, `${id}.response.json`);
    await waitFor(`the answer to ${JSON.stringify(request).slice(0, 80)}`, () => fs.existsSync(file), { timeout, interval: 150 });
    return JSON.parse(fs.readFileSync(file, "utf8"));
  };
  return {
    list: () => ask({ op: "list" }),
    call: (name, input) => ask({ op: "invoke", name, input }),
  };
}

const bytes = (text) => Buffer.byteLength(text, "utf8");

async function session(ctx, name, { config, settings = {}, launchOptions = {} }, body) {
  const oxabl = process.env.OXABL_E2E_OXABL;
  if (!oxabl) throw new Error("OXABL_E2E_OXABL must name the oxabl binary");
  if (!process.env.OXABL_E2E_RUNTIME) throw new Error("OXABL_E2E_RUNTIME must name a short directory");
  const runtimeDir = path.resolve(process.env.OXABL_E2E_RUNTIME);
  fs.mkdirSync(runtimeDir, { recursive: true, mode: 0o700 });
  const profile = makeProfile(name, {
    settings: {
      "oxabl.updates": "off",
      "oxabl.server.path": path.resolve(oxabl),
      "oxabl.build.enable": false,
      // The profile of the other scenarios turns the chat features off; the tools need them.
      "chat.disableAIFeatures": false,
      // With the driver's test key: approve the confirmation that `oxabl_build` asks for.
      "chat.tools.global.autoApprove": true,
      ...settings,
    },
  });
  for (const [file, text] of Object.entries(files(config))) {
    fs.mkdirSync(path.dirname(path.join(profile.workspace, file)), { recursive: true });
    fs.writeFileSync(path.join(profile.workspace, file), text);
  }
  // A link in the folder to a file outside it: a tool must follow the link before it decides.
  fs.symlinkSync("/etc/passwd", path.join(profile.workspace, "link.p"));
  installVsix(ctx.exe, profile, ctx.vsix);
  const requests = path.join(profile.root, "lm-requests");
  fs.mkdirSync(requests, { recursive: true });
  const server = await startFakeGitHub({ installed: ctx.installed, newest: "99.0.0" });
  const vs = await launch(ctx.exe, profile, {
    open: ["main.p"],
    env: { OXABL_UPDATE_API_URL: server.url, XDG_RUNTIME_DIR: runtimeDir, OXABL_E2E_REQUESTS: requests },
    devExtension: path.join(E2E_DIR, "driver-extension"),
    ...launchOptions,
  });
  try {
    const lang = await waitForLanguage(vs.page, "ABL");
    check(`${name}: the language is ABL`, lang.ok, `status bar shows ${lang.seen}`);
    await body(driver(requests), profile);
  } finally {
    await vs.close();
    await sleep(1500);
    await stopDaemons(name, runtimeDir);
    await server.close();
  }
}

const TOOLS = ["oxabl_check", "oxabl_explain", "oxabl_effects", "oxabl_expand", "oxabl_references", "oxabl_definition", "oxabl_build"];

export async function lmTools(ctx) {
  const name = "lm-tools";
  const fake = fakeAvm(process.env.OXABL_E2E_OXABL ?? "");
  await session(ctx, name, { config: configWith(fake) }, async (lm, profile) => {
    const listed = await waitFor("the tools to be registered", async () => {
      const answer = await lm.list();
      return answer.tools?.length === TOOLS.length ? answer : undefined;
    }, { timeout: 60_000, interval: 500 });
    const byName = Object.fromEntries(listed.tools.map((t) => [t.name, t]));
    check(`${name}: the seven tools are registered`, TOOLS.every((t) => byName[t]), Object.keys(byName).join(", "));
    check(
      `${name}: each tool has an input schema and a description`,
      listed.tools.every((t) => t.inputSchema?.type === "object" && t.description.length > 40),
      JSON.stringify(listed.tools.map((t) => [t.name, t.inputSchema?.type])),
    );
    check(`${name}: oxabl_build requires a path`, byName.oxabl_build?.inputSchema?.required?.includes("path"));

    const ok = async (what, tool, input, test) => {
      const answer = await lm.call(tool, input);
      check(`${name}: ${what}`, answer.error === undefined && test(answer.text), answer.error ?? answer.text.slice(0, 400));
      return answer;
    };

    await ok("oxabl_check lists the finding of a file", "oxabl_check", { path: "lint.p" }, (t) => /lint\.p:1:\d+: warning LINT0002: unused variable `iUnused`/.test(t));
    await ok("oxabl_check of the workspace says how many files it checked", "oxabl_check", {}, (t) => /Checked \d+ of \d+ files/.test(t) && t.includes("iUnused"));
    await ok("oxabl_explain lists the routine and its table", "oxabl_explain", { path: "main.p" }, (t) => t.includes("unit procedure greet") && /customer/i.test(t));
    await ok("oxabl_effects lists the routine that reads the table", "oxabl_effects", { table: "Customer" }, (t) => t.includes("main.p:2  procedure greet: read NO-LOCK"));
    await ok("oxabl_expand shows the text of the include in place of its reference", "oxabl_expand", { path: "main.p" }, (t) => t.includes("DEFINE VARIABLE giCount") && !t.includes("{defs.i}"));

    const run = lineCol(MAIN, "RUN greet", 5);
    await ok("oxabl_definition by position goes to the procedure", "oxabl_definition", { path: "main.p", ...run }, (t) => t.includes("main.p:2:11  PROCEDURE greet:"));
    await ok("oxabl_references by position lists the declaration and the call", "oxabl_references", { path: "main.p", ...run }, (t) => t.startsWith("2 references:") && t.includes("main.p:7:5"));
    await ok("oxabl_references with include_declaration false leaves the declaration out", "oxabl_references", { path: "main.p", ...run, include_declaration: false }, (t) => t.startsWith("1 reference:") && !t.includes("main.p:2:11"));
    await ok("oxabl_definition by name and file goes to the procedure", "oxabl_definition", { name: "greet", path: "main.p" }, (t) => t.includes("main.p:2:11  PROCEDURE greet:"));
    await ok("oxabl_references by name alone finds the declaration in the workspace", "oxabl_references", { name: "greet" }, (t) => t.startsWith("2 references:"));

    await ok("oxabl_build returns the message of the compiler", "oxabl_build", { path: "fail.p" }, (t) => t.includes("FAKE-FAIL") && t.includes("1234") && t.includes("fail.p:1:") && t.includes("No r-code was written"));
    await ok("oxabl_build says the compiler found nothing in a clean file", "oxabl_build", { path: "main.p" }, (t) => t.includes("The compiler found nothing in"));
    check(`${name}: oxabl_build wrote no r-code`, !fs.existsSync(path.join(profile.workspace, "build")), "a build directory exists");

    const many = await ok("a long answer is bounded and says it is cut", "oxabl_check", { path: "many.p" }, (t) => bytes(t) <= 32 * 1024 && t.includes("[output truncated:"));
    check(`${name}: the cut answer holds at most 32 KiB`, bytes(many.text ?? "") <= 32 * 1024, `${bytes(many.text ?? "")} bytes`);

    const bad = async (what, tool, input, expected) => {
      const answer = await lm.call(tool, input);
      check(`${name}: ${what}`, typeof answer.error === "string" && answer.error.includes(expected), JSON.stringify(answer).slice(0, 300));
    };
    await bad("a missing required input is an error that names it", "oxabl_expand", {}, "`path` is required");
    await bad("a position below 1 is refused", "oxabl_definition", { path: "main.p", line: 0, column: 1 }, "`line` must be at least 1");
    await bad("an input the tool does not take is refused", "oxabl_check", { path: "lint.p", line: 3 }, "`line` is not an input of this tool");
    await bad("a question with no position and no name is refused", "oxabl_references", {}, "give a position");
    await bad("a file outside the workspace is the error of the server", "oxabl_expand", { path: "/etc/passwd" }, "is outside the workspace");
    await bad("a name with a file outside the folder is refused, and says nothing of the file", "oxabl_definition", { name: "root", path: "/etc/passwd" }, "is outside the workspace folder");
    await bad("a name with a link to a file outside the folder is refused", "oxabl_references", { name: "root", path: "link.p" }, "is outside the workspace folder");
    await bad("a file outside the folder is not compiled", "oxabl_build", { path: "/etc/passwd" }, "is outside the workspace folder");
    await bad("a link to a file outside the folder is not compiled", "oxabl_build", { path: "link.p" }, "is outside the workspace folder");
    await bad("a name that is not in the file is an error", "oxabl_definition", { name: "nosuchname", path: "main.p" }, "does not appear as code in main.p");
    await bad("a name that the workspace does not declare is an error", "oxabl_definition", { name: "nosuchname" }, "no declaration named `nosuchname`");
  });

  await session(ctx, `${name}-no-config`, { config: undefined }, async (lm) => {
    await waitFor("the tools to be registered", async () => (await lm.list()).tools?.length === TOOLS.length, { timeout: 60_000, interval: 500 });
    const check1 = await lm.call("oxabl_check", { path: "lint.p" });
    check(`${name}: a workspace with no oxabl.toml is checked with the defaults`, /unused variable `iUnused`/.test(check1.text ?? ""), JSON.stringify(check1).slice(0, 300));
    const build = await lm.call("oxabl_build", { path: "main.p" });
    check(
      `${name}: oxabl_build says that no worker command is configured`,
      build.error === undefined && build.text.includes("no worker command is configured") && build.text.includes("oxabl_check"),
      JSON.stringify(build).slice(0, 300),
    );
  });

  const untrusted = {
    "security.workspace.trust.enabled": true,
    "security.workspace.trust.startupPrompt": "never",
    "security.workspace.trust.banner": "never",
    "security.workspace.trust.emptyWindow": false,
  };
  await session(ctx, `${name}-untrusted`, { config: configWith(fake), settings: untrusted, launchOptions: { untrusted: true } }, async (lm) => {
    await waitFor("the tools to be registered", async () => (await lm.list()).tools?.length === TOOLS.length, { timeout: 60_000, interval: 500 });
    const analysis = await lm.call("oxabl_check", { path: "lint.p" });
    check(`${name}: an untrusted workspace is still checked`, /unused variable `iUnused`/.test(analysis.text ?? ""), JSON.stringify(analysis).slice(0, 300));
    const build = await lm.call("oxabl_build", { path: "fail.p" });
    check(
      `${name}: an untrusted workspace is not compiled`,
      build.error === undefined && build.text.includes("needs a trusted workspace") && !build.text.includes("FAKE-FAIL"),
      JSON.stringify(build).slice(0, 300),
    );
  });
}
