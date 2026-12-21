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
// (`oxabl mcp` gives the same ones), bounded; a bad input is an error that names the input; `oxabl_compile`
// compiles with the fake AVM, says so when no worker command is configured, and does not compile in an
// untrusted workspace. `oxabl_xref`, `oxabl_listing` and `oxabl_debug_listing` show the compiler's views.
// `oxabl_build` runs `oxabl build`: it writes r-code, a second call compiles nothing, named files and what
// reaches them compile, the compiler messages of a failed unit are listed, a cancel stops the build and its
// workers, and a build never runs beside the build loop of the editor. A file outside the folder, or a link to one, is refused before it is read or compiled. OXABL_E2E_RUNTIME names a short directory: VS Code's own socket must fit in 107 characters.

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

const configWith = (fake, workerEnv = "") =>
  [
    '[workspace]\nname = "lm-tools"\n[workspace.preprocessor]\nproversion = "12.8"\n',
    '[workspace.sources]\ninclude_paths = ["."]\n',
    '[workspace.schema]\nfiles = ["shop.df"]\n',
    '[build]\noutput = "build/r"\n',
    `[build.workers]\ncommand = [${JSON.stringify(fake)}, "{program}", "--env", "{root}/env.json"]\ncount = 1\ncancel_grace = "5s"\n${workerEnv}`,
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
    /** Cancels the call after `ms`, as an agent that gives up on a tool does. */
    cancelled: (name, input, ms) => ask({ op: "invoke", name, input, cancelAfterMs: ms }),
  };
}

const bytes = (text) => Buffer.byteLength(text, "utf8");

async function session(ctx, name, { config, settings = {}, launchOptions = {}, omit = [], add = {}, noLink = false }, body) {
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
      // With the driver's test key: approve the confirmation that `oxabl_compile` asks for.
      "chat.tools.global.autoApprove": true,
      ...settings,
    },
  });
  const toml = typeof config === "function" ? config(profile.workspace) : config;
  for (const [file, text] of Object.entries({ ...files(toml), ...add })) {
    if (omit.includes(file)) continue;
    fs.mkdirSync(path.dirname(path.join(profile.workspace, file)), { recursive: true });
    fs.writeFileSync(path.join(profile.workspace, file), text);
  }
  // A link in the folder to a file outside it: a tool must follow the link before it decides.
  if (!noLink) fs.symlinkSync("/etc/passwd", path.join(profile.workspace, "link.p"));
  installVsix(ctx.exe, profile, ctx.vsix);
  const requests = path.join(profile.root, "lm-requests");
  fs.mkdirSync(requests, { recursive: true });
  const server = await startFakeGitHub();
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

/** The build cache is off, so a unit compiles in every run (the cache of the machine would give it). */
const NO_CACHE = { "oxabl.build.args": ["--no-cache"] };

/** The pids of the `oxabl build` processes of the project in `root` that build (`--events`; a read of the configuration is no build). */
function buildProcesses(root) {
  const real = fs.realpathSync(root);
  const found = [];
  for (const pid of fs.readdirSync("/proc").filter((name) => /^\d+$/.test(name))) {
    try {
      const args = fs.readFileSync(`/proc/${pid}/cmdline`, "utf8").split("\0");
      const at = args.indexOf("--root");
      if (path.basename(args[0]).startsWith("oxabl") && args[1] === "build" && args.includes("--events") && at > 0 && fs.realpathSync(args[at + 1]) === real) {
        found.push(pid);
      }
    } catch {
      // The process ended while it was read.
    }
  }
  return found;
}

/** Counts the `oxabl build` processes of `root` every 40 ms until `stop` is called, and keeps the most. */
function watchBuilds(root) {
  const seen = { most: 0, samples: 0 };
  const timer = setInterval(() => {
    seen.most = Math.max(seen.most, buildProcesses(root).length);
    seen.samples++;
  }, 40);
  return { seen, stop: () => clearInterval(timer) };
}

/** The compile names that the fake AVM logged: its other lines (start, exit, schema, raw) are no compiles. */
const readLog = (file) =>
  (fs.existsSync(file) ? fs.readFileSync(file, "utf8").split("\n").filter(Boolean) : [])
    .map((line) => line.slice(line.indexOf(" ") + 1))
    .filter((what) => what !== "start" && what !== "exit" && !what.startsWith("schema ") && !what.startsWith("raw "));

const TOOLS = [
  "oxabl_check",
  "oxabl_explain",
  "oxabl_effects",
  "oxabl_table_usage",
  "oxabl_field_usage",
  "oxabl_index_usage",
  "oxabl_schema_diff",
  "oxabl_what_if",
  "oxabl_expand",
  "oxabl_references",
  "oxabl_definition",
  "oxabl_compile",
  "oxabl_xref",
  "oxabl_listing",
  "oxabl_debug_listing",
  "oxabl_build",
];

export async function lmTools(ctx) {
  const name = "lm-tools";
  const fake = fakeAvm(process.env.OXABL_E2E_OXABL ?? "");
  await session(ctx, name, { config: configWith(fake) }, async (lm, profile) => {
    const listed = await waitFor("the tools to be registered", async () => {
      const answer = await lm.list();
      return answer.tools?.length === TOOLS.length ? answer : undefined;
    }, { timeout: 60_000, interval: 500 });
    const byName = Object.fromEntries(listed.tools.map((t) => [t.name, t]));
    check(`${name}: all the tools are registered`, TOOLS.every((t) => byName[t]), Object.keys(byName).join(", "));
    check(
      `${name}: each tool has an input schema and a description`,
      listed.tools.every((t) => t.inputSchema?.type === "object" && t.description.length > 40),
      JSON.stringify(listed.tools.map((t) => [t.name, t.inputSchema?.type])),
    );
    check(`${name}: oxabl_compile requires a path`, byName.oxabl_compile?.inputSchema?.required?.includes("path"));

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

    await ok("oxabl_compile returns the message of the compiler", "oxabl_compile", { path: "fail.p" }, (t) => t.includes("FAKE-FAIL") && t.includes("1234") && t.includes("fail.p:1:") && t.includes("No r-code was written"));
    await ok("oxabl_compile says the compiler found nothing in a clean file", "oxabl_compile", { path: "main.p" }, (t) => t.includes("The compiler found nothing in"));
    await ok("oxabl_xref shows the XREF of the compiler", "oxabl_xref", { path: "main.p" }, (t) => t.startsWith("The compiler's xref view of main.p. No r-code was written.\n---\n") && t.includes("INCLUDE defs.i"));
    await ok("oxabl_listing shows the listing of the compiler", "oxabl_listing", { path: "main.p" }, (t) => t.startsWith("The compiler's listing view of main.p. No r-code was written.\n---\n") && t.includes("main.p"));
    await ok("oxabl_debug_listing shows the source with the include expanded", "oxabl_debug_listing", { path: "main.p" }, (t) => t.startsWith("The compiler's debug-list view of main.p. No r-code was written.\n---\n") && t.includes("giCount"));
    await ok("a view says the messages of the compiler before the text", "oxabl_xref", { path: "fail.p" }, (t) => t.includes("fail.p:1:1: error: FAKE-FAIL (1234)"));
    check(`${name}: oxabl_compile and the views wrote no r-code`, !fs.existsSync(path.join(profile.workspace, "build")), "a build directory exists");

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
    await bad("a file outside the folder is not compiled", "oxabl_compile", { path: "/etc/passwd" }, "is outside the workspace folder");
    await bad("a link to a file outside the folder is not compiled", "oxabl_compile", { path: "link.p" }, "is outside the workspace folder");
    for (const view of ["oxabl_xref", "oxabl_listing", "oxabl_debug_listing"]) {
      await bad(`${view} compiles no file outside the folder`, view, { path: "/etc/passwd" }, "is outside the workspace folder");
      await bad(`${view} compiles no link to a file outside the folder`, view, { path: "link.p" }, "is outside the workspace folder");
    }
    await bad("oxabl_build builds no file outside the folder", "oxabl_build", { files: ["/etc/passwd"] }, "is outside the workspace folder");
    await bad("oxabl_build builds no link to a file outside the folder", "oxabl_build", { files: ["link.p"] }, "is outside the workspace folder");
    await bad("oxabl_build takes files and no path", "oxabl_build", { path: "main.p" }, "`path` is not an input of this tool");
    await bad("oxabl_build takes a list of files", "oxabl_build", { files: "main.p" }, "`files` must be a list of strings");
    await bad("a name that is not in the file is an error", "oxabl_definition", { name: "nosuchname", path: "main.p" }, "does not appear as code in main.p");
    await bad("a name that the workspace does not declare is an error", "oxabl_definition", { name: "nosuchname" }, "no declaration named `nosuchname`");
  });

  await session(ctx, `${name}-no-config`, { config: undefined }, async (lm) => {
    await waitFor("the tools to be registered", async () => (await lm.list()).tools?.length === TOOLS.length, { timeout: 60_000, interval: 500 });
    const check1 = await lm.call("oxabl_check", { path: "lint.p" });
    check(`${name}: a workspace with no oxabl.toml is checked with the defaults`, /unused variable `iUnused`/.test(check1.text ?? ""), JSON.stringify(check1).slice(0, 300));
    const build = await lm.call("oxabl_compile", { path: "main.p" });
    check(
      `${name}: oxabl_compile says that no worker command is configured`,
      build.error === undefined && build.text.includes("no worker command is configured") && build.text.includes("oxabl_check"),
      JSON.stringify(build).slice(0, 300),
    );
    const views = await lm.call("oxabl_xref", { path: "main.p" });
    check(
      `${name}: a view says that no worker command is configured`,
      views.error === undefined && views.text.includes("no worker command is configured") && views.text.includes("oxabl_xref did not compile"),
      JSON.stringify(views).slice(0, 300),
    );
    const none = await lm.call("oxabl_build", {});
    check(
      `${name}: oxabl_build builds nothing in a folder with no project that builds, and says why`,
      none.error === undefined && none.text.includes("oxabl_build did not build") && none.text.includes("[build.workers].command"),
      JSON.stringify(none).slice(0, 300),
    );
  });

  const untrusted = {
    "security.workspace.trust.enabled": true,
    "security.workspace.trust.startupPrompt": "never",
    "security.workspace.trust.banner": "never",
    "security.workspace.trust.emptyWindow": false,
  };
  await session(ctx, `${name}-untrusted`, { config: configWith(fake), settings: untrusted, launchOptions: { untrusted: true } }, async (lm, profile) => {
    await waitFor("the tools to be registered", async () => (await lm.list()).tools?.length === TOOLS.length, { timeout: 60_000, interval: 500 });
    const analysis = await lm.call("oxabl_check", { path: "lint.p" });
    check(`${name}: an untrusted workspace is still checked`, /unused variable `iUnused`/.test(analysis.text ?? ""), JSON.stringify(analysis).slice(0, 300));
    const build = await lm.call("oxabl_compile", { path: "fail.p" });
    check(
      `${name}: an untrusted workspace is not compiled`,
      build.error === undefined && build.text.includes("needs a trusted workspace") && !build.text.includes("FAKE-FAIL"),
      JSON.stringify(build).slice(0, 300),
    );
    for (const [tool, input] of [["oxabl_xref", { path: "fail.p" }], ["oxabl_listing", { path: "fail.p" }], ["oxabl_debug_listing", { path: "fail.p" }], ["oxabl_build", {}]]) {
      const answer = await lm.call(tool, input);
      check(
        `${name}: ${tool} does nothing in an untrusted workspace`,
        answer.error === undefined && answer.text.includes("needs a trusted workspace") && !answer.text.includes("FAKE-FAIL"),
        JSON.stringify(answer).slice(0, 300),
      );
    }
    check(`${name}: no r-code was written`, !fs.existsSync(path.join(profile.workspace, "build")), "a build directory exists");
  });

  await buildSession(ctx, name, fake);
  await loopSession(ctx, name, fake);
}

/** `oxabl_build` against the fake AVM: r-code, an idle second call, named files, messages, and a cancel. */
async function buildSession(ctx, name, fake) {
  const config = (ws) => configWith(fake, `env = { FAKE_AVM_LOG = ${JSON.stringify(path.join(ws, "fake.log"))} }\n`);
  await session(ctx, `${name}-build`, { config, omit: ["fail.p", "many.p"], noLink: true, settings: NO_CACHE }, async (lm, profile) => {
    const ws = profile.workspace;
    const log = path.join(ws, "fake.log");
    await waitFor("the tools to be registered", async () => (await lm.list()).tools?.length === TOOLS.length, { timeout: 60_000, interval: 500 });
    const build = async (what, input, test) => {
      const answer = await lm.call("oxabl_build", input);
      check(`${name}: ${what}`, answer.error === undefined && test(answer.text), answer.error ?? answer.text.slice(0, 500));
      return answer;
    };

    await build("the first build compiles the units and writes r-code", {}, (t) => /succeeded: 2 compiled, 0 fetched from a cache, 0 up to date, 0 failed\./.test(t));
    check(`${name}: the r-code is in the output of the project`, fs.existsSync(path.join(ws, "build/r/main.r")) && fs.existsSync(path.join(ws, "build/r/lint.r")), "no r-code");
    const first = readLog(log).length;
    check(`${name}: the fake compiled each unit once`, first === 2, `${first} compiles`);

    await build("a second build with nothing changed compiles nothing", {}, (t) => /succeeded: 0 compiled, 0 fetched from a cache, 2 up to date, 0 failed\./.test(t));
    check(`${name}: the second build started no compile`, readLog(log).length === first, `${readLog(log).length} compiles`);

    await build("a named file compiles although nothing changed", { files: ["lint.p"] }, (t) => t.includes("1 compiled") && t.includes("1 named file treated as changed"));
    check(`${name}: only the named file compiled`, readLog(log).length === first + 1, `${readLog(log).length} compiles`);

    await build("a named include compiles the unit that includes it", { files: ["defs.i"] }, (t) => t.includes("1 compiled") && t.includes("1 named file treated as changed"));
    check(`${name}: the includer compiled and not the other unit`, readLog(log).length === first + 2, `${readLog(log).length} compiles`);

    fs.writeFileSync(path.join(ws, "fail.p"), "/* FAKE-FAIL */\nMESSAGE 1.\n");
    await build(
      "the compiler messages of a failed unit are listed with the file, line, number and text",
      {},
      (t) => /failed: .* 1 failed\./.test(t) && t.includes("failed: fail.p\n  fail.p:1:1: error: FAKE-FAIL (1234)"),
    );
    fs.rmSync(path.join(ws, "fail.p"));

    // A cancel: four slow units on one worker, and the call is cancelled after 3.5 s.
    for (let n = 1; n <= 4; n++) fs.writeFileSync(path.join(ws, `slow${n}.p`), "/* FAKE-SLOW */\nMESSAGE 1.\n");
    const before = readLog(log).length;
    const watch = watchBuilds(ws);
    const cancelled = await lm.cancelled("oxabl_build", {}, 3500);
    watch.stop();
    check(`${name}: a cancelled call is an error of the tool`, typeof cancelled.error === "string", JSON.stringify(cancelled).slice(0, 300));
    check(`${name}: the build was running when the call was cancelled`, watch.seen.most >= 1, `most processes seen: ${watch.seen.most}`);
    await waitFor("the build process to end after the cancel", () => buildProcesses(ws).length === 0, { timeout: 30_000, interval: 200 });
    const compiled = readLog(log).length - before;
    check(`${name}: the cancel stopped the build before it compiled the four slow units`, compiled < 4, `${compiled} compiles after the cancel was sent`);
    for (let n = 1; n <= 4; n++) fs.rmSync(path.join(ws, `slow${n}.p`));
    await build("the root is free after a cancel: the next build runs", {}, (t) => t.includes("succeeded"));
  });
}

/** The build loop of the editor builds the project at open; a tool build waits for it and never runs beside it. */
async function loopSession(ctx, name, fake) {
  const config = (ws) => configWith(fake, `env = { FAKE_AVM_LOG = ${JSON.stringify(path.join(ws, "fake.log"))} }\n`);
  const add = Object.fromEntries([1, 2, 3].map((n) => [`slow${n}.p`, "/* FAKE-SLOW */\nMESSAGE 1.\n"]));
  await session(ctx, `${name}-loop`, { config, omit: ["fail.p", "many.p"], noLink: true, add, settings: { ...NO_CACHE, "oxabl.build.enable": true } }, async (lm, profile) => {
    const ws = profile.workspace;
    const log = path.join(ws, "fake.log");
    await waitFor("the tools to be registered", async () => (await lm.list()).tools?.length === TOOLS.length, { timeout: 60_000, interval: 500 });
    await waitFor("the build loop to compile the first unit", () => readLog(log).length >= 1, { timeout: 60_000, interval: 100 });
    const watch = watchBuilds(ws);
    const answer = await lm.call("oxabl_build", {});
    watch.stop();
    check(
      `${name}: a tool build waits for the build of the loop, and then finds nothing to compile`,
      answer.error === undefined && /succeeded: 0 compiled, 0 fetched from a cache, 5 up to date, 0 failed\./.test(answer.text),
      answer.error ?? answer.text.slice(0, 400),
    );
    check(`${name}: two builds of the root never ran at once`, watch.seen.most === 1, `most processes seen: ${watch.seen.most} in ${watch.seen.samples} samples`);
    check(`${name}: each unit compiled once: the tool build did not stop the loop's`, readLog(log).length === 5, `${readLog(log).length} compiles`);
  });
}
