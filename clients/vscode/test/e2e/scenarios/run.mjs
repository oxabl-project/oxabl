import { spawnSync } from "node:child_process";
import fs from "node:fs";
import path from "node:path";
import { bodyText, runCommand, screenshot, waitForLanguage } from "../lib/editor.mjs";
import { stopDaemons } from "../lib/daemon.mjs";
import { startFakeGitHub } from "../lib/fake-github.mjs";
import { check, sleep, waitFor } from "../lib/report.mjs";
import { installVsix, launch, makeProfile } from "../lib/vscode.mjs";

// A real `oxabl` (OXABL_E2E_OXABL) in a real VS Code, with the fake AVM as the OpenEdge runtime:
// "oxabl: Run Program" starts a session in a terminal that shows the output of the program and its exit
// code, with the PROPATH of the project. The first run of a command from oxabl.toml asks; a changed
// command asks again; a missing installation gives one message; r-code older than its source is a warning;
// an untrusted workspace runs nothing.
// OXABL_E2E_RUNTIME names a short directory: VS Code's own socket must fit in 107 characters.

const until = (what, fn, timeout = 30_000) =>
  waitFor(what, fn, { timeout, interval: 300 })
    .then(() => true)
    .catch(() => false);

/** The fake AVM, built next to the `oxabl` binary under test. */
function fakeAvm(oxabl) {
  const profileDir = path.dirname(path.resolve(oxabl));
  const target = path.dirname(profileDir);
  const built = spawnSync("cargo", ["build", "--quiet", "-p", "oxabl_fake_avm", "--target-dir", target], { stdio: "inherit" });
  if (built.status !== 0) throw new Error("cargo build -p oxabl_fake_avm failed");
  return path.join(profileDir, "oxabl_fake_avm");
}

/** The text of the terminal that shows. The DOM renderer is on (`terminal.integrated.gpuAcceleration`), so the rows are text. */
const terminalText = (page) =>
  page.evaluate(() => {
    const shown = [...document.querySelectorAll(".xterm-rows")].filter((rows) => rows.offsetParent !== null);
    return shown.map((rows) => [...rows.children].map((row) => row.textContent.replace(/ /g, " ").trimEnd()).join("\n")).join("\n----\n");
  });

const dialogText = (page) => page.locator(".monaco-dialog-box").first().innerText({ timeout: 100 }).catch(() => "");

/**
 * The text of the dialog once it holds every part, or what it holds at the time limit. VS Code can show the title
 * before the detail, so a check of the detail waits for it.
 */
async function dialogWith(page, ...parts) {
  let text = "";
  await until("the dialog", async () => {
    text = await dialogText(page);
    return parts.every((part) => text.includes(part));
  });
  return text;
}

const toastTexts = (page) => page.locator(".notifications-toasts .notification-list-item-message").allTextContents();

/** `command: null` leaves the worker command out, so the session is the default `_progres` of the installation. */
function toml(fake, { command, startup = "start.p", env = "TERM = \"dumb\"" } = {}) {
  const worker = command === null ? undefined : (command ?? `[${JSON.stringify(fake)}, "{program}", "--env", "{root}/env.json"]`);
  return [
    '[workspace]\nname = "run"\n[workspace.preprocessor]\nproversion = "12.8"\n',
    '[workspace.sources]\ndirectories = ["src"]\ninclude_paths = ["src"]\n',
    '[build]\noutput = "build/r"\n',
    `[build.workers]\n${worker ? `command = ${worker}\n` : ""}env = { ${env} }\n`,
    `[run]\nstartup = "${startup}"\n`,
  ].join("\n");
}

function writeProject(profile, files) {
  for (const [file, text] of Object.entries(files)) {
    fs.mkdirSync(path.dirname(path.join(profile.workspace, file)), { recursive: true });
    fs.writeFileSync(path.join(profile.workspace, file), text);
  }
}

function environment(name) {
  const oxabl = process.env.OXABL_E2E_OXABL;
  if (!oxabl) throw new Error("OXABL_E2E_OXABL must name the oxabl binary");
  if (!process.env.OXABL_E2E_RUNTIME) throw new Error("OXABL_E2E_RUNTIME must name a short directory");
  const runtimeDir = path.resolve(process.env.OXABL_E2E_RUNTIME);
  fs.mkdirSync(runtimeDir, { recursive: true, mode: 0o700 });
  return { oxabl, runtimeDir, fake: fakeAvm(oxabl), name };
}

const SETTINGS = (oxabl) => ({
  "oxabl.updates": "off",
  "oxabl.server.path": path.resolve(oxabl),
  "oxabl.build.enable": false,
  "terminal.integrated.gpuAcceleration": "off",
  "window.dialogStyle": "custom",
});

/** The question the first run of a command asks, and its button. */
async function answer(page, button) {
  await page.locator(".monaco-dialog-box .dialog-buttons .monaco-button", { hasText: button }).first().click({ timeout: 15_000 });
}

export async function runProgram(ctx) {
  const { oxabl, runtimeDir, fake, name } = environment("run");
  const profile = makeProfile(name, { settings: SETTINGS(oxabl) });
  const files = {
    "oxabl.toml": toml(fake),
    "env.json": "{}",
    "src/a.p": "/* FAKE-SAY hello from a */\n",
    "src/b.p": "/* FAKE-SAY hello from b */\n",
    "src/start.p": "/* FAKE-SAY started */\n",
  };
  writeProject(profile, files);
  installVsix(ctx.exe, profile, ctx.vsix);
  const server = await startFakeGitHub();
  const vs = await launch(ctx.exe, profile, {
    open: ["src/a.p"],
    env: { OXABL_UPDATE_API_URL: server.url, XDG_RUNTIME_DIR: runtimeDir, DLC: "" },
  });
  const page = vs.page;
  try {
    const lang = await waitForLanguage(page, "ABL");
    check(`${name}: the language is ABL`, lang.ok, `status bar shows ${lang.seen}`);

    // 1. The first run asks, and shows the command.
    await runCommand(page, "oxabl: Run Program");
    const title = "Run this command from oxabl.toml?";
    const question = await dialogWith(page, title, "-b -p a.p", "PROPATH=", "TERM=dumb");
    const asked = question.includes(title);
    check(`${name}: the first run asks before it starts the command`, asked, question);
    check(`${name}: the question shows the command with the program and the batch flag`, question.includes("oxabl_fake_avm") && question.includes("-b -p a.p"), question);
    check(`${name}: the question shows the variables the session gets`, question.includes("PROPATH=") && question.includes("TERM=dumb"), question);
    await screenshot(page, `${name}-question`);
    await answer(page, "Run");

    // 2. The terminal shows the output of the program, the PROPATH search and the exit code.
    let text = "";
    const shown = await until("the output", async () => (text = await terminalText(page)).includes("[oxabl] exited with code"), 60_000);
    check(`${name}: the terminal shows what the program said`, text.includes("SAYS hello from a"), text);
    check(`${name}: the program was found on the PROPATH and run`, text.includes("RUN a.p") && text.includes("/src/a.p"), text);
    check(`${name}: the terminal shows the exit code`, shown && text.includes("[oxabl] exited with code 0"), text);
    await screenshot(page, `${name}-output`);

    // 3. The approval holds for another program of the same command: no question.
    await page.locator(".explorer-folders-view .monaco-list-row", { hasText: "b.p" }).first().dblclick({ timeout: 15_000 });
    await until("b.p in the editor", async () => (await page.locator(".tab.active").allTextContents()).some((t) => t.startsWith("b.p")));
    await runCommand(page, "oxabl: Run Program");
    const second = await until("the second output", async () => (text = await terminalText(page)).includes("SAYS hello from b"), 60_000);
    await screenshot(page, `${name}-second-run`);
    check(`${name}: the same command runs another program with no question`, second && !(await dialogText(page)).includes("Run this command"), text);
    check(`${name}: the second run shows its exit code too`, text.includes("[oxabl] exited with code 0"), text);

    // 4. The startup procedure of [run] runs, and a program the runtime does not find ends with exit code 1.
    writeProject(profile, { "oxabl.toml": toml(fake, { startup: "missing.p" }) });
    await sleep(500);
    await runCommand(page, "oxabl: Run Startup Procedure");
    const failed = await until("the failure", async () => (text = await terminalText(page)).includes("[oxabl] exited with code 1"), 60_000);
    check(`${name}: a program that the runtime does not find shows its message and exit code 1`, failed && text.includes('"missing.p" was not found'), text);
    check(`${name}: the startup procedure of [run] is the program of the run`, !(await dialogText(page)).includes("Run this command"), text);

    // 5. A changed command asks again, and a refusal starts nothing.
    writeProject(profile, { "oxabl.toml": toml(fake, { env: 'TERM = "dumb", LD_PRELOAD = "/tmp/x.so"' }) });
    await sleep(500);
    const before = await terminalText(page);
    await runCommand(page, "oxabl: Run Startup Procedure");
    const again = await until("the second question", async () => (await dialogText(page)).includes("LD_PRELOAD=/tmp/x.so"));
    check(`${name}: a changed command asks again and shows the new variable`, again, await dialogText(page));
    await page.keyboard.press("Escape");
    await sleep(1500);
    check(`${name}: a refused command starts no session`, (await terminalText(page)) === before, await terminalText(page));

    // 6. A missing OpenEdge install gives one message and starts nothing. The command is the default one
    // (`_progres`), with no DLC and no OpenEdge on the PATH.
    writeProject(profile, { "oxabl.toml": toml(fake, { command: null }) });
    await sleep(500);
    await runCommand(page, "oxabl: Run Startup Procedure");
    const message = await until("the message", async () => (await toastTexts(page)).some((t) => t.includes("OpenEdge was not found")));
    const seen = await toastTexts(page);
    check(`${name}: a missing installation gives one clear message`, message && seen.filter((t) => t.includes("oxabl")).length === 1 && seen.some((t) => t.includes("`_progres`") && t.includes("DLC")), JSON.stringify(seen));
    check(`${name}: a missing installation asks nothing`, !(await dialogText(page)).includes("Run this command"));
    await screenshot(page, `${name}-missing-install`);

    // 7. The Data Dictionary starts with `-p _dict.p`.
    writeProject(profile, { "oxabl.toml": toml(fake) });
    await sleep(500);
    await runCommand(page, "oxabl: Open Data Dictionary");
    const tools = await dialogWith(page, title, "-p _dict.p");
    check(`${name}: the Data Dictionary starts the character tool with the project settings`, tools.includes("-p _dict.p") && !tools.includes(" -b "), tools);
    await answer(page, "Run");
    const tool = await until("the tool output", async () => (text = await terminalText(page)).includes('"_dict.p" was not found'), 60_000);
    check(`${name}: the tool session shows its output and exit code`, tool && text.includes("[oxabl] exited with code 1"), text);

    // 8. R-code that is older than its source is a warning with the file.
    const stale = path.join(profile.workspace, "build/r/b.r");
    writeProject(profile, { "build/r/b.r": "r-code" });
    const past = new Date(Date.now() - 600_000);
    fs.utimesSync(stale, past, past);
    await runCommand(page, "oxabl: Run Program");
    const warned = await until("the warning", async () => (await toastTexts(page)).some((t) => t.includes("build/r/b.r is older than its source src/b.p")));
    check(`${name}: old r-code gives a warning that names the r-code and its source`, warned, JSON.stringify(await toastTexts(page)));
    check(`${name}: no file of the project changed`, fs.readFileSync(path.join(profile.workspace, "src/a.p"), "utf8") === files["src/a.p"]);
    check(`${name}: the page never shows a stack trace`, !(await bodyText(page)).includes("    at "));
  } finally {
    await vs.close();
    await sleep(1500);
    await stopDaemons(name, runtimeDir);
    await server.close();
  }
}

export async function runUntrusted(ctx) {
  const { oxabl, runtimeDir, fake, name } = environment("run-untrusted");
  const profile = makeProfile(name, {
    settings: {
      ...SETTINGS(oxabl),
      "security.workspace.trust.enabled": true,
      "security.workspace.trust.startupPrompt": "never",
      "security.workspace.trust.banner": "never",
      "security.workspace.trust.emptyWindow": false,
    },
  });
  writeProject(profile, { "oxabl.toml": toml(fake), "env.json": "{}", "src/a.p": "/* FAKE-SAY hello from a */\n" });
  installVsix(ctx.exe, profile, ctx.vsix);
  const server = await startFakeGitHub();
  const vs = await launch(ctx.exe, profile, {
    open: ["src/a.p"],
    untrusted: true,
    env: { OXABL_UPDATE_API_URL: server.url, XDG_RUNTIME_DIR: runtimeDir },
  });
  const page = vs.page;
  try {
    await waitForLanguage(page, "ABL");
    await runCommand(page, "oxabl: Run Program");
    const refused = await until("the refusal", async () => (await toastTexts(page)).some((t) => t.includes("needs a trusted workspace")));
    check(`${name}: an untrusted workspace refuses to run and says why`, refused, JSON.stringify(await toastTexts(page)));
    await sleep(2000);
    check(`${name}: no question and no terminal`, !(await dialogText(page)).includes("Run this command") && (await page.locator(".xterm-rows").count()) === 0);
    await runCommand(page, "oxabl: Open Data Dictionary");
    await sleep(1500);
    check(`${name}: a tool does not start either`, (await page.locator(".xterm-rows").count()) === 0 && !(await dialogText(page)).includes("Run this command"));
  } finally {
    await vs.close();
    await sleep(1500);
    await stopDaemons(name, runtimeDir);
    await server.close();
  }
}
