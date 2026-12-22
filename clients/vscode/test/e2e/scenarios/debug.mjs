import { spawnSync } from "node:child_process";
import fs from "node:fs";
import path from "node:path";
import { bodyText, runCommand, screenshot, waitForLanguage } from "../lib/editor.mjs";
import { stopDaemons } from "../lib/daemon.mjs";
import { startFakeGitHub } from "../lib/fake-github.mjs";
import { check, sleep, waitFor } from "../lib/report.mjs";
import { installVsix, launch, makeProfile } from "../lib/vscode.mjs";

// A real `oxabl` (OXABL_E2E_OXABL) in a real VS Code, with the fake AVM (`oxabl_fake_avm`, which speaks the
// debug protocol) as the OpenEdge runtime of oxabl.toml: "oxabl: Debug Program" asks before it starts the
// command of oxabl.toml, starts `oxabl debug-adapter`, and the editor stops at a breakpoint, shows the call
// stack, steps, continues to the end and shows the output of the program in the Debug Console. Stop ends
// the AVM. An untrusted workspace starts no adapter and no AVM.
// OXABL_E2E_RUNTIME names a short directory: VS Code's own socket must fit in 107 characters.

const until = (what, fn, timeout = 30_000) =>
  waitFor(what, fn, { timeout, interval: 250 })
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

// The line numbers matter: the scenario sets its breakpoint on line 10 and steps through `sub1`.
const MAIN = [
  "DEFINE VARIABLE iOut AS INTEGER NO-UNDO.", // 1
  "", // 2
  "PROCEDURE sub1:", // 3
  "    DEFINE INPUT PARAMETER ipName AS CHARACTER NO-UNDO.", // 4
  "    iOut = LENGTH(ipName).", // 5
  "    iOut = iOut + 1.", // 6
  "END PROCEDURE.", // 7
  "", // 8
  "iOut = 1.", // 9
  'RUN sub1 (INPUT "abc").', // 10
  'MESSAGE "main done" iOut.', // 11
  "", // 12
].join("\n");

const BREAKPOINT_LINE = 10;

function toml(fake) {
  return [
    '[workspace]\nname = "debug"\n[workspace.preprocessor]\nproversion = "12.8"\n',
    '[workspace.sources]\ndirectories = ["src"]\ninclude_paths = ["src"]\n',
    '[build]\noutput = "build/r"\n',
    `[build.workers]\ncommand = [${JSON.stringify(fake)}, "{program}", "--env", "{root}/env.json"]\nenv = { TERM = "dumb" }\n`,
    '[run]\nstartup = "main.p"\n',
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
  "window.dialogStyle": "custom",
  // The session starts the Run and Debug view and the Debug Console by itself; the scenario reads both.
  "debug.openDebug": "openOnSessionStart",
  "debug.internalConsoleOptions": "openOnSessionStart",
  "debug.toolBarLocation": "docked",
  "debug.saveBeforeStart": "none",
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

async function answer(page, button) {
  await page.locator(".monaco-dialog-box .dialog-buttons .monaco-button", { hasText: button }).first().click({ timeout: 15_000 });
}

/** The rows of the Call Stack view, top frame first, as the text that shows. */
const stackRows = (page) =>
  page.evaluate(() =>
    [...document.querySelectorAll(".debug-call-stack .monaco-list-row")]
      .filter((row) => row.offsetParent !== null)
      .map((row) => row.textContent.replace(/\s+/g, " ").trim()),
  );

/** The text of the Debug Console. */
const consoleText = (page) =>
  page.evaluate(() => [...document.querySelectorAll(".repl .monaco-list-row")].map((row) => row.textContent.replace(/\s+/g, " ").trim()).join("\n"));

/** Whether the editor marks a line as the one the program stopped at. */
const markedLine = (page) => page.evaluate(() => document.querySelectorAll('.monaco-editor [class*="debug-top-stack-frame"]').length > 0);

/** The state that the Call Stack view shows ("Paused on breakpoint", "Paused on step"), or "". */
const pausedState = (page) =>
  page.evaluate(() =>
    [...document.querySelectorAll(".pane-header")]
      .map((header) => header.textContent.replace(/\s+/g, " ").trim())
      .filter((text) => text.startsWith("Call Stack"))
      .join(" "),
  );

/** The processes whose command line holds every one of `words`. */
function processes(...words) {
  const found = [];
  for (const pid of fs.readdirSync("/proc").filter((d) => /^\d+$/.test(d))) {
    try {
      const cmd = fs.readFileSync(`/proc/${pid}/cmdline`, "utf8").replaceAll("\0", " ");
      if (words.every((w) => cmd.includes(w))) found.push({ pid: Number(pid), cmd });
    } catch {}
  }
  return found;
}

/** Puts a breakpoint on `line` of the editor that has the focus: Go to Line, then F9. */
async function toggleBreakpoint(page, line) {
  await page.locator(".monaco-editor .view-lines").first().click();
  await page.keyboard.press("Control+G");
  await page.keyboard.type(String(line));
  await page.keyboard.press("Enter");
  await sleep(200);
  await page.keyboard.press("F9");
}

export async function debugProgram(ctx) {
  const { oxabl, runtimeDir, fake, name } = environment("debug");
  const profile = makeProfile(name, { settings: SETTINGS(oxabl) });
  writeProject(profile, { "oxabl.toml": toml(fake), "env.json": "{}", "src/main.p": MAIN });
  installVsix(ctx.exe, profile, ctx.vsix);
  const server = await startFakeGitHub();
  const vs = await launch(ctx.exe, profile, {
    open: ["src/main.p"],
    env: { OXABL_UPDATE_API_URL: server.url, XDG_RUNTIME_DIR: runtimeDir, DLC: "" },
  });
  const page = vs.page;
  try {
    const lang = await waitForLanguage(page, "ABL");
    check(`${name}: the language is ABL`, lang.ok, `status bar shows ${lang.seen}`);

    // 1. A breakpoint is allowed in an ABL file.
    await toggleBreakpoint(page, BREAKPOINT_LINE);
    const marked = await until("the breakpoint", async () => (await page.locator(".monaco-editor .codicon-debug-breakpoint").count()) > 0);
    check(`${name}: a breakpoint can be set in an ABL file`, marked);

    // 2. The first launch asks, and shows the command of oxabl.toml with the wrapper.
    await runCommand(page, "oxabl: Debug Program");
    const title = "Debug with this command from oxabl.toml?";
    const question = await dialogWith(page, title, "-debugReady", "TERM=dumb", "host (where the debugger connects)");
    const asked = question.includes(title);
    check(`${name}: the first debug session asks before it starts the command`, asked, question);
    check(`${name}: the question shows the command as it runs, with the wrapper in place of the program`, question.includes("oxabl_fake_avm") && question.includes("-p '(a new file in a private temporary directory)'") && !question.includes("{wrapper}'"), question);
    check(`${name}: the question shows the root, the wrapper path and the host`, ["root (for {root}):", "wrapperPath (where", "wrapperAvmPath (the wrapper", "host (where the debugger connects): 127.0.0.1"].every((line) => question.includes(line)), question);
    check(`${name}: the question shows the variables the session gets`, question.includes("TERM=dumb"), question);
    check(`${name}: the question says what the debugger adds`, question.includes("-debugReady"), question);
    await screenshot(page, `${name}-question`);
    await answer(page, "Debug");

    // 3. The program stops at the breakpoint: the editor shows the line, and the call stack the frame.
    const stopped = await until("the stop at the breakpoint", async () => (await stackRows(page)).some((r) => r.includes(`main.p${BREAKPOINT_LINE}:`)), 60_000);
    check(`${name}: the program stops at the breakpoint`, stopped, JSON.stringify(await stackRows(page)));
    check(`${name}: the view says that the program is paused on a breakpoint`, (await pausedState(page)).includes("Paused on breakpoint"), await pausedState(page));
    check(`${name}: the editor marks the line of the stop`, await markedLine(page));
    await screenshot(page, `${name}-stopped`);
    let rows = await stackRows(page);
    check(`${name}: the call stack shows one frame, main.p at line ${BREAKPOINT_LINE}`, rows.length === 1 && rows[0].includes(`main.p${BREAKPOINT_LINE}:`), JSON.stringify(rows));
    check(`${name}: the call stack hides the wrapper of the debugger`, !rows.some((r) => r.includes("oxabl_debug_wrapper")), JSON.stringify(rows));

    // 4. Step into the procedure: its frame is on top, with the caller below it.
    await page.keyboard.press("F11");
    const into = await until("the step into sub1", async () => (await stackRows(page)).some((r) => r.startsWith("sub1")));
    rows = await stackRows(page);
    check(`${name}: step into the procedure shows its frame above the caller`, into && rows.length === 2 && rows[0].startsWith("sub1") && rows[1].includes(`main.p${BREAKPOINT_LINE}:`), JSON.stringify(rows));
    check(`${name}: the frame of the procedure is at its first statement, line 5`, rows[0]?.includes("main.p5:"), JSON.stringify(rows));
    check(`${name}: the view says that the program paused on a step`, (await pausedState(page)).includes("Paused on step"), await pausedState(page));

    // 5. Step over: the next line of the procedure.
    await page.keyboard.press("F10");
    const over = await until("the step over", async () => (await stackRows(page))[0]?.includes("main.p6:"));
    check(`${name}: step over goes to the next statement of the procedure, line 6`, over, JSON.stringify(await stackRows(page)));

    // 6. Continue: the program runs to its end, and the Debug Console shows its output.
    await page.keyboard.press("F5");
    const ended = await until("the end of the session", async () => (await page.locator(".debug-toolbar").count()) === 0, 60_000);
    check(`${name}: continue runs the program to its end and the session ends`, ended);
    const output = await until("the output", async () => (await consoleText(page)).includes("main done"));
    check(`${name}: the Debug Console shows the output of the program`, output, await consoleText(page));
    await screenshot(page, `${name}-ended`);
    check(`${name}: no AVM is left after the program ended`, (await until("no AVM", async () => processes(fake, "-debugReady").length === 0, 10_000)), JSON.stringify(processes(fake, "-debugReady")));

    // 7. The approval holds: the same command debugs again with no question, started from the debug button
    // next to the run button of the editor title. Stop ends the AVM.
    await page.locator('.editor-actions a[aria-label="Run or Debug..."]').first().click({ timeout: 15_000 });
    await page.locator(".monaco-menu .action-label", { hasText: "oxabl: Debug Program" }).first().click({ timeout: 15_000 });
    const again = await until("the second stop", async () => (await stackRows(page)).some((r) => r.includes(`main.p${BREAKPOINT_LINE}:`)), 60_000);
    check(`${name}: the debug button next to the run button starts a session, with no question for the same command`, again && !(await dialogText(page)).includes("Debug with this command"), await dialogText(page));
    check(`${name}: an AVM runs while the session is stopped`, processes(fake, "-debugReady").length > 0);
    // The console is cleared first: a program that ran on after Stop would print `main done` into it.
    await page.locator('a[aria-label="Clear Console"]').first().click({ timeout: 15_000 });
    check(`${name}: the console is empty before Stop`, await until("the console to clear", async () => !(await consoleText(page)).includes("main done"), 10_000), await consoleText(page));
    await page.keyboard.press("Shift+F5");
    const stopped2 = await until("the session to end", async () => (await page.locator(".debug-toolbar").count()) === 0, 30_000);
    check(`${name}: Stop ends the session`, stopped2);
    const gone = await until("the AVM to end", async () => processes(fake, "-debugReady").length === 0, 15_000);
    check(`${name}: Stop ends the AVM`, gone, JSON.stringify(processes(fake, "-debugReady")));
    await sleep(1500);
    check(`${name}: no program ran on after Stop`, !(await consoleText(page)).includes("main done"), await consoleText(page));

    // 8a. F5 with no launch.json debugs the active file.
    await page.locator(".monaco-editor .view-lines").first().click();
    await page.keyboard.press("F5");
    const f5 = await until("the stop after F5", async () => (await stackRows(page)).some((r) => r.includes(`main.p${BREAKPOINT_LINE}:`)), 60_000);
    check(`${name}: F5 with no launch.json debugs the active file`, f5 && !(await dialogText(page)).includes("Debug with this command"), `${JSON.stringify(await stackRows(page))} ${await dialogText(page)}`);
    await page.keyboard.press("Shift+F5");
    check(`${name}: Stop ends the AVM of an F5 session`, await until("the AVM to end", async () => processes(fake, "-debugReady").length === 0, 15_000));

    // 8. A changed command asks again, and a refusal starts nothing.
    writeProject(profile, { "oxabl.toml": toml(fake).replace('TERM = "dumb"', 'TERM = "dumb", LD_PRELOAD = "/tmp/x.so"') });
    await sleep(500);
    await runCommand(page, "oxabl: Debug Program");
    const asks = await until("the second question", async () => (await dialogText(page)).includes("LD_PRELOAD=/tmp/x.so"));
    check(`${name}: a changed command asks again and shows the new variable`, asks, await dialogText(page));
    await page.keyboard.press("Escape");
    await sleep(2000);
    check(`${name}: a refused command starts no AVM and no session`, processes(fake, "-debugReady").length === 0 && (await page.locator(".debug-toolbar").count()) === 0);
    // 9. A launch.json configuration with its own fields: F5 uses it, `${file}` is the active file, `stopOnEntry`
    // reaches the adapter, and the command of oxabl.toml is the same one that was approved before.
    writeProject(profile, {
      "oxabl.toml": toml(fake),
      ".vscode/launch.json": JSON.stringify({ version: "0.2.0", configurations: [{ type: "oxabl", request: "launch", name: "Debug main", program: "${file}", stopOnEntry: true }] }),
    });
    await sleep(500);
    await page.keyboard.press("Control+P");
    await page.keyboard.type("main.p");
    await sleep(800);
    await page.keyboard.press("Enter");
    await sleep(500);
    await page.locator(".monaco-editor .view-lines").first().click();
    await page.keyboard.press("F5");
    const entry = await until("the stop on entry", async () => (await pausedState(page)).includes("Paused on entry"), 60_000);
    check(`${name}: a launch.json configuration with stopOnEntry stops before the first statement, with no question`, entry && !(await dialogText(page)).includes("Debug with this command"), `${await pausedState(page)} ${await dialogText(page)}`);
    await screenshot(page, `${name}-entry`);
    rows = await stackRows(page);
    check(`${name}: the stop on entry shows main.p at its first line`, rows.length === 1 && rows[0].includes("main.p1:"), JSON.stringify(rows));
    await page.keyboard.press("Shift+F5");
    check(`${name}: Stop ends the AVM of a launch.json configuration`, await until("the AVM to end", async () => processes(fake, "-debugReady").length === 0, 15_000));
    check(`${name}: the page never shows a stack trace`, !(await bodyText(page)).includes("    at "));
  } finally {
    await vs.close();
    await sleep(1500);
    await stopDaemons(name, runtimeDir);
    await server.close();
  }
}

export async function debugUntrusted(ctx) {
  const { oxabl, runtimeDir, fake, name } = environment("debug-untrusted");
  const profile = makeProfile(name, {
    settings: {
      ...SETTINGS(oxabl),
      "security.workspace.trust.enabled": true,
      "security.workspace.trust.startupPrompt": "never",
      "security.workspace.trust.banner": "never",
      "security.workspace.trust.emptyWindow": false,
    },
  });
  writeProject(profile, { "oxabl.toml": toml(fake), "env.json": "{}", "src/main.p": MAIN });
  installVsix(ctx.exe, profile, ctx.vsix);
  const server = await startFakeGitHub();
  const vs = await launch(ctx.exe, profile, {
    open: ["src/main.p"],
    untrusted: true,
    env: { OXABL_UPDATE_API_URL: server.url, XDG_RUNTIME_DIR: runtimeDir },
  });
  const page = vs.page;
  try {
    await waitForLanguage(page, "ABL");
    await toggleBreakpoint(page, BREAKPOINT_LINE);
    await runCommand(page, "oxabl: Debug Program");
    const refused = await until("the refusal", async () => (await toastTexts(page)).some((t) => t.includes("needs a trusted workspace")));
    check(`${name}: an untrusted workspace refuses to debug and says why`, refused, JSON.stringify(await toastTexts(page)));
    await sleep(2000);
    check(`${name}: no question and no session`, !(await dialogText(page)).includes("Debug with this command") && (await page.locator(".debug-toolbar").count()) === 0);
    check(`${name}: no adapter and no AVM started`, processes(path.resolve(oxabl), "debug-adapter").length === 0 && processes(fake, "-debugReady").length === 0, JSON.stringify(processes(path.resolve(oxabl), "debug-adapter")));
    // F5 reaches the same provider.
    await page.locator(".monaco-editor .view-lines").first().click();
    await page.keyboard.press("F5");
    await sleep(2500);
    check(`${name}: F5 starts nothing either`, (await page.locator(".debug-toolbar").count()) === 0 && processes(fake, "-debugReady").length === 0 && !(await dialogText(page)).includes("Debug with this command"));
  } finally {
    await vs.close();
    await sleep(1500);
    await stopDaemons(name, runtimeDir);
    await server.close();
  }
}
