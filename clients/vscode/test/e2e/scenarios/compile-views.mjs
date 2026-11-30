import { spawnSync } from "node:child_process";
import fs from "node:fs";
import path from "node:path";
import { bodyText, runCommand, screenshot, waitForLanguage } from "../lib/editor.mjs";
import { stopDaemons } from "../lib/daemon.mjs";
import { startFakeGitHub } from "../lib/fake-github.mjs";
import { check, sleep, waitFor } from "../lib/report.mjs";
import { installVsix, launch, makeProfile } from "../lib/vscode.mjs";

// A real `oxabl` (OXABL_E2E_OXABL) in a real VS Code, with the fake AVM as the worker: "oxabl: Show
// Compiler Listing" opens a read-only view of the compile of the active file, a line of the XREF view
// jumps to the source line, and "oxabl: Check Syntax with the Compiler" puts the message of the compiler
// for the unsaved text of the editor in the Problems panel, from the source oxabl-compiler.
// OXABL_E2E_RUNTIME names a short directory: VS Code's own socket must fit in 107 characters.

const MAIN = "DEFINE VARIABLE x AS INTEGER NO-UNDO.\n{inc.i}\nx = 1.\n";

const rows = (page, selector) =>
  page.evaluate((sel) => [...document.querySelectorAll(sel)].map((r) => r.textContent.replace(/ /g, " ").trim()), selector);

/** The rendered lines of the editor in the active group, top to bottom. */
const visibleLines = (page) =>
  page.evaluate(() => {
    const lines = [...document.querySelectorAll(".editor-group-container.active .monaco-editor .view-lines .view-line")];
    lines.sort((a, b) => parseFloat(a.style.top) - parseFloat(b.style.top));
    return lines.map((l) => l.textContent.replace(/ /g, " "));
  });

const activeTab = (page) => rows(page, ".editor-group-container.active .tab.active");
const allTabs = (page) => rows(page, ".tab");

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

export async function compileViews(ctx) {
  const name = "compile-views";
  const oxabl = process.env.OXABL_E2E_OXABL;
  if (!oxabl) throw new Error("OXABL_E2E_OXABL must name the oxabl binary");
  if (!process.env.OXABL_E2E_RUNTIME) throw new Error("OXABL_E2E_RUNTIME must name a short directory");
  const runtimeDir = path.resolve(process.env.OXABL_E2E_RUNTIME);
  fs.mkdirSync(runtimeDir, { recursive: true, mode: 0o700 });
  const fake = fakeAvm(oxabl);
  const profile = makeProfile(name, {
    settings: {
      "oxabl.updates": "off",
      "oxabl.server.path": path.resolve(oxabl),
      "oxabl.build.enable": false,
    },
  });
  const config = [
    '[workspace]\nname = "compile-views"\n[workspace.preprocessor]\nproversion = "12.8"\n',
    '[workspace.sources]\ndirectories = ["src"]\ninclude_paths = ["src"]\n',
    '[build]\noutput = "build/r"\n',
    `[build.workers]\ncommand = [${JSON.stringify(fake)}, "{program}", "--env", "{root}/env.json"]\ncount = 1\n`,
  ].join("\n");
  const files = { "oxabl.toml": config, "env.json": "{}", "src/a.p": MAIN, "src/inc.i": "DEFINE VARIABLE y AS INTEGER NO-UNDO.\n" };
  for (const [file, text] of Object.entries(files)) {
    fs.mkdirSync(path.dirname(path.join(profile.workspace, file)), { recursive: true });
    fs.writeFileSync(path.join(profile.workspace, file), text);
  }
  installVsix(ctx.exe, profile, ctx.vsix);
  const server = await startFakeGitHub({ installed: ctx.installed, newest: "99.0.0" });
  const vs = await launch(ctx.exe, profile, {
    open: ["src/a.p"],
    env: { OXABL_UPDATE_API_URL: server.url, XDG_RUNTIME_DIR: runtimeDir },
  });
  const page = vs.page;
  try {
    const lang = await waitForLanguage(page, "ABL");
    check(`${name}: the language is ABL`, lang.ok, `status bar shows ${lang.seen}`);

    // 1. The listing opens beside the file, read-only, with the numbered source.
    await runCommand(page, "oxabl: Show Compiler Listing");
    let lines = [];
    const opened = await until("the listing", async () => (lines = await visibleLines(page)).some((l) => l.includes("PROGRESS(R) Page 1")), 60_000);
    check(`${name}: the listing shows the source`, opened, `lines: ${lines.join(" | ")}`);
    check(`${name}: the tab names the file and the view`, (await allTabs(page)).some((t) => t.includes("a.p (listing).lst")), `tabs: ${(await allTabs(page)).join(" | ")}`);
    check(`${name}: the listing is not the source`, lines.some((l) => l.includes("PROGRESS(R) Page 1")), `lines: ${lines.join(" | ")}`);
    check(`${name}: the header names the file and not a copy of its text`, lines.some((l) => l.startsWith("src/a.p ")) && !lines.some((l) => l.includes("shadow")), `lines: ${lines.join(" | ")}`);
    await runCommand(page, "View: Focus Active Editor Group");
    const before = (await visibleLines(page)).join("\n");
    await page.keyboard.type("zzz");
    await sleep(500);
    check(`${name}: typing does not change the listing`, (await visibleLines(page)).join("\n") === before);
    await screenshot(page, `${name}-listing`);

    // 2. A command run in a view compiles the file of the view: the preprocessed text holds the include.
    await runCommand(page, "oxabl: Show Preprocessed Source");
    const preprocessed = await until(
      "the preprocessed text",
      async () => (await activeTab(page)).some((t) => t.includes("a.p (preprocess).i")) && (lines = await visibleLines(page)).some((l) => l.includes("DEFINE VARIABLE y")),
      60_000,
    );
    check(`${name}: the preprocessed text holds the include`, preprocessed && !lines.some((l) => l.includes("{inc.i}") || l.includes("PROGRESS(R)")), `lines: ${lines.join(" | ")}`);

    // 3. A line of the XREF is a link to the source line: control-click opens a.p at line 2.
    await runCommand(page, "oxabl: Show XREF (Text)");
    const xref = await until(
      "the XREF",
      async () => (await activeTab(page)).some((t) => t.includes("a.p (xref).xref")) && (lines = await visibleLines(page)).some((l) => l.includes("INCLUDE")),
      60_000,
    );
    check(`${name}: the XREF shows the include reference`, xref, `lines: ${lines.join(" | ")}`);
    await page.locator(".editor-group-container.active .view-line", { hasText: "INCLUDE" }).first().click({ modifiers: ["Control"] });
    const jumped = await until(
      "the source at line 2",
      async () =>
        (await activeTab(page)).some((t) => t.startsWith("a.p") && !t.includes("(")) &&
        (await rows(page, ".statusbar-item")).some((t) => /Ln 2, Col/.test(t)),
      15_000,
    );
    check(`${name}: a control-click on an XREF line opens the source line`, jumped, `tab: ${(await activeTab(page)).join(" | ")}`);
    await screenshot(page, `${name}-xref-jump`);

    // 4. Check syntax compiles the unsaved text: the message of the compiler shows in the Problems panel.
    await runCommand(page, "View: Focus First Editor Group");
    await page.keyboard.press("Control+Home");
    await page.keyboard.type("/* FAKE-FAIL */\n");
    await runCommand(page, "oxabl: Check Syntax with the Compiler");
    await page.keyboard.press("Control+Shift+M");
    const shown = await until("the message of the compiler", async () => (await bodyText(page)).includes("FAKE-FAIL (1234)"), 60_000);
    check(`${name}: the message of the compiler shows in the Problems panel`, shown);
    check(`${name}: it comes from the source oxabl-compiler`, (await bodyText(page)).includes("oxabl-compiler"));
    check(`${name}: a.p on disk is unchanged`, fs.readFileSync(path.join(profile.workspace, "src/a.p"), "utf8") === MAIN);
    await screenshot(page, `${name}-check-syntax`);
  } finally {
    await vs.close();
    await sleep(1500);
    await stopDaemons(name, runtimeDir);
    await server.close();
  }
}
