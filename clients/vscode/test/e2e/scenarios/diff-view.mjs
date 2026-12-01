import { execFileSync } from "node:child_process";
import fs from "node:fs";
import path from "node:path";
import { bodyText, screenshot, waitForLanguage } from "../lib/editor.mjs";
import { stopDaemons } from "../lib/daemon.mjs";
import { startFakeGitHub } from "../lib/fake-github.mjs";
import { check, sleep, waitFor } from "../lib/report.mjs";
import { addSettings, installVsix, launch, makeProfile, outputLog } from "../lib/vscode.mjs";

// A real `oxabl` (OXABL_E2E_OXABL) in a real VS Code, with the Git extension: the left side of a
// diff is a `git:` document, and it gets the semantic colours of the working-tree side. Both sides
// are read from the DOM, line by line, and every line that the sides share has the same colours.
// The left side adds no finding to the Problems panel, and `oxabl.semanticTokens.enable` turns its
// colours off and on again with the right side's.
// More than 32 other files of the repository are open as plain editors: the Quick Diff of VS Code
// reads the committed text of each as a `git:` model, and none of them may reach the server (it serves 32 documents, so a
// flood would evict the old side of the diff). Only the document of the diff is announced.
// OXABL_E2E_RUNTIME names a short directory, as for `outline`.

const SCHEMA = [
  'ADD TABLE "Customer"',
  'ADD FIELD "CustNum" OF "Customer" AS integer',
  'ADD FIELD "Name" OF "Customer" AS character',
  "",
].join("\n");

const SHARED = [
  "DEFINE VARIABLE iTotal AS INTEGER NO-UNDO.",
  "FOR EACH Customer NO-LOCK:",
  "    iTotal = iTotal + Customer.CustNum.",
  "END.",
  "iTotal = noSuchName.",
];
const OLD_ONLY = "DEFINE VARIABLE iOldOnly AS INTEGER NO-UNDO.";
const NEW_ONLY = "DEFINE VARIABLE iNewOnly AS INTEGER NO-UNDO.";

const COMMITTED = ["/* Totals for a made-up shop. */", OLD_ONLY, ...SHARED, ""].join("\n");
const WORKING = ["/* Totals for a made-up shop. */", NEW_ONLY, ...SHARED, ""].join("\n");

const RED = "#ff0000";
const MAGENTA = "#ff00ff";
const YELLOW = "#ffff00";
const RULES = { variable: RED, databaseField: MAGENTA, table: YELLOW };

const OTHERS = Array.from({ length: 36 }, (_, i) => `other${i}.p`);
const ANNOUNCED = "announcing the read-only document";

const git = (cwd, ...args) =>
  execFileSync("git", ["-c", "user.name=e2e", "-c", "user.email=e2e@example.invalid", "-c", "commit.gpgsign=false", ...args], {
    cwd,
    stdio: "pipe",
  });

/** The rendered lines of one side of the diff editor: `original` (left) or `modified` (right). */
async function side(page, which) {
  const raw = await page.evaluate((which) => {
    const root = document.querySelector(`.monaco-diff-editor .editor.${which}`);
    if (!root) return [];
    const lines = [...root.querySelectorAll(".view-lines .view-line")];
    lines.sort((a, b) => parseFloat(a.style.top) - parseFloat(b.style.top));
    return lines.map((line) => {
      const runs = [];
      const walker = document.createTreeWalker(line, NodeFilter.SHOW_TEXT);
      for (let n = walker.nextNode(); n; n = walker.nextNode()) {
        runs.push({ text: n.textContent, color: getComputedStyle(n.parentElement).color });
      }
      return runs;
    });
  }, which);
  const hex = (rgb) => {
    const m = /rgba?\((\d+),\s*(\d+),\s*(\d+)/.exec(rgb);
    return m ? `#${[m[1], m[2], m[3]].map((n) => Number(n).toString(16).padStart(2, "0")).join("")}` : rgb;
  };
  return raw.map((runs) => {
    let text = "";
    const colors = [];
    for (const r of runs) {
      const t = r.text.replace(/\u00a0/g, " ");
      text += t;
      for (let i = 0; i < t.length; i++) colors.push(hex(r.color));
    }
    return { text, colors };
  });
}

/** The colours of `token` in the line of `lines` that holds `line`. */
function colorsOf(lines, line, token) {
  const row = lines.find((l) => l.text.includes(line));
  const at = row ? row.text.indexOf(token) : -1;
  return at < 0 ? [] : [...new Set(row.colors.slice(at, at + token.length))];
}

const isColor = (lines, line, token, color) => {
  const got = colorsOf(lines, line, token);
  return got.length === 1 && got[0] === color;
};

/** The text of the bottom panel, where the Problems view is: the diff editor's own text is not in it. */
const panelText = (page) => page.locator(".part.panel").first().textContent();

const until = (what, fn, timeout = 60_000) =>
  waitFor(what, fn, { timeout, interval: 400 })
    .then(() => true)
    .catch(() => false);

/** The lines that both sides show, as `[text, leftColours, rightColours]`. */
function shared(left, right) {
  return left
    .filter((l) => l.text.trim() !== "" && right.some((r) => r.text === l.text))
    .map((l) => [l.text, l.colors, right.find((r) => r.text === l.text).colors]);
}

export async function diffView(ctx) {
  const name = "diff-view";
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
      "git.enabled": true,
      "git.openRepositoryInParentFolders": "never",
      "diffEditor.hideUnchangedRegions.enabled": false,
      "diffEditor.renderSideBySide": true,
      "diffEditor.useInlineViewWhenSpaceIsLimited": false,
      "editor.semanticHighlighting.enabled": true,
      "editor.semanticTokenColorCustomizations": { enabled: true, rules: RULES },
    },
  });
  const files = {
    "oxabl.toml": '[workspace]\nname = "diff"\n[workspace.schema]\nfiles = ["schema.df"]\n',
    "schema.df": SCHEMA,
    "main.p": COMMITTED,
    ...Object.fromEntries(OTHERS.map((file, i) => [file, `DEFINE VARIABLE iOther${i} AS INTEGER NO-UNDO.\n`])),
  };
  for (const [file, text] of Object.entries(files)) fs.writeFileSync(path.join(profile.workspace, file), text);
  git(profile.workspace, "init", "-q");
  git(profile.workspace, "add", ...Object.keys(files));
  git(profile.workspace, "commit", "-q", "-m", "first");
  fs.writeFileSync(path.join(profile.workspace, "main.p"), WORKING);
  for (const file of OTHERS) fs.appendFileSync(path.join(profile.workspace, file), "iOther = 1.\n");

  installVsix(ctx.exe, profile, ctx.vsix);
  const server = await startFakeGitHub({ installed: ctx.installed, newest: "99.0.0" });
  const vs = await launch(ctx.exe, profile, {
    open: ["main.p", ...OTHERS],
    env: { OXABL_UPDATE_API_URL: server.url, XDG_RUNTIME_DIR: runtimeDir },
  });
  const page = vs.page;
  try {
    const lang = await waitForLanguage(page, "ABL");
    check(`${name}: the language is ABL`, lang.ok, `status bar shows ${lang.seen}`);

    // The server has analysed the working-tree file: its finding is in the Problems panel.
    await page.keyboard.press("Control+Shift+M");
    const finding = await until("the finding of the working-tree file", async () => (await panelText(page)).includes("iNewOnly"));
    check(`${name}: the working-tree file has its finding in the Problems panel`, finding, "");

    // Open the diff of the file from the Source Control view: the Git extension makes the `git:`
    // document of the left side. The view lists the file once the extension has found the repository.
    await page.keyboard.press("Control+Shift+G");
    const row = page.locator(".scm-view .monaco-list-row", { hasText: "main.p" }).first();
    await until("main.p in the Source Control view", async () => (await row.count()) > 0, 60_000);
    // The repository is known, and each file is a modified editor: Quick Diff has had its chance.
    await sleep(3000);
    check(`${name}: 37 file editors of a Git repository announce no read-only document`, !outputLog(profile).includes(ANNOUNCED), "the output channel logs an announcement");
    await row.click();
    const opened = await until("the diff editor", async () => (await side(page, "original")).length > 0, 30_000);
    check(`${name}: the diff of main.p opens`, opened, "no left side of a diff editor");

    // 1. Both sides have the colour of their type.
    const coloured = await until("the semantic colours on both sides", async () => {
      const [left, right] = [await side(page, "original"), await side(page, "modified")];
      return isColor(left, "DEFINE VARIABLE iTotal", "iTotal", RED) && isColor(right, "DEFINE VARIABLE iTotal", "iTotal", RED);
    });
    const announced = outputLog(profile).split("\n").filter((line) => line.includes(ANNOUNCED));
    check(`${name}: the diff announces one read-only document, the old side of main.p`, announced.length === 1 && announced[0].includes("main.p"), announced.join(" | "));
    const left = await side(page, "original");
    const right = await side(page, "modified");
    check(`${name}: the right side has the colour of the type variable`, isColor(right, "DEFINE VARIABLE iTotal", "iTotal", RED), `got ${colorsOf(right, "DEFINE VARIABLE iTotal", "iTotal")}`);
    check(`${name}: the left side, a git: document, has the colour of the type variable`, coloured && isColor(left, "DEFINE VARIABLE iTotal", "iTotal", RED), `got ${colorsOf(left, "DEFINE VARIABLE iTotal", "iTotal")}`);
    check(`${name}: a database field on the left has the colour of its type`, isColor(left, "iTotal = iTotal +", "CustNum", MAGENTA), `got ${colorsOf(left, "iTotal = iTotal +", "CustNum")}`);
    check(`${name}: a table on the left has the colour of its type`, isColor(left, "FOR EACH Customer", "Customer", YELLOW), `got ${colorsOf(left, "FOR EACH Customer", "Customer")}`);
    const unresolved = colorsOf(left, "iTotal = noSuchName", "noSuchName");
    check(`${name}: a name that does not resolve keeps the colour of the grammar on the left`, unresolved.length === 1 && ![RED, MAGENTA, YELLOW].includes(unresolved[0]), `got ${unresolved}`);

    // 2. A line that the sides share has the same colours on both.
    const both = shared(left, right);
    check(`${name}: the sides share the lines of the program`, both.length >= SHARED.length, `shared lines: ${both.length}`);
    const differing = both.filter(([, a, b]) => JSON.stringify(a) !== JSON.stringify(b)).map(([text]) => text);
    check(`${name}: every shared line has the same colours on both sides`, differing.length === 0, `differ: ${differing.join(" | ")}`);
    await screenshot(page, `${name}-on`);

    // 3. The left side adds no finding. Its own unused variable never shows.
    const seen = (await panelText(page)).includes("iOldOnly");
    await sleep(3000);
    check(`${name}: the text of the old side adds no finding to the Problems panel`, !seen && !(await panelText(page)).includes("iOldOnly"), "the finding of iOldOnly shows");
    check(`${name}: the finding of the working-tree file is still there`, (await panelText(page)).includes("unused variable `iNewOnly`"), "");

    // 4. The setting turns the colours off and on again, on both sides.
    addSettings(profile, { "oxabl.semanticTokens.enable": false });
    const off = await until("the semantic colours gone from both sides", async () => {
      const [l, r] = [await side(page, "original"), await side(page, "modified")];
      return !colorsOf(l, "DEFINE VARIABLE iTotal", "iTotal").includes(RED) && !colorsOf(r, "DEFINE VARIABLE iTotal", "iTotal").includes(RED);
    });
    check(`${name}: oxabl.semanticTokens.enable=false removes the colours of both sides`, off, "");
    addSettings(profile, { "oxabl.semanticTokens.enable": true });
    const back = await until("the semantic colours back on both sides", async () => {
      const [l, r] = [await side(page, "original"), await side(page, "modified")];
      return isColor(l, "DEFINE VARIABLE iTotal", "iTotal", RED) && isColor(r, "DEFINE VARIABLE iTotal", "iTotal", RED);
    });
    check(`${name}: oxabl.semanticTokens.enable=true brings the colours back on both sides`, back, "");

    // 5. Closing the diff leaves the file as it was: same finding, same colours.
    await page.keyboard.press("Control+w");
    await sleep(1500);
    check(`${name}: after the diff closes, the file still shows its own finding and not the old one`, (await panelText(page)).includes("iNewOnly") && !(await bodyText(page)).includes("iOldOnly"), "");
    await screenshot(page, `${name}-closed`);
  } finally {
    await vs.close();
    await sleep(1500);
    await stopDaemons(name, runtimeDir);
    await server.close();
  }
}
