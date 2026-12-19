import fs from "node:fs";
import path from "node:path";
import { COLORS as C } from "../lib/colors.mjs";
import { runCommand, screenshot, settledLines, waitForLanguage } from "../lib/editor.mjs";
import { stopDaemons } from "../lib/daemon.mjs";
import { startFakeGitHub } from "../lib/fake-github.mjs";
import { check, sleep, waitFor } from "../lib/report.mjs";
import { installVsix, launch, makeProfile } from "../lib/vscode.mjs";

// A real `oxabl` (OXABL_E2E_OXABL) in a real VS Code: a `.df` file opened in the editor has the
// language `df` and the colours of its grammar, the names have the colours of their semantic token
// types (a table, a field, an index, a sequence), the Outline view lists the tables with their
// fields and indexes, the Problems panel shows the finding DF001 for a reserved table name, hover
// on a field shows its type and its validation expression, and Format Document formats a `.df` as a
// schema, never as ABL (a directive typed in lower case comes back in upper case). Typing a new
// directive adds it to the Outline view.
// OXABL_E2E_RUNTIME names a short directory: VS Code's own socket must fit in 107 characters.

const DF = [
  'ADD TABLE "Customer"',
  '  AREA "Data"',
  "",
  'ADD FIELD "CustNum" OF "Customer" AS integer',
  '  FORMAT ">>>>9"',
  '  VALEXP "CustNum > 0"',
  '  VALMSG "A customer number is positive"',
  "  ORDER 10",
  "",
  'ADD INDEX "CustNum" ON "Customer"',
  "  UNIQUE",
  "  PRIMARY",
  '  INDEX-FIELD "CustNum" ASCENDING',
  "",
  'ADD SEQUENCE "NextCust"',
  "  INITIAL 1",
  "",
  'ADD TABLE "for"',
  '  AREA "Data"',
  "",
].join("\n");

const YELLOW = "#ffff00";
const MAGENTA = "#ff00ff";
const CYAN = "#00ffff";
const RED = "#ff0000";
const RULES = { table: YELLOW, databaseField: MAGENTA, index: CYAN, sequence: RED };

/** The Outline view rows as { text, level }, top to bottom. */
const outlineRows = (page) =>
  page.evaluate(() =>
    [...document.querySelectorAll(".outline-tree .monaco-list-row")].map((r) => ({
      text: r.textContent.replace(/\u00a0/g, " ").trim(),
      level: Number(r.getAttribute("aria-level")),
    })),
  );

const find = (list, name) => list.find((r) => r.text.startsWith(name));

async function waitOutline(page, names, timeout = 60_000) {
  let seen = [];
  try {
    await waitFor(
      `the Outline view to list ${names.join(", ")}`,
      async () => {
        seen = await outlineRows(page);
        return names.every((n) => find(seen, n));
      },
      { timeout, interval: 500 },
    );
  } catch {}
  return seen;
}

/** The text of the bottom panel, where the Problems view is. */
const panelText = (page) => page.locator(".part.panel").first().textContent();

const until = (what, fn, timeout = 60_000) =>
  waitFor(what, fn, { timeout, interval: 400 })
    .then(() => true)
    .catch(() => false);

async function focusEditor(page) {
  await page.locator(".monaco-editor .view-lines").first().click();
}

/** Puts the cursor at 1-based `line` and `col` with Go to Line. */
async function goTo(page, line, col) {
  await page.keyboard.press("Control+G");
  await page.locator(".quick-input-widget input").first().waitFor({ state: "visible", timeout: 15_000 });
  await page.keyboard.type(`${line}:${col}`);
  await page.keyboard.press("Enter");
}

/** The colours of the characters of `token` in the rendered line that holds `line`. */
function colorsOf(lines, line, token) {
  const row = lines.find((l) => l.text.includes(line));
  if (!row) return null;
  const at = row.text.indexOf(token, row.text.indexOf(line));
  return at < 0 ? null : row.colors.slice(at, at + token.length);
}

function expectColor(name, lines, line, token, color, what) {
  const got = colorsOf(lines, line, token);
  check(`${name}: ${what} (${token}) is ${color}`, !!got && got.every((c) => c === color), `got ${got ? [...new Set(got)].join(", ") : "no such text"}`);
}

export async function dfDocument(ctx) {
  const name = "df-document";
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
      "editor.semanticHighlighting.enabled": true,
      "editor.semanticTokenColorCustomizations": { enabled: true, rules: RULES },
      "explorer.openEditors.visible": 0,
    },
  });
  fs.writeFileSync(path.join(profile.workspace, "oxabl.toml"), '[workspace]\nname = "shop"\n[workspace.schema]\nfiles = ["db/shop.df"]\n');
  fs.mkdirSync(path.join(profile.workspace, "db"), { recursive: true });
  fs.writeFileSync(path.join(profile.workspace, "db", "shop.df"), DF);
  installVsix(ctx.exe, profile, ctx.vsix);
  const server = await startFakeGitHub({ installed: ctx.installed, newest: "99.0.0" });
  const vs = await launch(ctx.exe, profile, {
    open: ["db/shop.df"],
    env: { OXABL_UPDATE_API_URL: server.url, XDG_RUNTIME_DIR: runtimeDir },
  });
  const page = vs.page;
  try {
    // 1. The language, and the colours of the grammar.
    const lang = await waitForLanguage(page, "OpenEdge schema");
    check(`${name}: the language is df`, lang.ok, `status bar shows ${lang.seen}`);
    const lines = await settledLines(page, { timeout: 60_000 });
    expectColor(name, lines, "ADD TABLE", "ADD", C.control, "the directive keyword");
    expectColor(name, lines, 'AREA "Data"', '"Data"', C.string, "a quoted value");

    // 2. The semantic tokens colour each kind of name; the server must answer for it.
    const colored = async (line, token, color) => {
      let got = null;
      await until(`${token} to have the colour of its token type`, async () => {
        const now = await settledLines(page, { timeout: 30_000 });
        got = colorsOf(now, line, token);
        return !!got && got.every((c) => c === color);
      }, 30_000);
      return got;
    };
    for (const [line, token, color, what] of [
      ['ADD TABLE "Customer"', "Customer", YELLOW, "a table"],
      ['ADD FIELD "CustNum" OF', "CustNum", MAGENTA, "a field"],
      ['ADD INDEX "CustNum"', "CustNum", CYAN, "an index"],
      ['ADD SEQUENCE "NextCust"', "NextCust", RED, "a sequence"],
    ]) {
      const got = await colored(line, token, color);
      check(`${name}: ${what} (${token}) has the colour of its type`, !!got && got.every((c) => c === color), `got ${got ? [...new Set(got)].join(", ") : "no such text"}`);
    }

    // 3. The Problems panel shows DF001 for the reserved table name.
    await page.keyboard.press("Control+Shift+M");
    const finding = await until("the finding for the table named for", async () => (await panelText(page)).includes("is an ABL keyword"));
    check(`${name}: the Problems panel shows the finding for the table "for"`, finding, (await panelText(page)).slice(0, 300));

    // 4. The Outline view.
    await focusEditor(page);
    await runCommand(page, "Explorer: Focus on Outline View");
    const folders = page.locator(".pane-header", { hasText: "workspace" }).first();
    if ((await folders.getAttribute("aria-expanded").catch(() => null)) === "true") await folders.click();
    const rows = await waitOutline(page, ["Customer", "CustNum", "NextCust", "for"]);
    console.log(`     shop.df rows: ${JSON.stringify(rows.map((r) => `${r.level}:${r.text}`))}`);
    const table = find(rows, "Customer");
    const field = rows.find((r) => r.text.startsWith("CustNum") && table && r.level === table.level + 1);
    check(`${name}: the field is a child of its table`, !!(table && field && rows.indexOf(field) > rows.indexOf(table)), `rows: ${rows.map((r) => `${r.level}:${r.text}`).join(" | ")}`);
    check(`${name}: the sequence is at the top level`, !!(find(rows, "NextCust") && table && find(rows, "NextCust").level === table.level), `rows: ${rows.map((r) => `${r.level}:${r.text}`).join(" | ")}`);

    // 5. Hover on a field name shows its type and its validation.
    await focusEditor(page);
    await goTo(page, 4, 14);
    await page.keyboard.press("Control+k");
    await page.keyboard.press("Control+i");
    const hover = page.locator(".monaco-hover-content").first();
    await hover.waitFor({ state: "visible", timeout: 30_000 }).catch(() => {});
    const hoverText = (await hover.textContent().catch(() => "")) ?? "";
    check(`${name}: hover on a field names its table, its field and its type`, hoverText.includes("Customer.CustNum") && hoverText.includes("INTEGER"), hoverText);
    check(`${name}: hover on a field shows its validation expression`, hoverText.includes("Validation") && hoverText.includes("CustNum > 0"), hoverText);
    await page.keyboard.press("Escape");
    await screenshot(page, `${name}-hover`);

    // 6. A new directive shows in the Outline view without reopening the file.
    await focusEditor(page);
    await page.keyboard.press("Control+End");
    await page.keyboard.type('\nADD TABLE "Fresh"\n  AREA "Data"\n');
    const edited = await waitOutline(page, ["Fresh"], 30_000);
    check(`${name}: an edit adds the new table to the Outline view`, !!find(edited, "Fresh"), `rows: ${edited.map((r) => r.text).join(" | ")}`);
    await screenshot(page, `${name}-outline`);

    // 7. Format Document formats the text as a schema: the directive that was typed in lower case
    // comes back in upper case, and the Outline view keeps its tables.
    await focusEditor(page);
    await page.keyboard.press("Control+End");
    await page.keyboard.type('\nadd table "Messy"\n  area "Data"\n');
    await waitOutline(page, ["Messy"], 30_000);
    const before = (await settledLines(page)).map((l) => l.text).join("\n");
    await focusEditor(page);
    await runCommand(page, "Format Document");
    await sleep(1500);
    const after = (await settledLines(page)).map((l) => l.text).join("\n");
    check(`${name}: Format Document formats a .df as a schema`, before !== after && after.includes('ADD TABLE "Messy"') && !after.includes('add table "Messy"'), after);
    const formatted = await waitOutline(page, ["Messy"], 30_000);
    check(`${name}: the Outline view keeps the tables after Format Document`, !!find(formatted, "Messy") && !!find(formatted, "Fresh"), `rows: ${formatted.map((r) => r.text).join(" | ")}`);
  } finally {
    await vs.close();
    await sleep(1500);
    await stopDaemons(name, runtimeDir);
    await server.close();
  }
}
