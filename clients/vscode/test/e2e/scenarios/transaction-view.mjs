import fs from "node:fs";
import path from "node:path";
import { readLines, runCommand, screenshot, waitForLanguage } from "../lib/editor.mjs";
import { stopDaemons } from "../lib/daemon.mjs";
import { startFakeGitHub } from "../lib/fake-github.mjs";
import { check, sleep, waitFor } from "../lib/report.mjs";
import { addSettings, installVsix, launch, makeProfile } from "../lib/vscode.mjs";

// A real `oxabl` (OXABL_E2E_OXABL) in a real VS Code: the lines of a transaction block and of a
// buffer scope have bars in the gutter and no line gets text, the status bar names the
// transaction at the cursor, the header has a hover, the ABL Transactions view lists the
// blocks, the commands go to the start of the transaction and to the statement that began it
// (also into an include), an edit moves the marks, an edit that begins a transaction marks its
// header until the cursor leaves or a save, sticky scroll holds the header of a block that is
// scrolled out, and `oxabl.transactionView.marks` turns the bars on and off.
// OXABL_E2E_RUNTIME names a short directory, as for `outline`.

const SCHEMA = [
  'ADD TABLE "customer"',
  'ADD FIELD "custnum" OF "customer" AS integer',
  'ADD FIELD "name" OF "customer" AS character',
  'ADD INDEX "custnum" ON "customer"',
  "  UNIQUE",
  "  PRIMARY",
  '  INDEX-FIELD "custnum" ASCENDING',
  "",
].join("\n");

const MAIN = [
  "/* A made-up update of the customers. */",
  "DEFINE VARIABLE n AS INTEGER NO-UNDO.",
  "FOR EACH customer EXCLUSIVE-LOCK:",
  '    customer.name = "x".',
  "END.",
  "DO n = 1 TO 3:",
  "    DISPLAY n.",
  "END.",
];

const NAV = ["FOR EACH customer:", "    {upd.i}", "END."];

const READ = ["FOR EACH customer NO-LOCK:", "    DISPLAY customer.name.", "END.", 'DISPLAY "done".'];

/** A block that is longer than the window. */
const body = (line) => Array.from({ length: 80 }, () => line);
// A file with symbols, which the outline lists and its blocks are not in.
const DEEP = [
  "DEFINE VARIABLE n AS INTEGER NO-UNDO.",
  "FOR EACH customer EXCLUSIVE-LOCK:",
  ...body("    n = n + 1."),
  "END.",
  "PROCEDURE Touch:",
  "    DO TRANSACTION:",
  ...body("        n = n + 1."),
  "    END.",
  "END PROCEDURE.",
];
// A file with no symbol.
const BARE = ["DO TRANSACTION:", ...body('    DISPLAY "x".'), "END."];

const FILES = {
  "deep.p": `${DEEP.join("\n")}\n`,
  "bare.p": `${BARE.join("\n")}\n`,
  "oxabl.toml":
    '[workspace]\nname = "marks"\n[workspace.sources]\ninclude_paths = ["."]\n' +
    '[workspace.schema]\nfiles = ["schema.df"]\n' +
    '[workspace.lint]\nenable = ["strict.transactions"]\n',
  "schema.df": SCHEMA,
  "main.p": `${MAIN.join("\n")}\n`,
  "nav.p": `${NAV.join("\n")}\n`,
  "upd.i": '/* The update. */\ncustomer.name = "x".\n',
  "read.p": `${READ.join("\n")}\n`,
};

/** The colours of the dark theme's bars, in `src/transactionView.ts`. */
const TRANSACTION = "#d18616";
const SCOPE = "#3794ff";

/** The bars in the gutter: `{ line: ["#rrggbb", ...] }`, outermost first. */
const gutterBars = (page) =>
  page.evaluate(() => {
    const editor = document.querySelector(".monaco-editor");
    const numbers = [...editor.querySelectorAll(".margin-view-overlays .line-numbers")].map((n) => ({
      line: n.textContent.trim(),
      top: n.getBoundingClientRect().top,
    }));
    const bars = {};
    for (const glyph of editor.querySelectorAll(".cgmr")) {
      const data = /base64,([A-Za-z0-9+/=%]+)/.exec(getComputedStyle(glyph).backgroundImage);
      if (!data) continue;
      const svg = atob(decodeURIComponent(data[1]));
      const top = glyph.getBoundingClientRect().top;
      const at = numbers.find((n) => Math.abs(n.top - top) < 5);
      if (at) bars[at.line] = [...svg.matchAll(/stroke='(#[0-9a-f]+)'/g)].map((m) => m[1]);
    }
    return bars;
  });

/** The lines with the mark of a new transaction: the decorations with a border of its colour. */
const beginningLines = (page) =>
  page.evaluate(() => {
    const editor = document.querySelector(".editor-group-container.active .monaco-editor");
    const numbers = [...editor.querySelectorAll(".margin-view-overlays .line-numbers")].map((n) => ({
      line: Number(n.textContent.trim()),
      top: n.getBoundingClientRect().top,
    }));
    const lines = new Set();
    for (const mark of editor.querySelectorAll(".view-overlays .cdr")) {
      const style = getComputedStyle(mark);
      if (style.borderTopStyle !== "solid" || style.borderTopColor !== "rgb(209, 134, 22)") continue;
      const top = mark.getBoundingClientRect().top;
      const at = numbers.find((n) => Math.abs(n.top - top) < 5);
      if (at) lines.add(at.line);
    }
    return [...lines].sort((a, b) => a - b);
  });

/** The lines that sticky scroll holds at the top of the editor. */
const stickyLines = (page) =>
  page.evaluate(() =>
    [...document.querySelectorAll(".editor-group-container.active .sticky-widget .sticky-line-content")].map((e) =>
      e.textContent.replace(/\u00a0/g, " "),
    ),
  );

const statusItems = (page) =>
  page.evaluate(() => [...document.querySelectorAll(".statusbar-item")].map((e) => e.textContent.trim()));

const treeRows = (page) =>
  page.evaluate(() => {
    const pane = [...document.querySelectorAll(".pane")].find((p) =>
      p.querySelector(".pane-header")?.textContent.includes("ABL Transactions"),
    );
    if (!pane) return [];
    return [...pane.querySelectorAll(".monaco-list-row")].map((r) => r.textContent.replace(/ /g, " ").trim());
  });

const activeTab = (page) =>
  page.evaluate(() => document.querySelector(".editor-group-container.active .tab.active")?.textContent.trim() ?? "");

async function openFile(page, name) {
  await page.keyboard.press("Control+P");
  await page.locator(".quick-input-widget input").first().waitFor({ state: "visible", timeout: 15_000 });
  await page.keyboard.type(name);
  // The list holds the recent files before it has filtered: wait for the row that Enter takes.
  await page.locator(".quick-input-widget .monaco-list-row.focused", { hasText: name }).waitFor({ timeout: 15_000 });
  await page.keyboard.press("Enter");
  await waitFor(`${name} open`, async () => (await activeTab(page)).includes(name), { timeout: 15_000 }).catch(async (e) => {
    await screenshot(page, `open-${name}-failed`);
    throw new Error(`${e.message}; the active tab is "${await activeTab(page)}"`);
  });
}

/** The active tab and the cursor, as `main.p Ln 3, Col 1`. */
async function place(page) {
  const cursor = (await statusItems(page)).find((t) => /^Ln \d+, Col \d+/.test(t));
  return `${await activeTab(page)} ${cursor}`;
}

/** Waits for `read` to give a value that `ok` accepts; returns whether it did and the last value. */
async function settle(what, read, ok, timeout = 60_000) {
  let seen;
  const done = await waitFor(what, async () => ok((seen = await read())), { timeout, interval: 300 })
    .then(() => true)
    .catch(() => false);
  return { ok: done, seen: JSON.stringify(seen) };
}

/** Put the cursor on the first column of 1-based `line`. */
async function goTo(page, line) {
  await page.keyboard.press("Control+G");
  await page.locator(".quick-input-widget input").first().waitFor({ state: "visible", timeout: 15_000 });
  await page.keyboard.type(`${line}:5`);
  await page.keyboard.press("Enter");
  await sleep(300);
}

export async function transactionView(ctx) {
  const name = "transaction-view";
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
      // The other hints would add text of their own to the lines.
      "oxabl.inlayHints.locks": false,
      "oxabl.inlayHints.index": false,
      "oxabl.inlayHints.scope": false,
      "explorer.openEditors.visible": 0,
    },
  });
  for (const [file, text] of Object.entries(FILES)) {
    fs.writeFileSync(path.join(profile.workspace, file), text);
  }
  installVsix(ctx.exe, profile, ctx.vsix);
  const server = await startFakeGitHub();
  const vs = await launch(ctx.exe, profile, {
    open: ["main.p"],
    env: { OXABL_UPDATE_API_URL: server.url, XDG_RUNTIME_DIR: runtimeDir },
  });
  const page = vs.page;
  try {
    const lang = await waitForLanguage(page, "ABL");
    check(`${name}: the language is ABL`, lang.ok, `status bar shows ${lang.seen}`);

    const barsAre = (want) =>
      settle(
        `the bars ${JSON.stringify(want)}`,
        () => gutterBars(page),
        (bars) => JSON.stringify(bars) === JSON.stringify(want),
      );
    const inBlock = (colors) => ({ 3: colors, 4: colors, 5: colors });

    // 0. The status bar names the transaction, and there is no bar until the setting asks for them.
    const quiet = await settle(
      "the status of a file with no marks",
      () => statusItems(page),
      (items) => items.some((text) => text.includes("transaction")),
    );
    check(`${name}: the status bar shows with the default settings`, quiet.ok, quiet.seen);
    const barsAtStart = await gutterBars(page);
    check(`${name}: no bar with the default settings`, Object.keys(barsAtStart).length === 0, JSON.stringify(barsAtStart));
    addSettings(profile, { "oxabl.transactionView.marks": "all" });

    // 1. The implicit transaction and the scope of its buffer, one bar each, on their lines only.
    const both = await barsAre(inBlock([TRANSACTION, SCOPE]));
    check(`${name}: the lines of the block have a transaction bar and a scope bar`, both.ok, both.seen);

    // 2. No line has other text than the file has: the transaction hints are off by default.
    const lines = (await readLines(page)).map((l) => l.text.trimEnd()).slice(0, MAIN.length);
    check(`${name}: no text is put into a line`, JSON.stringify(lines) === JSON.stringify(MAIN), JSON.stringify(lines));
    await screenshot(page, `${name}-marks`);

    // 3. The status bar says what the cursor is in.
    const statusShows = (needle) =>
      settle(
        `the status "${needle}"`,
        () => statusItems(page),
        (items) => items.some((t) => t.includes(needle)),
      );
    await goTo(page, 4);
    const inside = await statusShows("In a transaction: FOR EACH customer EXCLUSIVE-LOCK (implicit, line 3)");
    check(`${name}: the status bar names the transaction around the cursor`, inside.ok, inside.seen);
    await goTo(page, 7);
    const outside = await statusShows("No transaction");
    check(`${name}: the status bar says there is none outside every block`, outside.ok, outside.seen);

    // The commands go from the cursor to the header and to the update, and say when there is none.
    const goes = async (command, from, want) => {
      await goTo(page, from);
      await runCommand(page, command);
      return settle(`the cursor at ${want}`, () => place(page), (seen) => seen === want);
    };
    const start = await goes("oxabl: Go to Start of Transaction", 4, "main.p Ln 3, Col 1");
    check(`${name}: Go to Start of Transaction goes to the header`, start.ok, start.seen);
    // The `EXCLUSIVE-LOCK` read of the header is what makes the block a transaction.
    const cause = await goes("oxabl: Go to Statement That Began the Transaction", 4, "main.p Ln 3, Col 10");
    check(`${name}: Go to Statement That Began the Transaction goes to the buffer that the header locks`, cause.ok, cause.seen);
    await goTo(page, 7);
    await runCommand(page, "oxabl: Go to Start of Transaction");
    const noneHere = await settle(
      "the message of no transaction",
      // The message does not name oxabl, so `toasts` does not list it.
      async () => (await page.locator(".notifications-toasts .notification-list-item-message").allTextContents()).join(" | "),
      (text) => text.includes("No transaction at the cursor."),
    );
    check(`${name}: with no transaction the command says so`, noneHere.ok, noneHere.seen);
    await runCommand(page, "Notifications: Clear All Notifications");

    // 4. The hover of the header says why.
    await goTo(page, 3);
    await runCommand(page, "Show or Focus Hover");
    const hover = await settle(
      "the hover of the header",
      async () => (await page.locator(".monaco-hover-content").allTextContents()).join(" | "),
      (text) => text.includes("Implicit transaction block") && text.includes("TX001"),
    );
    check(`${name}: the hover of the header says why the block is a transaction`, hover.ok, hover.seen);
    await screenshot(page, `${name}-hover`);
    await page.keyboard.press("Escape");

    // 5. The view lists the block and the scope inside it.
    await runCommand(page, "Explorer: Focus on ABL Transactions View");
    const listed = await settle(
      "the rows of ABL Transactions",
      () => treeRows(page),
      (rows) =>
        rows.length === 2 && rows[0].startsWith("FOR EACH customer") && rows[1].startsWith("customer"),
    );
    check(`${name}: the view lists the block with the scope under it`, listed.ok, listed.seen);
    await screenshot(page, `${name}-tree`);

    // 6. An edit that changes no finding still brings the marks up to date.
    await goTo(page, MAIN.length + 1);
    await page.keyboard.press("Control+End");
    await page.keyboard.insertText("DO TRANSACTION:\nEND.");
    const edited = await barsAre({ ...inBlock([TRANSACTION, SCOPE]), 9: [TRANSACTION], 10: [TRANSACTION] });
    check(`${name}: a new block gets its bars while the findings stay the same`, edited.ok, edited.seen);
    await runCommand(page, "File: Revert File");
    const reverted = await barsAre(inBlock([TRANSACTION, SCOPE]));
    check(`${name}: reverting the edit removes them`, reverted.ok, reverted.seen);

    // An edit that begins a transaction marks the header and the statement, and nothing marked
    // the transaction that the file had when it opened.
    const unmarked = await beginningLines(page);
    check(`${name}: an open file has no mark of a new transaction`, unmarked.length === 0, JSON.stringify(unmarked));
    await openFile(page, "read.p");
    const marked = (want) =>
      settle(
        `the marks on lines ${JSON.stringify(want)}`,
        () => beginningLines(page),
        (lines) => JSON.stringify(lines) === JSON.stringify(want),
      );
    const addDelete = async () => {
      await goTo(page, 2);
      await statusShows("No transaction");
      await page.keyboard.press("End");
      await page.keyboard.insertText("\n    DELETE customer.");
    };
    await addDelete();
    const begun = await marked([1, 3]);
    check(`${name}: an edit that begins a transaction marks its header and the update`, begun.ok, begun.seen);
    await screenshot(page, `${name}-begun`);
    await goTo(page, 5);
    const left = await marked([]);
    check(`${name}: the mark goes when the cursor leaves the block`, left.ok, left.seen);
    await runCommand(page, "File: Revert File");
    await addDelete();
    const again = await marked([1, 3]);
    check(`${name}: the next new transaction is marked too`, again.ok, again.seen);
    await page.keyboard.press("Control+S");
    const saved = await marked([]);
    check(`${name}: a save removes the mark`, saved.ok, saved.seen);
    // Deep in a block, sticky scroll holds its header, also in a file with symbols.
    for (const [file, line, headers] of [
      ["bare.p", 50, ["DO TRANSACTION:"]],
      ["deep.p", 50, ["FOR EACH customer EXCLUSIVE-LOCK:"]],
      ["deep.p", 130, ["PROCEDURE Touch:", "    DO TRANSACTION:"]],
    ]) {
      await openFile(page, file);
      await goTo(page, line);
      const stuck = await settle(
        `the sticky lines of ${file}:${line}`,
        () => stickyLines(page),
        (lines) => JSON.stringify(lines) === JSON.stringify(headers),
        20_000,
      );
      check(`${name}: sticky scroll holds the headers around ${file}:${line}`, stuck.ok, stuck.seen);
      await screenshot(page, `${name}-sticky-${file}-${line}`);
    }
    // Fold, from deep in the block, leaves its header and its END.
    await openFile(page, "bare.p");
    await goTo(page, 50);
    await page.keyboard.press("Control+Shift+BracketLeft");
    const folded = await settle(
      "the folded block",
      async () => (await readLines(page)).map((l) => l.text.trimEnd()).filter((text) => text !== ""),
      (lines) => JSON.stringify(lines) === JSON.stringify(["DO TRANSACTION:", "END."]),
      20_000,
    );
    check(`${name}: Fold inside a transaction block leaves its header and END`, folded.ok, folded.seen);
    await openFile(page, "main.p");

    // 7. The setting takes bars away, with no restart.
    addSettings(profile, { "oxabl.transactionView.marks": "transactions" });
    const transactions = await barsAre(inBlock([TRANSACTION]));
    check(`${name}: marks = transactions leaves the scope bars out`, transactions.ok, transactions.seen);
    addSettings(profile, { "oxabl.transactionView.marks": "off" });
    const none = await barsAre({});
    check(`${name}: marks = off removes the bars`, none.ok, none.seen);

    // 8. The transaction hints still show when their setting turns them on.
    addSettings(profile, { "oxabl.inlayHints.transactions": true });
    const hinted = await settle(
      "the transaction hint",
      async () => (await readLines(page)).map((l) => l.text).join("\n"),
      (text) => text.includes("transaction starts"),
    );
    check(`${name}: oxabl.inlayHints.transactions turns the hints on`, hinted.ok, hinted.seen);

    // 9. A statement that an include writes opens the include.
    await openFile(page, "nav.p");
    await goTo(page, 3);
    await statusShows("In a transaction: FOR EACH customer (implicit, line 1)");
    await runCommand(page, "oxabl: Go to Statement That Began the Transaction");
    const included = await settle(
      "the cursor in upd.i",
      () => place(page),
      (seen) => seen === "upd.i Ln 2, Col 1",
    );
    check(`${name}: a statement in an include opens the include`, included.ok, included.seen);
  } finally {
    await vs.close();
    await sleep(1500);
    await stopDaemons(name, runtimeDir);
    await server.close();
  }
}
