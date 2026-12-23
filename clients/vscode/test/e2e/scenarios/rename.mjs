import fs from "node:fs";
import path from "node:path";
import { bodyText, screenshot, waitForLanguage } from "../lib/editor.mjs";
import { stopDaemons } from "../lib/daemon.mjs";
import { startFakeGitHub } from "../lib/fake-github.mjs";
import { check, sleep, waitFor } from "../lib/report.mjs";
import { installVsix, launch, makeProfile } from "../lib/vscode.mjs";

// A real `oxabl` (OXABL_E2E_OXABL) in a real VS Code: F2 renames a class with its file through the
// Refactor Preview, then a method and a program, whose file moves too. OXABL_E2E_RUNTIME names a
// short directory: VS Code's own socket must fit in 107 characters.

const CART =
  "CLASS shop.Cart:\n" +
  "    METHOD PUBLIC INTEGER Total():\n" +
  "        RETURN 1.\n" +
  "    END METHOD.\n" +
  "END CLASS.\n";
const USE =
  "DEFINE VARIABLE oCart AS shop.Cart NO-UNDO.\n" +
  "oCart = NEW shop.Cart().\n" +
  "MESSAGE oCart:Total().\n" +
  "RUN lib/worker.p.\n";

const FILES = {
  "oxabl.toml": '[workspace]\nname = "rename"\n[workspace.sources]\ninclude_paths = ["."]\n',
  "shop/Cart.cls": CART,
  "lib/worker.p": 'MESSAGE "work".\n',
  "use.p": USE,
};

const cursor = async (page) => {
  const text = await page.evaluate(() => document.querySelector('[id="status.editor.selection"]')?.textContent ?? "");
  const m = /Ln (\d+), Col (\d+)/.exec(text);
  return m ? { line: Number(m[1]), col: Number(m[2]) } : null;
};

/** Put the cursor on 1-based `line`, `col` of the active editor. */
async function moveTo(page, line, col) {
  await page.keyboard.press("Control+G");
  await page.locator(".quick-input-widget input").first().waitFor({ state: "visible", timeout: 15_000 });
  await page.keyboard.type(`${line}:${col}`);
  await page.keyboard.press("Enter");
  await waitFor(`the cursor at ${line}:${col}`, async () => {
    const at = await cursor(page);
    return at?.line === line && at?.col === col;
  });
}

const until = (what, fn, timeout = 30_000) =>
  waitFor(what, fn, { timeout, interval: 300 })
    .then(() => true)
    .catch(() => false);

/**
 * Press F2 at `line`, `col`, and give the input of the rename box, or null when none opens. The
 * first F2 can come before the server has the file: ask again until it answers.
 */
async function renameBox(page, line, col, placeholder) {
  const input = page.locator(".rename-box input").first();
  for (let attempt = 0; attempt < 10; attempt++) {
    await moveTo(page, line, col);
    await page.keyboard.press("F2");
    const shown = await until("the rename box", async () => (await input.isVisible()) && (await input.inputValue()) === placeholder, 6_000);
    if (shown) return input;
    await page.keyboard.press("Escape");
  }
  return null;
}

export async function rename(ctx) {
  const name = "rename";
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
    },
  });
  const file = (relative) => path.join(profile.workspace, relative);
  for (const [relative, text] of Object.entries(FILES)) {
    fs.mkdirSync(path.dirname(file(relative)), { recursive: true });
    fs.writeFileSync(file(relative), text);
  }
  const holds = (relative, text) => fs.existsSync(file(relative)) && fs.readFileSync(file(relative), "utf8") === text;
  const disk = () =>
    fs
      .readdirSync(profile.workspace, { recursive: true })
      .filter((entry) => fs.statSync(file(entry)).isFile())
      .map((entry) => `${entry}: ${JSON.stringify(fs.readFileSync(file(entry), "utf8"))}`)
      .join(" | ");
  installVsix(ctx.exe, profile, ctx.vsix);
  const server = await startFakeGitHub();
  const vs = await launch(ctx.exe, profile, {
    open: ["use.p"],
    env: { OXABL_UPDATE_API_URL: server.url, XDG_RUNTIME_DIR: runtimeDir },
  });
  const page = vs.page;
  try {
    const lang = await waitForLanguage(page, "ABL");
    check(`${name}: the language is ABL`, lang.ok, `status bar shows ${lang.seen}`);

    // 1. A class, through the preview: the file is renamed only after Apply.
    let input = await renameBox(page, 2, USE.split("\n")[1].indexOf("shop.Cart") + 7, "Cart");
    check(`${name}: F2 on a class offers its name`, input !== null);
    if (input === null) return;
    await input.fill("Trolley");
    await input.press("Control+Enter");
    const apply = page.locator(".monaco-button", { hasText: /^Apply/ }).first();
    const previewed = await until("the Refactor Preview", async () => {
      const text = await bodyText(page);
      return (await apply.isVisible()) && text.includes("Trolley.cls");
    });
    check(`${name}: the preview shows the new file name`, previewed);
    await screenshot(page, `${name}-preview`);
    check(`${name}: the preview changes no file`, holds("shop/Cart.cls", CART) && holds("use.p", USE), disk());
    await apply.click();
    const trolley = CART.replace("Cart", "Trolley");
    let used = USE.replaceAll("shop.Cart", "shop.Trolley");
    const moved = await until(
      "the renamed class on disk",
      async () => holds("shop/Trolley.cls", trolley) && !fs.existsSync(file("shop/Cart.cls")) && holds("use.p", used),
    );
    check(`${name}: Apply renames the class and its file`, moved, disk());

    // 2. A method: the server has seen the moved file.
    input = await renameBox(page, 3, USE.split("\n")[2].indexOf("Total") + 2, "Total");
    check(`${name}: F2 on a method offers its name after the class moved`, input !== null);
    if (input === null) return;
    await input.fill("Sum");
    await input.press("Enter");
    used = used.replace("Total", "Sum");
    const method = await until(
      "the renamed method on disk",
      async () => holds("shop/Trolley.cls", trolley.replace("Total", "Sum")) && holds("use.p", used),
    );
    check(`${name}: F2 renames a method in both files`, method, disk());

    // 3. A program, from its RUN.
    input = await renameBox(page, 4, USE.split("\n")[3].indexOf("worker") + 2, "worker");
    check(`${name}: F2 on a RUN offers the program name`, input !== null);
    if (input === null) return;
    await input.fill("helper");
    await input.press("Enter");
    used = used.replace("worker", "helper");
    const program = await until(
      "the renamed program on disk",
      async () => holds("lib/helper.p", FILES["lib/worker.p"]) && !fs.existsSync(file("lib/worker.p")) && holds("use.p", used),
    );
    check(`${name}: F2 renames a program and its file`, program, disk());
    await screenshot(page, `${name}-done`);
  } finally {
    await vs.close();
    await sleep(1500);
    await stopDaemons(name, runtimeDir);
    await server.close();
  }
}
