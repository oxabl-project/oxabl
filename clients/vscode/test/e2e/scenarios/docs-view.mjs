import fs from "node:fs";
import http from "node:http";
import path from "node:path";
import { runCommand, screenshot, waitForLanguage } from "../lib/editor.mjs";
import { stopDaemons } from "../lib/daemon.mjs";
import { startFakeDocs, stripedPng } from "../lib/fake-docs.mjs";
import { startFakeGitHub } from "../lib/fake-github.mjs";
import { check, sleep, waitFor } from "../lib/report.mjs";
import { installVsix, launch, makeProfile } from "../lib/vscode.mjs";

// A real `oxabl` (OXABL_E2E_OXABL) in a real VS Code, with a fake documentation API
// (`lib/fake-docs.mjs`, synthetic pages): the command "oxabl: Open Documentation at Cursor" asks the
// server what the name at the cursor is and fetches that page of the bundle of the project's
// version (`proversion = "12.8"`). A second open of a page sends no request.
// OXABL_E2E_RUNTIME names a short directory: VS Code's own socket must fit in 107 characters.

const MAIN = [
  "DEFINE VARIABLE hBuf AS HANDLE NO-UNDO.",
  "DEFINE VARIABLE cName AS CHARACTER NO-UNDO.",
  "DEFINE VARIABLE oObj AS Progress.Lang.Object NO-UNDO.",
  "cName = SUBSTRING(\"abc\", 1, 2).",
  "cName = hBuf:NAME.",
  "cName = oObj:ToString().",
  "",
].join("\n");

const REF = "openedge-abl-reference-128";
/** A server that no page of the site is on: the view must ask it for nothing. */
async function startTrap() {
  const requests = [];
  const server = http.createServer((req, res) => {
    requests.push(req.url);
    res.writeHead(200, { "content-type": "image/png" }).end(stripedPng(4, 4));
  });
  await new Promise((resolve) => server.listen(0, "127.0.0.1", resolve));
  return {
    url: `http://127.0.0.1:${server.address().port}`,
    requests,
    close: () => new Promise((resolve) => (server.closeAllConnections(), server.close(resolve))),
  };
}

/** The images that the class page names: one of the site, one of another server, one that the site redirects there. */
const classImages = (trap) =>
  `<p><img src="https://docs-be.progress.com/bundle/${REF}/page/shot.png?_LANG=enus" alt="A shot"></p>` +
  `<p><img src="${trap}/bundle/${REF}/page/trap.png" alt="Elsewhere"></p>` +
  `<p><img src="away.png" alt="Redirected"></p>`;
const PAGES = {
  [`${REF}/SUBSTRING-function.html`]: "SUBSTRING function",
  [`${REF}/NAME-attribute.html`]: "NAME attribute",
  [`${REF}/Progress.Lang.Object-class.html`]: {
    html:
      "<h1>Progress.Lang.Object class</h1>" +
      `<ul><li><a href="https://docs-be.progress.com/bundle/${REF}/page/ToString-method.html">ToString( )</a></li></ul>` +
      `<ul><li><a href="https://docs-be.progress.com/bundle/${REF}/page/Equals-method.html">Equals( )</a></li></ul>` +
      "<script>window.__pageScriptRan = true</script>" +
      '<img src="x" onerror="window.__pageScriptRan = true">' +
      '<a href="javascript:window.__pageScriptRan = true">js link</a>',
  },
  [`${REF}/Equals-method.html`]: {
    html:
      "<h1>Equals method</h1>" +
      '<p><a href="https://docs-be.progress.com/bundle/abl-reference/page/Compare-class.html">The same in OpenEdge 13</a></p>',
  },
  "abl-reference/Compare-class.html": "Compare class",
  [`${REF}/ToString-method.html`]: "ToString method",
};
const TOCS = {
  [REF]: [["SUBSTRING function", "SUBSTRING-function.html"]],
  "openedge-abl-api-reference-128": [["OpenEdge.Core.String class", "OpenEdge.Core.String.html"]],
};

const rows = (page, selector) =>
  page.evaluate((sel) => [...document.querySelectorAll(sel)].map((r) => r.textContent.replace(/ /g, " ").trim()), selector);
const tabs = (page) => rows(page, ".tab");

/** The frame that holds the page of the documentation view, when a webview shows one. */
async function pageFrame(page) {
  for (const frame of page.frames()) {
    if (!frame.url().startsWith("vscode-webview://") && frame.url() !== "about:blank") continue;
    try {
      if ((await frame.locator("main#ox-page").count()) > 0) return frame;
    } catch {
      // A frame that is gone.
    }
  }
  return undefined;
}

const until = (what, fn, timeout = 30_000) =>
  waitFor(what, fn, { timeout, interval: 300 })
    .then(() => true)
    .catch(() => false);

/** Make main.p the active editor and wait until it is: a panel that is still loading may take the focus. */
async function focusMain(page) {
  for (let attempt = 0; attempt < 5; attempt++) {
    await runCommand(page, "View: Focus First Editor Group");
    await page.locator(".tab", { hasText: "main.p" }).first().click();
    const active = await until("main.p active", async () => (await rows(page, ".editor-group-container.active .tab.active")).some((t) => t.includes("main.p")), 5_000);
    if (active) {
      await sleep(300);
      return;
    }
  }
}

/** The text of the hover widget after "Show or Focus Hover" at 1-based `line`, `col`; empty when none shows. */
async function hoverText(page, line, col) {
  await focusMain(page);
  await moveTo(page, line, col);
  await runCommand(page, "Show or Focus Hover");
  await until("a hover", async () => (await rows(page, ".monaco-hover-content")).some((t) => t.includes("Progress documentation")), 60_000);
  await sleep(1500);
  const text = (await rows(page, ".monaco-hover-content")).join(" | ");
  await page.keyboard.press("Escape");
  await sleep(500);
  return text;
}

/** Put the cursor on 1-based `line`, `col` of the active editor. */
async function moveTo(page, line, col) {
  await page.keyboard.press("Control+G");
  await page.locator(".quick-input-widget input").first().waitFor({ state: "visible", timeout: 15_000 });
  await page.keyboard.type(`${line}:${col}`);
  await page.keyboard.press("Enter");
  await sleep(300);
}

function lineCol(text, needle, into = 1) {
  const at = text.indexOf(needle);
  const before = text.slice(0, at);
  return { line: before.split("\n").length, col: at - before.lastIndexOf("\n") + into };
}

/** The files of the image cache in the profile. */
function cachedImages(profile) {
  return fs
    .readdirSync(profile.userData, { recursive: true })
    .filter((file) => file.endsWith(".img"))
    .map((file) => path.join(profile.userData, file));
}

/** Change settings of the window as a person does in `settings.json`. */
function changeSettings(profile, changes) {
  const file = path.join(profile.userData, "User", "settings.json");
  fs.writeFileSync(file, JSON.stringify({ ...JSON.parse(fs.readFileSync(file, "utf8")), ...changes }, null, 2));
}

const naturalWidths = (frame) => frame.locator("main#ox-page .ox-image img").evaluateAll((images) => images.map((i) => i.naturalWidth));

/** The images of the class page in the webview: shown, refused, enlarged, re-encoded, and turned off. */
async function checkImages(name, page, frame, profile, { imageRequests, trap }) {
  const notes = () => frame.locator("main#ox-page .ox-image-note:visible").allTextContents();
  const shown = await until("the image", async () => (await naturalWidths(frame)).includes(64), 30_000);
  check(`${name}: the image of the page is shown`, shown, `natural widths: ${(await naturalWidths(frame)).join(" ")}`);
  // The third is the `<img src="x">` of the class page.
  await until("the notes of the refused images", async () => (await notes()).filter((t) => t.includes("does not load")).length === 3, 30_000);
  const texts = await notes();
  check(
    `${name}: an image of another server and a redirect to one say why, with their alternative text`,
    texts.some((t) => t.startsWith("Elsewhere (")) && texts.some((t) => t.startsWith("Redirected (")),
    texts.join(" | "),
  );
  check(
    `${name}: the images of the page are asked for once, from the documentation site`,
    imageRequests().sort().join(" ") === [`/bundle/${REF}/page/away.png?_LANG=enus`, `/bundle/${REF}/page/shot.png?_LANG=enus`].join(" "),
    imageRequests().join(" | "),
  );
  check(`${name}: no request goes to another server`, trap.requests.length === 0, trap.requests.join(" | "));
  const addresses = await frame.locator("img").evaluateAll((images) => images.map((i) => i.getAttribute("src")).filter(Boolean));
  check(`${name}: every image of the webview is a data URL`, addresses.every((a) => a.startsWith("data:")), addresses.join(" | ").slice(0, 200));

  const webp = () => cachedImages(profile).filter((file) => fs.readFileSync(file, "latin1").startsWith("{") && fs.readFileSync(file, "latin1").includes('"type":"image/webp"'));
  const encoded = await until("the re-encoded image", async () => webp().length === 1, 30_000);
  check(`${name}: the image is kept re-encoded as WebP`, encoded, cachedImages(profile).map((f) => fs.readFileSync(f, "latin1").split("\n")[0]).join(" | "));

  const zoom = frame.locator("main#ox-page .ox-zoom").first();
  const dialog = frame.locator("#ox-zoomed");
  await zoom.click();
  const large = await until("the large image", async () => (await dialog.locator("img").evaluate((i) => i.naturalWidth)) === 64 && (await dialog.isVisible()), 10_000);
  check(`${name}: a click opens the image large`, large);
  await dialog.locator("img").click();
  check(`${name}: a click closes the large image`, await until("closed", async () => !(await dialog.isVisible()), 10_000));
  await zoom.focus();
  await page.keyboard.press("Enter");
  check(`${name}: Enter on the image opens it large`, await until("open", async () => dialog.isVisible(), 10_000));
  await screenshot(page, `${name}-image-large`);
  await page.keyboard.press("Escape");
  check(`${name}: Escape closes it`, await until("closed", async () => !(await dialog.isVisible()), 10_000));
  check(`${name}: the focus goes back to the image`, await zoom.evaluate((b) => document.activeElement === b));

  changeSettings(profile, { "workbench.colorTheme": "Default High Contrast" });
  const contrast = () => zoom.evaluate((b) => getComputedStyle(b).borderTopColor);
  const bordered = await until("the high contrast border", async () => !["rgba(0, 0, 0, 0)", "transparent"].includes(await contrast()), 30_000);
  check(`${name}: a high contrast theme shows the border of an image`, bordered, await contrast());
  await screenshot(page, `${name}-images-high-contrast`);

  const asked = imageRequests().length;
  changeSettings(profile, { "oxabl.docs.images": false });
  let after;
  const off = await until(
    "the page with images off",
    async () => (after = await pageFrame(page)) !== undefined && (await after.locator(".ox-image-note", { hasText: "turned off" }).count()) === 4,
    30_000,
  );
  check(`${name}: with the setting off the page shows no image`, off && (await naturalWidths(after)).length === 0);
  check(`${name}: with the setting off no image is asked for`, imageRequests().length === asked, imageRequests().slice(asked).join(" | "));
  changeSettings(profile, { "oxabl.docs.images": true });
  const back = await until("the images again", async () => (after = await pageFrame(page)) !== undefined && (await naturalWidths(after)).includes(64), 30_000);
  check(`${name}: with the setting on again the saved image shows`, back);
}

export async function docsView(ctx) {
  const name = "docs-view";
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
  const config = [
    '[workspace]\nname = "docs-view"\n[workspace.preprocessor]\nproversion = "12.8"\n',
    '[workspace.sources]\ndirectories = ["src"]\ninclude_paths = ["src"]\n',
  ].join("\n");
  const files = { "oxabl.toml": config, "src/main.p": MAIN };
  for (const [file, text] of Object.entries(files)) {
    fs.mkdirSync(path.dirname(path.join(profile.workspace, file)), { recursive: true });
    fs.writeFileSync(path.join(profile.workspace, file), text);
  }
  installVsix(ctx.exe, profile, ctx.vsix);
  const server = await startFakeGitHub();
  const trap = await startTrap();
  const classKey = `${REF}/Progress.Lang.Object-class.html`;
  const docs = await startFakeDocs({
    pages: { ...PAGES, [classKey]: { html: PAGES[classKey].html + classImages(trap.url) } },
    tocs: TOCS,
    images: {
      [`${REF}/shot.png`]: stripedPng(64, 48),
      [`${REF}/away.png`]: { location: `${trap.url}/away.png` },
    },
  });
  const imageRequests = () => docs.requests.filter((u) => u.includes(".png"));
  const vs = await launch(ctx.exe, profile, {
    open: ["src/main.p"],
    env: { OXABL_UPDATE_API_URL: server.url, OXABL_DOCS_API_URL: docs.url, XDG_RUNTIME_DIR: runtimeDir },
  });
  const page = vs.page;
  const pageRequests = () => docs.requests.filter((u) => u.startsWith("/bundle/"));
  try {
    const lang = await waitForLanguage(page, "ABL");
    check(`${name}: the language is ABL`, lang.ok, `status bar shows ${lang.seen}`);
    check(`${name}: no request goes out before a person opens a page`, docs.requests.length === 0, docs.requests.join(" | "));

    // Hover on a built-in: with no saved page it shows the title and the link and sends no request.
    const sub = lineCol(MAIN, "SUBSTRING(", 2);
    const before = await hoverText(page, sub.line, sub.col);
    check(`${name}: hover shows the title and the link`, before.includes("SUBSTRING function") && before.includes("Progress documentation"), before);
    check(`${name}: hover shows no description before the page is saved`, !before.includes("Synthetic text"), before);
    check(`${name}: hover sends no request`, docs.requests.length === 0, docs.requests.join(" | "));

    /** F1 at `needle` of main.p: the page that the fake server must be asked for, and the tab it opens. */
    const openAt = async (needle, into, expectPaths, tab) => {
      await focusMain(page);
      const at = lineCol(MAIN, needle, into);
      const before = pageRequests().length;
      let seen = [];
      // The first request can come before the server has the file: ask again until it answers.
      const ok = await until(
        `the pages for ${needle}`,
        async () => {
          await focusMain(page);
          await moveTo(page, at.line, at.col);
          await page.keyboard.press("Shift+F1");
          await sleep(1500);
          seen = pageRequests().slice(before);
          return expectPaths.every((p) => seen.includes(p));
        },
        90_000,
      );
      check(`${name}: F1 at ${needle} asks for ${expectPaths.join(", ")}`, ok, `requests: ${seen.join(" | ")}`);
      const shown = await until(`the tab ${tab}`, async () => (await tabs(page)).some((t) => t.includes(tab)), 15_000);
      check(`${name}: the page of ${needle} shows in a tab named ${tab}`, shown, `tabs: ${(await tabs(page)).join(" | ")}`);
    };

    await openAt("SUBSTRING(", 2, [`/bundle/${REF}/page/SUBSTRING-function.html`], "SUBSTRING function");
    // With the page saved, hover shows one line of it, still with no request.
    const saved = docs.requests.length;
    const after = await hoverText(page, sub.line, sub.col);
    check(`${name}: hover shows the first sentence of the saved page`, after.includes("Synthetic text for SUBSTRING function."), after);
    check(`${name}: hover on a saved page sends no request`, docs.requests.length === saved, docs.requests.slice(saved).join(" | "));
    await openAt("NAME.", 1, [`/bundle/${REF}/page/NAME-attribute.html`], "NAME attribute");
    await openAt("Progress.Lang.Object NO-UNDO", 2, [`/bundle/${REF}/page/Progress.Lang.Object-class.html`], "Progress.Lang.Object");

    // The page of the class holds a script, an image handler and a script link: none runs, and the
    // document has only the script of the extension. A link of the page to another page opens it in the view.
    let frame;
    const framed = await until("the page in the webview", async () => (frame = await pageFrame(page)) !== undefined, 30_000);
    check(`${name}: the webview shows the page text`, framed && (await frame.locator("main#ox-page h1").textContent()) === "Progress.Lang.Object class");
    if (framed) {
      await sleep(1000);
      check(`${name}: no script of the page ran`, (await frame.evaluate(() => window.__pageScriptRan)) === undefined);
      check(`${name}: the page text holds no script element`, (await frame.locator("main#ox-page script").count()) === 0);
      check(
        `${name}: no script of the document holds the script of the page`,
        (await frame.evaluate(() => [...document.scripts].some((s) => s.textContent.includes("__pageScriptRan")))) === false,
      );
      check(`${name}: the page text has no event handler and no script link`, (await frame.locator("[onerror], [onclick], a[href^='javascript']").count()) === 0);
      await checkImages(name, page, frame, profile, { imageRequests, trap });
      frame = await pageFrame(page);
      const before = pageRequests().length;
      await frame.locator("main#ox-page a", { hasText: "Equals" }).click();
      const followed = await until("the linked page", async () => pageRequests().slice(before).includes(`/bundle/${REF}/page/Equals-method.html`), 30_000);
      check(`${name}: a link of the page opens that page in the view`, followed, pageRequests().slice(before).join(" | "));
      // The panel takes the focus when the linked page has loaded: let it finish before the editor is used again.
      await until("the linked page in the tab", async () => (await tabs(page)).some((t) => t.includes("Equals method")), 30_000);
      await sleep(2000);
    }

    // A link of a 12.8 page into the 13 bundle opens that page and leaves the version of the window: the
    // next name that is opened is a page of 12.8 again.
    const linked = await pageFrame(page);
    if (linked) {
      const before13 = pageRequests().length;
      await linked.locator("main#ox-page a", { hasText: "OpenEdge 13" }).click();
      const crossed = await until("the page of the other version", async () => pageRequests().slice(before13).includes("/bundle/abl-reference/page/Compare-class.html"), 30_000);
      check(`${name}: a link into another version's bundle opens that page`, crossed, pageRequests().slice(before13).join(" | "));
      await until("the page of the other version in the tab", async () => (await tabs(page)).some((t) => t.includes("Compare class")), 30_000);
      await sleep(2000);
    }
    const beforeToString = pageRequests().length;
    await openAt("ToString(", 2, [`/bundle/${REF}/page/ToString-method.html`], "Progress.Lang.Object:ToString");
    check(
      `${name}: after a link into another version, F1 still asks the bundle of the window's version`,
      !pageRequests().slice(beforeToString).some((u) => u.startsWith("/bundle/abl-reference/")),
      pageRequests().slice(beforeToString).join(" | "),
    );
    check(`${name}: no page makes a request for a table of contents`, !docs.requests.some((u) => u.startsWith("/api/")), docs.requests.join(" | "));
    await screenshot(page, `${name}-pages`);

    // A second open of a cached page sends no request.
    const count = docs.requests.length;
    await focusMain(page);
    const again = lineCol(MAIN, "SUBSTRING(", 2);
    await moveTo(page, again.line, again.col);
    await page.keyboard.press("Shift+F1");
    await until("the page again", async () => (await tabs(page)).some((t) => t.includes("SUBSTRING function")), 15_000);
    await sleep(1500);
    check(`${name}: a second open of a page makes no request`, docs.requests.length === count, docs.requests.slice(count).join(" | "));
  } finally {
    await vs.close();
    await sleep(1500);
    await stopDaemons(name, runtimeDir);
    await docs.close();
    await trap.close();
    await server.close();
  }
}
