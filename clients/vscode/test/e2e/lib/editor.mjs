import path from "node:path";
import fs from "node:fs";
import { SHOTS_DIR } from "./paths.mjs";
import { sleep, waitFor } from "./report.mjs";

const hex = (rgb) => {
  const m = /rgba?\((\d+),\s*(\d+),\s*(\d+)/.exec(rgb);
  return m ? `#${[m[1], m[2], m[3]].map((n) => Number(n).toString(16).padStart(2, "0")).join("")}` : rgb;
};

/** The rendered lines of the editor: [{ text, colors: [hex per character] }], top to bottom. */
export async function readLines(page) {
  const raw = await page.evaluate(() => {
    const lines = [...document.querySelectorAll(".monaco-editor .view-lines .view-line")];
    lines.sort((a, b) => parseFloat(a.style.top) - parseFloat(b.style.top));
    return lines.map((line) => {
      const runs = [];
      const walker = document.createTreeWalker(line, NodeFilter.SHOW_TEXT);
      for (let n = walker.nextNode(); n; n = walker.nextNode()) {
        runs.push({ text: n.textContent, color: getComputedStyle(n.parentElement).color });
      }
      return runs;
    });
  });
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

/** Waits until the rendered lines stop changing, after the language is set. */
export async function settledLines(page, { stableFor = 3, interval = 400, timeout = 30_000 } = {}) {
  let last = "";
  let same = 0;
  return waitFor(
    "the editor tokens to settle",
    async () => {
      const lines = await readLines(page);
      const sig = JSON.stringify(lines);
      same = lines.length > 0 && sig === last ? same + 1 : 0;
      last = sig;
      return same >= stableFor ? lines : null;
    },
    { timeout, interval },
  );
}

/** The language shown in the status bar ("ABL", "Markdown", "Plain Text"). */
export async function statusLanguage(page) {
  return page.evaluate(() => {
    const el = document.querySelector('[id="status.editor.mode"]');
    return el ? el.textContent.trim() : null;
  });
}

export async function waitForLanguage(page, name, timeout = 60_000) {
  let seen = null;
  try {
    await waitFor(
      `the status bar language "${name}"`,
      async () => (seen = await statusLanguage(page)) === name,
      { timeout, interval: 300 },
    );
    return { ok: true, seen };
  } catch {
    return { ok: false, seen };
  }
}

export const bodyText = (page) => page.evaluate(() => document.body.textContent);

export async function waitForText(page, text, timeout = 60_000) {
  await waitFor(`the text "${text}" in the window`, async () => (await bodyText(page)).includes(text), {
    timeout,
    interval: 300,
  });
}

/** True when none of `texts` shows up in the window during `ms`. */
export async function neverShows(page, texts, ms) {
  const end = Date.now() + ms;
  while (Date.now() < end) {
    const body = await bodyText(page);
    const hit = texts.find((t) => body.includes(t));
    if (hit) return hit;
    await sleep(250);
  }
  return null;
}

/** What the Command Palette shows, for the message of a failed attempt. */
async function paletteState(page) {
  const input = page.locator(".quick-input-widget input").first();
  const visible = await input.isVisible().catch(() => false);
  const value = visible ? await input.inputValue().catch(() => "?") : "";
  const rows = await page.locator(".quick-input-list .monaco-list-row").allTextContents().catch(() => []);
  const focused = await page.locator(".quick-input-list .monaco-list-row.focused").allTextContents().catch(() => []);
  return `visible=${visible} input=${JSON.stringify(value)} rows=${rows.length} focused=${JSON.stringify(focused)} first=${JSON.stringify(rows.slice(0, 3))}`;
}

/** One try: open the palette, type the title, wait until its row is focused. Returns the state on failure. */
async function tryCommand(page, title, timeout) {
  const input = page.locator(".quick-input-widget input").first();
  try {
    await page.keyboard.press("F1");
    await input.waitFor({ state: "visible", timeout });
    // The palette fills its list after it opens; text typed before that can be lost when the list
    // is replaced, so wait for rows first.
    await page.locator(".quick-input-list .monaco-list-row").first().waitFor({ state: "visible", timeout });
    await input.focus();
    await page.keyboard.type(title);
    // Enter runs the focused row, so wait until the filter has put the command there.
    await waitFor(
      `"${title}" focused in the Command Palette`,
      async () => {
        const rows = await page.locator(".quick-input-list .monaco-list-row.focused").allTextContents();
        return rows.some((t) => t.includes(title));
      },
      { timeout, interval: 150 },
    );
  } catch {
    return await paletteState(page);
  }
  await page.keyboard.press("Enter");
  return null;
}

/**
 * Runs a command by its title from the Command Palette. A try whose palette did not settle on the
 * command (closed, emptied or filtered under load) is closed and made again; the error names what
 * each try saw.
 */
export async function runCommand(page, title, timeout = 15_000, tries = 3) {
  const seen = [];
  for (let n = 1; n <= tries; n++) {
    const failure = await tryCommand(page, title, timeout / tries);
    if (failure === null) return;
    seen.push(`try ${n}: ${failure}`);
    await page.keyboard.press("Escape");
    await sleep(300);
  }
  throw new Error(`"${title}" never focused in the Command Palette (${seen.join("; ")})`);
}

/** Clicks the button of a notification by its label. */
export async function clickButton(page, label, timeout = 15_000) {
  const button = page.locator(".notification-toast .monaco-button", { hasText: label }).first();
  await button.waitFor({ state: "visible", timeout });
  await button.click();
}

export async function screenshot(page, name) {
  fs.mkdirSync(SHOTS_DIR, { recursive: true });
  const file = path.join(SHOTS_DIR, `${name}.png`);
  await page.screenshot({ path: file });
  return file;
}

/** The text of every status bar item that mentions oxabl. */
export const statusTexts = (page) =>
  page.evaluate(() =>
    [...document.querySelectorAll(".statusbar-item")]
      .map((e) => e.textContent.replace(/\s+/g, " ").trim())
      .filter((t) => t.includes("oxabl")),
  );

/** Samples the oxabl status bar items until `stop()`; `seen` holds every distinct text, in order. */
export function watchStatus(page, interval = 80) {
  const seen = [];
  let running = true;
  const loop = (async () => {
    while (running) {
      for (const t of await statusTexts(page).catch(() => [])) if (!seen.includes(t)) seen.push(t);
      await sleep(interval);
    }
  })();
  return {
    seen,
    stop: async () => {
      running = false;
      await loop;
    },
  };
}

/** The oxabl notification toasts that are showing. */
export const toasts = (page) =>
  page.locator(".notifications-toasts .notification-list-item-message", { hasText: "oxabl" }).allTextContents();

/**
 * Waits for the oxabl toast that holds `text` and returns its message. The same
 * words can be in the window before the toast is, so `waitForText` and then one
 * read of `toasts` can miss it.
 */
export async function waitForToast(page, text, timeout = 60_000) {
  let seen = [];
  try {
    return await waitFor(`an oxabl toast with "${text}"`, async () => (seen = await toasts(page)).find((t) => t.includes(text)), {
      timeout,
      interval: 300,
    });
  } catch (error) {
    throw new Error(`${error.message}; the oxabl toasts: ${JSON.stringify(seen)}`);
  }
}

/**
 * Samples the spinning icons of the oxabl status bar items until `stop()`. Each
 * icon element and each of its CSS animations gets a tag the first time it is
 * seen, so `elements` and `animations` count how often the spinner was rebuilt
 * or its rotation started again.
 */
export function watchSpinner(page, interval = 50) {
  let running = true;
  const loop = (async () => {
    while (running) {
      await page
        .evaluate(() => {
          const w = (window.__oxablSpin ??= { elements: 0, animations: 0 });
          for (const item of document.querySelectorAll(".statusbar-item")) {
            if (!item.id.includes("oxabl")) continue;
            for (const icon of item.querySelectorAll(".codicon-modifier-spin")) {
              if (!icon.__oxablSeen) {
                icon.__oxablSeen = true;
                w.elements += 1;
              }
              for (const a of icon.getAnimations()) {
                if (!a.__oxablSeen) {
                  a.__oxablSeen = true;
                  w.animations += 1;
                }
              }
            }
          }
        })
        .catch(() => {});
      await sleep(interval);
    }
  })();
  return {
    stop: async () => {
      running = false;
      await loop;
      return page.evaluate(() => window.__oxablSpin ?? { elements: 0, animations: 0 });
    },
  };
}
