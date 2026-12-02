import fs from "node:fs";
import path from "node:path";
import { clickButton, runCommand, screenshot, waitForLanguage, waitForText } from "../lib/editor.mjs";
import { stopDaemons } from "../lib/daemon.mjs";
import { fakesRun, bundledFile, copyBinary, fingerprint, machineFacts, newerThan, OLDER, recordFile, watchWindow, writeInstallRecord } from "../lib/bundled.mjs";
import { startFakeGitHub } from "../lib/fake-github.mjs";
import { readLog, writeFakeOxabl } from "../lib/fake-oxabl.mjs";
import { check, waitFor } from "../lib/report.mjs";
import { binaryVersion } from "../lib/vsix.mjs";
import { addSettings, installVsix, launch, logSessions, makeProfile, outputLog, pathWithoutOxabl, waitForLog } from "../lib/vscode.mjs";

// A platform VSIX that carries the oxabl binary (the real one, OXABL_E2E_OXABL, packaged by
// scripts/package-vsix.sh --target) in a real VS Code: which binary the language server runs
// and which notices a person sees. Every session has its own profile, install record
// (XDG_DATA_HOME), install path (OXABL_INSTALL_DIR) and a PATH with no oxabl, so no scenario
// meets the oxabl of the machine. A fake `oxabl` (lib/fake-oxabl.mjs) stands in for another
// version where it has to run, which needs a shebang: those sessions run on Linux only.

const INSTALL_PROMPT = "The oxabl CLI is not installed";
const OLDER_NOTICE = "is older than the oxabl";
const UNMANAGED_NOTICE = "The editor now uses the oxabl";
const NOTICES = [INSTALL_PROMPT, OLDER_NOTICE, UNMANAGED_NOTICE, "now carries the oxabl CLI"];

const runtimeRoot = () => {
  if (!process.env.OXABL_E2E_RUNTIME) throw new Error("OXABL_E2E_RUNTIME must name a short directory");
  return path.resolve(process.env.OXABL_E2E_RUNTIME);
};

/** The `notice: <kind>` lines of the output channel of the newest session. */
const noticeLines = (profile) => outputLog(profile).split("\n").filter((l) => l.includes("notice: "));

/** The `oxabl binary:` line of the newest session: the binary the editor chose, its version and why. */
function chosen(profile) {
  const m = /oxabl binary: (.+) \((\S+)\), (.+)$/m.exec(outputLog(profile));
  return m ? { command: m[1], version: m[2], reason: m[3].trim() } : undefined;
}

const sameFile = (a, b) => {
  try {
    return fs.realpathSync(a) === fs.realpathSync(b);
  } catch {
    return false;
  }
};

/** The first session: a profile with the platform VSIX installed and the fake GitHub that has nothing newer. */
async function prepare(ctx, tag, { mode = "off", settings = {}, real, setup }) {
  const name = `bundled-${tag}`;
  const profile = makeProfile(name, { files: ["outline.p"], settings: { "oxabl.updates": mode, "oxabl.build.enable": false, ...settings } });
  if (real) {
    fs.writeFileSync(path.join(profile.workspace, "oxabl.toml"), '[workspace]\nname = "bundled"\n[workspace.sources]\ninclude_paths = ["."]\n');
  }
  installVsix(ctx.exe, profile, ctx.platformVsix);
  const made = setup?.(profile) ?? {};
  if (made.settings) addSettings(profile, made.settings);
  const server = await startFakeGitHub({ installed: ctx.installed, newest: ctx.installed });
  const runtime = path.join(runtimeRoot(), tag);
  fs.mkdirSync(runtime, { recursive: true, mode: 0o700 });
  const logFile = path.join(profile.root, "fake-oxabl.log");
  const env = { OXABL_UPDATE_API_URL: server.url, FAKE_OXABL_LOG: logFile, XDG_RUNTIME_DIR: runtime, ...made.env };
  return {
    name,
    profile,
    server,
    runtime,
    log: () => readLog(logFile),
    start: () => launch(ctx.exe, profile, { open: ["outline.p"], env }),
    // VS Code rewrites its own keys at start (a theme name), so the check reads the keys of the extension.
    settingsText: () => {
      const all = JSON.parse(fs.readFileSync(path.join(profile.userData, "User", "settings.json"), "utf8"));
      return JSON.stringify(Object.fromEntries(Object.entries(all).filter(([k]) => k.startsWith("oxabl"))));
    },
    // The daemon of a real server outlives the window.
    end: async () => {
      await server.close();
    },
    ...made,
  };
}

/** The Outline view lists the symbols of `outline.p`: the language server that the editor chose answers. */
async function expectOutline(page, name) {
  await waitForLanguage(page, "ABL");
  await page.locator(".monaco-editor .view-lines").first().click();
  await runCommand(page, "Explorer: Focus on Outline View");
  // The folders pane would leave the Outline view too short to render every row.
  const folders = page.locator(".pane-header", { hasText: "workspace" }).first();
  if ((await folders.getAttribute("aria-expanded")) === "true") await folders.click();
  let rows = [];
  const read = () =>
    page.evaluate(() => [...document.querySelectorAll(".outline-tree .monaco-list-row")].map((r) => r.textContent.replace(/ /g, " ").trim()));
  await waitFor(
    "the Outline view to list ShowOrders and AddTax",
    async () => ((rows = await read()), ["ShowOrders", "AddTax"].every((n) => rows.some((r) => r.startsWith(n)))),
    { timeout: 60_000, interval: 500 },
  ).catch(() => {});
  check(`${name}: the Outline view lists ShowOrders and AddTax (the language server answers)`, ["ShowOrders", "AddTax"].every((n) => rows.some((r) => r.startsWith(n))), `rows: ${rows.join(" | ")}`);
}

/** The checks every session shares: nothing that the extension does not own was written. */
function expectNothingWritten(name, p, { bundledBefore, others = {} }) {
  const bundled = bundledFile(p.profile);
  const after = fingerprint(bundled);
  check(`${name}: the bundled binary is unchanged (size, mtime, content)`, JSON.stringify(after) === JSON.stringify(bundledBefore), `${JSON.stringify(bundledBefore)} -> ${JSON.stringify(after)}`);
  for (const [file, before] of Object.entries(others)) {
    check(`${name}: ${path.basename(path.dirname(file))}/${path.basename(file)} is unchanged (size, mtime, content)`, JSON.stringify(fingerprint(file)) === JSON.stringify(before));
  }
  const installDir = path.join(p.profile.root, "bin");
  const installed = fs.existsSync(installDir) ? fs.readdirSync(installDir) : [];
  check(`${name}: nothing was installed at the install path`, installed.length === 0, installed.join(", "));
  if (!p.hasRecord) check(`${name}: no install record was written`, !fs.existsSync(recordFile(p.profile)));
}

/**
 * Starts the window and runs `body` with a watcher on the notices. The watcher runs from the first
 * moment, because a notice may close before a later check.
 */
async function window(p, body) {
  const vs = await p.start();
  const watcher = watchWindow(vs.page, NOTICES);
  try {
    await body(vs.page, watcher);
  } finally {
    await watcher.stop();
    await vs.close();
  }
  return watcher.seen;
}

export async function bundled(ctx) {
  if (!process.env.OXABL_E2E_OXABL) throw new Error("OXABL_E2E_OXABL must name the oxabl binary");
  const real = path.resolve(process.env.OXABL_E2E_OXABL);
  const version = binaryVersion(real);
  const machineBefore = machineFacts();

  // 1. Nothing else on the machine: the editor runs the bundled binary and shows nothing.
  {
    const p = await prepare(ctx, "only", { real: true });
    const name = p.name;
    const bundledBefore = fingerprint(bundledFile(p.profile));
    const settingsBefore = p.settingsText();
    try {
      const seen = await window(p, async (page, watcher) => {
        await waitForLog(p.profile, "oxabl binary:");
        await expectOutline(page, name);
        await screenshot(page, name);
        await new Promise((r) => setTimeout(r, 3_000));
      });
      check(`${name}: no install prompt and no notice showed in the window`, seen.size === 0, [...seen].join(" | "));
      const pick = chosen(p.profile);
      check(`${name}: the log names server/oxabl of the extension and "bundled"`, !!pick && sameFile(pick.command, bundledFile(p.profile)) && pick.reason === "bundled", JSON.stringify(pick));
      check(`${name}: the log gives the bundled version ${version}`, pick?.version === version, JSON.stringify(pick));
      check(`${name}: the output channel logs no notice`, noticeLines(p.profile).length === 0, noticeLines(p.profile).join(" | "));
      check(`${name}: the oxabl keys of settings.json are unchanged`, p.settingsText() === settingsBefore);
      expectNothingWritten(name, p, { bundledBefore });
    } finally {
      await stopDaemons(name, p.runtime);
      await p.end();
    }
  }

  // 2. A managed CLI at the same version: the managed binary is not older, so it runs (and says so).
  {
    const p = await prepare(ctx, "managed-same", {
      real: true,
      setup: (profile) => {
        const managed = copyBinary(real, path.join(profile.root, "managed"));
        writeInstallRecord(profile, managed);
        return { managed };
      },
    });
    p.hasRecord = true;
    const name = p.name;
    const bundledBefore = fingerprint(bundledFile(p.profile));
    try {
      await window(p, async (page, watcher) => {
        await waitForLog(p.profile, "oxabl binary:");
        await expectOutline(page, name);
        await new Promise((r) => setTimeout(r, 3_000));
        check(`${name}: no install prompt and no notice show`, watcher.seen.size === 0, [...watcher.seen].join(" | "));
      });
      const pick = chosen(p.profile);
      check(`${name}: the log says "managed install" and names the managed file`, !!pick && sameFile(pick.command, p.managed) && pick.reason === "managed install", JSON.stringify(pick));
      check(`${name}: the output channel logs no notice`, noticeLines(p.profile).length === 0, noticeLines(p.profile).join(" | "));
      expectNothingWritten(name, p, { bundledBefore, others: { [p.managed]: fingerprint(p.managed) } });
    } finally {
      await stopDaemons(name, p.runtime);
      await p.end();
    }
  }

  if (fakesRun) {
    await managedNewer(ctx, version);
    await managedOlder(ctx, version);
    await unmanagedOther(ctx, version, real);
    await settingWins(ctx, version);
  } else {
    console.log("   skipped on Windows: the sessions with a fake oxabl of another version (a fake needs a shebang)");
  }

  // 3. An unmanaged binary of the same version needs no notice.
  {
    const p = await prepare(ctx, "unmanaged-same", {
      real: true,
      setup: (profile) => {
        // The default install path (OXABL_INSTALL_DIR), with no record: not the extension's to touch.
        const unmanaged = copyBinary(real, path.join(profile.root, "bin"));
        return { unmanaged };
      },
    });
    const name = p.name;
    const bundledBefore = fingerprint(bundledFile(p.profile));
    const unmanagedBefore = fingerprint(p.unmanaged);
    try {
      await window(p, async (page, watcher) => {
        await waitForLog(p.profile, "oxabl binary:");
        await expectOutline(page, name);
        await new Promise((r) => setTimeout(r, 3_000));
        check(`${name}: no notice shows for an unmanaged binary of the same version`, watcher.seen.size === 0, [...watcher.seen].join(" | "));
      });
      const pick = chosen(p.profile);
      check(`${name}: the editor runs the bundled binary`, !!pick && sameFile(pick.command, bundledFile(p.profile)) && pick.reason === "bundled", JSON.stringify(pick));
      check(`${name}: the unmanaged binary is unchanged`, JSON.stringify(fingerprint(p.unmanaged)) === JSON.stringify(unmanagedBefore));
      check(`${name}: the bundled binary is unchanged`, JSON.stringify(fingerprint(bundledFile(p.profile))) === JSON.stringify(bundledBefore));
      check(`${name}: no install record was written`, !fs.existsSync(recordFile(p.profile)));
    } finally {
      await stopDaemons(name, p.runtime);
      await p.end();
    }
  }

  const machineAfter = machineFacts();
  check(`bundled: the oxabl files of the machine are unchanged`, JSON.stringify(machineAfter) === JSON.stringify(machineBefore), `${machineBefore.join(" | ")} -> ${machineAfter.join(" | ")}`);
}

// A managed CLI that is newer than the bundled binary runs, and the language server is that file.
async function managedNewer(ctx, version) {
  const newer = newerThan(version);
  const p = await prepare(ctx, "managed-newer", {
    setup: (profile) => {
      const managed = writeFakeOxabl(path.join(profile.root, "managed"), newer);
      writeInstallRecord(profile, managed);
      return { managed };
    },
  });
  p.hasRecord = true;
  const name = p.name;
  const bundledBefore = fingerprint(bundledFile(p.profile));
  const managedBefore = fingerprint(p.managed);
  try {
    await window(p, async (page, watcher) => {
      await waitFor("the fake language server to start", () => p.log().some((l) => l.args?.[0] === "lsp"), { timeout: 60_000, interval: 200 }).catch(() => {});
      await new Promise((r) => setTimeout(r, 3_000));
      await screenshot(page, name);
      check(`${name}: no install prompt and no notice show`, watcher.seen.size === 0, [...watcher.seen].join(" | "));
    });
    const pick = chosen(p.profile);
    check(`${name}: the log says "managed install", the managed file and its version ${newer}`, !!pick && sameFile(pick.command, p.managed) && pick.reason === "managed install" && pick.version === newer, JSON.stringify(pick));
    const lsp = p.log().filter((l) => l.args?.[0] === "lsp");
    check(`${name}: the language server is the managed file`, lsp.length >= 1 && lsp.every((l) => sameFile(l.script, p.managed)), JSON.stringify(lsp.map((l) => l.script)));
    check(`${name}: the output channel logs no notice`, noticeLines(p.profile).length === 0, noticeLines(p.profile).join(" | "));
    expectNothingWritten(name, p, { bundledBefore, others: { [p.managed]: managedBefore } });
  } finally {
    await p.end();
  }
}

// A managed CLI that is older than the bundled binary does not run; the notice shows once for the extensions folder.
async function managedOlder(ctx, version) {
  const p = await prepare(ctx, "managed-older", {
    real: true,
    mode: "notify",
    setup: (profile) => {
      const managed = writeFakeOxabl(path.join(profile.root, "managed"), OLDER);
      writeInstallRecord(profile, managed);
      return { managed };
    },
  });
  p.hasRecord = true;
  const name = p.name;
  const bundledBefore = fingerprint(bundledFile(p.profile));
  const managedBefore = fingerprint(p.managed);
  const text = `oxabl ${OLDER} at ${fs.realpathSync(p.managed)} ${OLDER_NOTICE} ${version} that the extension carries.`;
  try {
    await window(p, async (page, watcher) => {
      await waitForText(page, text);
      check(`${name}: the notice names the old version, its path and the bundled version`, true);
      await expectOutline(page, name);
      await screenshot(page, name);
      check(`${name}: no other notice shows`, [...watcher.seen].every((n) => n === OLDER_NOTICE), [...watcher.seen].join(" | "));
    });
    const pick = chosen(p.profile);
    check(`${name}: the editor runs the bundled binary`, !!pick && sameFile(pick.command, bundledFile(p.profile)) && pick.reason === "bundled", JSON.stringify(pick));
    check(`${name}: the managed binary did not run the language server`, !p.log().some((l) => l.args?.[0] === "lsp"));
    check(`${name}: the output channel logs one older-managed notice`, noticeLines(p.profile).length === 1 && noticeLines(p.profile)[0].includes("older-managed"), noticeLines(p.profile).join(" | "));

    // A second launch of the same profile: the notice was shown for this extensions folder.
    const before = logSessions(p.profile);
    const seenAgain = await window(p, async (page) => {
      await waitForLog(p.profile, "oxabl binary:", before);
      await new Promise((r) => setTimeout(r, 6_000));
    });
    check(`${name}: a second launch of the same profile does not show the notice again`, !seenAgain.has(OLDER_NOTICE) && noticeLines(p.profile).length === 0, `${[...seenAgain].join(" | ")} ${noticeLines(p.profile).join(" | ")}`);
    check(`${name}: the second launch runs the bundled binary too`, chosen(p.profile)?.reason === "bundled", JSON.stringify(chosen(p.profile)));
    expectNothingWritten(name, p, { bundledBefore, others: { [p.managed]: managedBefore } });
  } finally {
    await stopDaemons(name, p.runtime);
    await p.end();
  }
}

// An unmanaged binary on PATH with another version: the bundled binary runs, one notice shows,
// and its button opens the Settings editor and writes nothing.
async function unmanagedOther(ctx, version) {
  const other = newerThan(version);
  const p = await prepare(ctx, "unmanaged-other", {
    real: true,
    setup: (profile) => {
      const unmanaged = writeFakeOxabl(path.join(profile.root, "pathbin"), other);
      return { unmanaged, env: { PATH: `${path.dirname(unmanaged)}${path.delimiter}${pathWithoutOxabl()}` } };
    },
  });
  const name = p.name;
  const bundledBefore = fingerprint(bundledFile(p.profile));
  const unmanagedBefore = fingerprint(p.unmanaged);
  const settingsBefore = p.settingsText();
  try {
    await window(p, async (page) => {
      await waitForText(page, UNMANAGED_NOTICE);
      check(`${name}: the notice "${UNMANAGED_NOTICE} ${version}" shows`, true);
      await screenshot(page, `${name}-notice`);
      await clickButton(page, `Use ${p.unmanaged} in the Editor`);
      await waitFor("the Settings editor", () => page.locator(".settings-editor").first().isVisible(), { timeout: 20_000, interval: 300 });
      const search = await waitSearch(page);
      check(`${name}: the button opens the Settings editor at oxabl.server.path`, search.includes("oxabl.server.path"), `search box: ${JSON.stringify(search)}`);
      await screenshot(page, `${name}-settings`);
      check(`${name}: the setting was not written (the oxabl keys of settings.json are as before)`, p.settingsText() === settingsBefore);
    });
    const pick = chosen(p.profile);
    check(`${name}: the editor runs the bundled binary, not the one on PATH`, !!pick && sameFile(pick.command, bundledFile(p.profile)) && pick.reason === "bundled", JSON.stringify(pick));
    check(`${name}: the output channel logs one unmanaged notice`, noticeLines(p.profile).length === 1 && noticeLines(p.profile)[0].includes("unmanaged"), noticeLines(p.profile).join(" | "));
    check(`${name}: the binary on PATH did not run the language server`, !p.log().some((l) => l.args?.[0] === "lsp"));
    check(`${name}: the oxabl keys of settings.json are unchanged after the window closed`, p.settingsText() === settingsBefore);
    expectNothingWritten(name, p, { bundledBefore, others: { [p.unmanaged]: unmanagedBefore } });
  } finally {
    await stopDaemons(name, p.runtime);
    await p.end();
  }
}

/** What the search box of the Settings editor holds. */
async function waitSearch(page) {
  let text = "";
  await waitFor(
    "the search box of the Settings editor to hold the query",
    async () => ((text = await page.evaluate(() => document.querySelector(".settings-editor .suggest-input-container")?.textContent ?? "")), text.includes("oxabl")),
    { timeout: 15_000, interval: 300 },
  ).catch(() => {});
  return text;
}

// `oxabl.server.path` runs its file whatever else the machine holds, and shows no notice
// (the unmanaged binary on PATH would give one if the bundled binary ran).
async function settingWins(ctx, version) {
  const setTo = newerThan(newerThan(version));
  const p = await prepare(ctx, "setting", {
    setup: (profile) => {
      const configured = writeFakeOxabl(path.join(profile.root, "configured"), setTo);
      const unmanaged = writeFakeOxabl(path.join(profile.root, "pathbin"), newerThan(version));
      return {
        configured,
        unmanaged,
        settings: { "oxabl.server.path": configured },
        env: { PATH: `${path.dirname(unmanaged)}${path.delimiter}${pathWithoutOxabl()}` },
      };
    },
  });
  const name = p.name;
  const bundledBefore = fingerprint(bundledFile(p.profile));
  const unmanagedBefore = fingerprint(p.unmanaged);
  try {
    await window(p, async (page, watcher) => {
      await waitFor("the fake language server to start", () => p.log().some((l) => l.args?.[0] === "lsp"), { timeout: 60_000, interval: 200 }).catch(() => {});
      await new Promise((r) => setTimeout(r, 3_000));
      check(`${name}: no notice shows`, watcher.seen.size === 0, [...watcher.seen].join(" | "));
    });
    const pick = chosen(p.profile);
    check(`${name}: the log says "setting" and names the configured file`, !!pick && sameFile(pick.command, p.configured) && pick.reason === "setting", JSON.stringify(pick));
    const lsp = p.log().filter((l) => l.args?.[0] === "lsp");
    check(`${name}: the language server is the configured file`, lsp.length >= 1 && lsp.every((l) => sameFile(l.script, p.configured)), JSON.stringify(lsp.map((l) => l.script)));
    check(`${name}: the output channel logs no notice`, noticeLines(p.profile).length === 0, noticeLines(p.profile).join(" | "));
    expectNothingWritten(name, p, { bundledBefore, others: { [p.unmanaged]: unmanagedBefore } });
  } finally {
    await p.end();
  }
}
