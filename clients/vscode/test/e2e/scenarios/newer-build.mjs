import fs from "node:fs";
import path from "node:path";
import { neverShows, screenshot, toasts, waitForLanguage } from "../lib/editor.mjs";
import { startFakeGitHub } from "../lib/fake-github.mjs";
import { check, sleep, waitFor } from "../lib/report.mjs";
import { installVsix, launch, makeProfile, outputLog } from "../lib/vscode.mjs";

// A real `oxabl` (OXABL_E2E_OXABL): a newer build takes over the daemon of a window whose server
// runs. The window says once to reload, shows no error of the connection, and starts no daemon.
// The newer build is the runner: it writes the marker a newer client writes and stops the daemon
// (docs/design/daemon-takeover.md).

const FILES = {
  "oxabl.toml": '[workspace]\nname = "newer-build"\n[workspace.sources]\ninclude_paths = ["."]\n',
  "main.p": "RUN util/recalc.p.\n",
  "util/recalc.p": "/* recalculates */\nMESSAGE \"recalc\".\n",
};

const OTHER_MESSAGES = [
  "failed to start the language server",
  "couldn't create connection",
  "Server initialization failed",
  "Restarting server failed",
  "Connection to server got closed",
  "crashed",
  "connection to server is erroring",
  "failed.",
];

const alive = (pid) => {
  try {
    process.kill(pid, 0);
    return true;
  } catch {
    return false;
  }
};

const registrations = (runtimeDir) => {
  const dir = path.join(runtimeDir, "oxabl", "daemon");
  if (!fs.existsSync(dir)) return [];
  return fs
    .readdirSync(dir)
    .filter((name) => name.endsWith(".json"))
    .map((name) => {
      const file = path.join(dir, name);
      return { file, ...JSON.parse(fs.readFileSync(file, "utf8")) };
    });
};

const count = (text, part) => text.split(part).length - 1;

export async function newerBuild(ctx) {
  const name = "newer-build";
  const oxabl = process.env.OXABL_E2E_OXABL;
  if (!oxabl) throw new Error("OXABL_E2E_OXABL must name the oxabl binary");
  if (!process.env.OXABL_E2E_RUNTIME) throw new Error("OXABL_E2E_RUNTIME must name a short directory");
  const runtimeDir = path.join(path.resolve(process.env.OXABL_E2E_RUNTIME), "nb");
  fs.rmSync(runtimeDir, { recursive: true, force: true });
  fs.mkdirSync(runtimeDir, { recursive: true, mode: 0o700 });
  const profile = makeProfile(name, {
    settings: {
      "oxabl.updates": "off",
      "oxabl.server.path": path.resolve(oxabl),
      "oxabl.build.enable": false,
    },
  });
  for (const [file, text] of Object.entries(FILES)) {
    fs.mkdirSync(path.dirname(path.join(profile.workspace, file)), { recursive: true });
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
    // The link is the server's answer: its session is up.
    await page.locator(".monaco-editor .detected-link").first().waitFor({ timeout: 60_000 });

    const [daemon] = registrations(runtimeDir);
    check(`${name}: the daemon registered itself`, daemon !== undefined, `nothing under ${runtimeDir}`);
    fs.writeFileSync(
      daemon.file.replace(/\.json$/, ".marker"),
      JSON.stringify({
        daemon_version: "999.0.0",
        contract_version: daemon.contract_version,
        build: "a-newer-build",
        build_modified_ms: 0,
        pid: process.pid,
        written_ms: Date.now(),
      }),
    );
    // The person types while the server ends: the messages that it does not get must not hide the
    // reason (`src/serverExit.ts`).
    await page.locator(".monaco-editor .view-lines").first().click();
    const typed = page.keyboard.type("x".repeat(150), { delay: 5 });
    await sleep(200);
    process.kill(daemon.pid, "SIGTERM");
    await typed;

    const told = await waitFor(
      "the reload message",
      async () => (await toasts(page)).some((text) => text.includes("reload the window")),
      { timeout: 30_000, interval: 200 },
    )
      .then(() => true)
      .catch(() => false);
    check(`${name}: the window says to reload`, told, `toasts: ${(await toasts(page)).join(" | ")}`);
    await screenshot(page, name);
    const button = page.locator(".notification-toast .monaco-button", { hasText: "Reload Window" });
    check(`${name}: the message has a Reload Window button`, (await button.count()) === 1, `${await button.count()} buttons`);

    const other = await neverShows(page, OTHER_MESSAGES, 8_000);
    check(`${name}: no error of the connection shows`, other === null, `shown: ${other}`);
    const shown = (await toasts(page)).filter((text) => text.includes("oxabl"));
    check(`${name}: one message shows`, shown.length === 1, `toasts: ${shown.join(" | ")}`);
    const log = outputLog(profile);
    const failed = count(log, "couldn't create connection to server.");
    check(`${name}: the server is refused once and not started again`, failed === 1, `${failed} refused starts:\n${log}`);
    const started = registrations(runtimeDir).filter((registration) => alive(registration.pid));
    check(`${name}: the older build starts no daemon`, started.length === 0, `running: ${started.map((r) => r.pid)}`);
  } finally {
    await vs.close();
    await sleep(1500);
    for (const registration of registrations(runtimeDir).filter((r) => alive(r.pid))) {
      process.kill(registration.pid, "SIGTERM");
    }
    await server.close();
  }
}
