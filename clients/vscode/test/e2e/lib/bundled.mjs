import crypto from "node:crypto";
import fs from "node:fs";
import os from "node:os";
import path from "node:path";
import { sleep } from "./report.mjs";
import { serverBinaryName } from "./vsix.mjs";

// Helpers for the scenarios of a platform VSIX that carries the oxabl binary. The
// extension reads the install record and the install path from the environment that
// `launch` sets inside the profile (`XDG_DATA_HOME`, `OXABL_INSTALL_DIR`), so nothing
// here touches the person's own oxabl.

/** True where a fake `oxabl` (a Node script with a shebang) can run: not on Windows, which runs only `.exe` files. */
export const fakesRun = process.platform !== "win32";

/** A version above `version`: the next major. */
export const newerThan = (version) => `${Number(version.split(".")[0]) + 1}.0.0`;

/** A version that is older than any release. */
export const OLDER = "0.0.1";

/** The folder of the installed extension in the profile's extensions folder. */
export function extensionFolder(profile) {
  const name = fs.readdirSync(profile.extensions).find((n) => n.startsWith("oxabl-project.oxabl-"));
  if (!name) throw new Error(`no oxabl extension in ${profile.extensions}: ${fs.readdirSync(profile.extensions).join(", ")}`);
  return path.join(profile.extensions, name);
}

/** The binary that the installed platform VSIX carries. */
export const bundledFile = (profile) => path.join(extensionFolder(profile), "server", serverBinaryName());

/** The install record that makes `binary` the managed one, in the profile's data directory. */
export function writeInstallRecord(profile, binary, version = "1.0.0") {
  const dir = path.join(profile.root, "data", "oxabl");
  fs.mkdirSync(dir, { recursive: true });
  fs.writeFileSync(path.join(dir, "install.json"), JSON.stringify({ format: 1, installer: "install.sh", path: fs.realpathSync(binary), version }));
}

export const recordFile = (profile) => path.join(profile.root, "data", "oxabl", "install.json");

/** What a check of "this file did not change" compares: size, modification time and content. */
export function fingerprint(file) {
  const stat = fs.statSync(file);
  return { size: stat.size, mtimeMs: stat.mtimeMs, sha256: crypto.createHash("sha256").update(fs.readFileSync(file)).digest("hex") };
}

/** Copies `binary` to `dir/<name of the server binary>` and returns the copy. */
export function copyBinary(binary, dir) {
  fs.mkdirSync(dir, { recursive: true });
  const file = path.join(dir, serverBinaryName());
  fs.copyFileSync(binary, file);
  fs.chmodSync(file, 0o755);
  return file;
}

/**
 * Where the machine's own oxabl lives. A run must leave these as they were: it
 * reads the facts before and after and compares them.
 */
export function machineFacts() {
  const home = os.homedir();
  const files = [
    path.join(home, ".local", "bin", serverBinaryName()),
    path.join(home, ".local", "share", "oxabl", "install.json"),
    path.join(process.env.XDG_DATA_HOME ?? path.join(home, ".local", "share"), "oxabl", "install.json"),
  ];
  return files.map((f) => {
    try {
      const stat = fs.statSync(f);
      return `${f}: ${stat.size} bytes, ${stat.mtimeMs}`;
    } catch {
      return `${f}: absent`;
    }
  });
}

/**
 * Samples the text of the window until `stop()` and keeps which of `needles` showed at any
 * time. A notice can disappear before a later check, so a check of "it never showed" must watch
 * from the start of the window.
 */
export function watchWindow(page, needles, interval = 150) {
  const seen = new Set();
  let running = true;
  const loop = (async () => {
    while (running) {
      const body = await page.evaluate(() => document.body.textContent).catch(() => "");
      for (const n of needles) if (body.includes(n)) seen.add(n);
      await sleep(interval);
    }
  })();
  return {
    seen,
    stop: async () => {
      running = false;
      await loop;
      return seen;
    },
  };
}
