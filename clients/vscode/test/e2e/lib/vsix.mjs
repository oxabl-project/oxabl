import cp from "node:child_process";
import crypto from "node:crypto";
import fs from "node:fs";
import path from "node:path";
import { EXT_DIR, WORK_DIR } from "./paths.mjs";
import { readEntry } from "../../../scripts/zip-entries.mjs";

export function manifestVersion(vsix) {
  return JSON.parse(readEntry(fs.readFileSync(vsix), "extension/package.json").toString("utf8")).version;
}

/**
 * The VSIX under test: OXABL_E2E_VSIX when set, otherwise the package the
 * release pipeline builds (scripts/package-vsix.sh) from the current tree.
 */
export function packagedVsix() {
  if (process.env.OXABL_E2E_VSIX) return path.resolve(process.env.OXABL_E2E_VSIX);
  const out = path.join(WORK_DIR, "vsix");
  fs.rmSync(out, { recursive: true, force: true });
  cp.execFileSync("bash", [path.join(EXT_DIR, "scripts/package-vsix.sh"), out], {
    cwd: EXT_DIR,
    stdio: ["ignore", "inherit", "inherit"],
  });
  // The script writes one universal VSIX; a platform-specific one would carry a binary this run did not ask for.
  const vsix = fs.readdirSync(out).find((f) => f.endsWith(".vsix"));
  return path.join(out, vsix);
}

/** The same tree packaged as `version`, without touching package.json or git. */
export function newerVsix(version) {
  if (process.env.OXABL_E2E_NEWER_VSIX) return path.resolve(process.env.OXABL_E2E_NEWER_VSIX);
  const file = path.join(WORK_DIR, "vsix-newer", `oxabl-vscode-${version}.vsix`);
  fs.mkdirSync(path.dirname(file), { recursive: true });
  cp.execFileSync(
    process.platform === "win32" ? "pnpm.cmd" : "pnpm",
    ["exec", "vsce", "package", version, "--no-update-package-json", "--no-git-tag-version", "--no-dependencies", "--out", file],
    { cwd: EXT_DIR, stdio: ["ignore", "ignore", "inherit"], shell: process.platform === "win32" },
  );
  return file;
}

export const sha256 = (file) => crypto.createHash("sha256").update(fs.readFileSync(file)).digest("hex");
