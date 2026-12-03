import cp from "node:child_process";
import crypto from "node:crypto";
import fs from "node:fs";
import path from "node:path";
import { EXT_DIR, WORK_DIR } from "./paths.mjs";
import { readEntry } from "../../../scripts/zip-entries.mjs";

/**
 * Runs pnpm in `cwd`. On Windows pnpm is `pnpm.cmd`, which Node starts only through a shell, and a
 * shell reads the arguments again: an argument with a space or a quote is quoted for it.
 */
function runPnpm(args, cwd) {
  const windows = process.platform === "win32";
  const quoted = windows ? args.map((a) => (/[\s"&|<>^%]/.test(a) ? `"${a.replaceAll('"', '\\"')}"` : a)) : args;
  cp.execFileSync(windows ? "pnpm.cmd" : "pnpm", quoted, { cwd, stdio: ["ignore", "ignore", "inherit"], shell: windows });
}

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
  runPnpm(["exec", "vsce", "package", version, "--no-update-package-json", "--no-git-tag-version", "--no-dependencies", "--out", file], EXT_DIR);
  return file;
}

export const sha256 = (file) => crypto.createHash("sha256").update(fs.readFileSync(file)).digest("hex");

/**
 * The target of the platform VSIX this host takes (`vsixTarget` in `src/host.ts`):
 * `win32-x64` on Windows, `alpine-x64` on Alpine, `linux-x64` on any other Linux.
 */
export function hostTarget() {
  if (process.platform === "win32") return "win32-x64";
  const alpine = fs.existsSync("/etc/os-release") && /^ID=(?:"alpine"|'alpine'|alpine)\s*$/m.test(fs.readFileSync("/etc/os-release", "utf8"));
  return alpine ? "alpine-x64" : "linux-x64";
}

/** The name of the binary file in a platform VSIX: `server/oxabl`, `server/oxabl.exe` on Windows. */
export const serverBinaryName = () => (process.platform === "win32" ? "oxabl.exe" : "oxabl");

/** `X.Y.Z` of `oxabl --version` for `binary`. */
export function binaryVersion(binary) {
  const out = cp.execFileSync(binary, ["--version"], { encoding: "utf8" });
  const match = /^oxabl (\d+\.\d+\.\d+)\s*$/m.exec(out);
  if (!match) throw new Error(`${binary} --version printed ${JSON.stringify(out)}`);
  return match[1];
}

/**
 * The platform VSIX of the tree that the release pipeline builds
 * (`scripts/package-vsix.sh --target`) around `binary`, at the version of package.json.
 * The script stages the binary in `clients/vscode/server` and removes it on exit.
 * On Linux it also runs `--version` of the staged binary and stops when it differs
 * from the binary's own answer (the Windows binary cannot run on the host that packages it).
 * OXABL_E2E_PLATFORM_VSIX names one that the parent of parallel workers built: the script
 * stages the binary in one folder of the tree, so two workers must not run it at once.
 */
export function platformVsix(binary, target = hostTarget()) {
  if (process.env.OXABL_E2E_PLATFORM_VSIX) return path.resolve(process.env.OXABL_E2E_PLATFORM_VSIX);
  const out = path.join(WORK_DIR, "vsix-platform", target);
  fs.rmSync(out, { recursive: true, force: true });
  // Git Bash on Windows takes `dirname` of a path with `/`, not `\`.
  const args = [path.join(EXT_DIR, "scripts/package-vsix.sh"), out, "--target", target, "--binary", path.resolve(binary).replaceAll("\\", "/")];
  if (target !== "win32-x64") args.push("--expect-version", binaryVersion(binary));
  cp.execFileSync("bash", args, { cwd: EXT_DIR, stdio: ["ignore", "inherit", "inherit"] });
  return path.join(out, fs.readdirSync(out).find((f) => f.endsWith(".vsix")));
}

/**
 * The same tree packaged as `version` for `target`, around a placeholder binary. The
 * placeholder is never run: a scenario installs this VSIX and does not reload the window.
 * The tree is copied, because `package-vsix.sh` has no version option and the real
 * `clients/vscode/server` must stay empty. `node_modules` is linked, not copied.
 */
export function newerPlatformVsix(version, target = hostTarget()) {
  if (process.env.OXABL_E2E_NEWER_PLATFORM_VSIX) return path.resolve(process.env.OXABL_E2E_NEWER_PLATFORM_VSIX);
  const tree = path.join(WORK_DIR, "vsix-newer-platform", `tree-${target}`);
  fs.rmSync(tree, { recursive: true, force: true });
  const skipped = new Set(["node_modules", ".vscode-test", "test", "src", "scripts", "server", "dist"]);
  // Entry by entry: this folder holds the work directory that `tree` is in.
  fs.mkdirSync(tree, { recursive: true });
  for (const entry of fs.readdirSync(EXT_DIR).filter((n) => !skipped.has(n))) {
    fs.cpSync(path.join(EXT_DIR, entry), path.join(tree, entry), { recursive: true });
  }
  fs.symlinkSync(path.join(EXT_DIR, "node_modules"), path.join(tree, "node_modules"), "junction");
  fs.mkdirSync(path.join(tree, "server"));
  fs.writeFileSync(path.join(tree, "server", serverBinaryName()), "placeholder for the oxabl binary\n", { mode: 0o755 });
  fs.writeFileSync(path.join(tree, "server", "target"), `${target}\n`);
  const file = path.join(WORK_DIR, "vsix-newer-platform", `oxabl-vscode-${version}-${target}.vsix`);
  runPnpm(["exec", "vsce", "package", version, "--no-update-package-json", "--no-git-tag-version", "--no-dependencies", "--target", target, "--out", file], tree);
  return file;
}
