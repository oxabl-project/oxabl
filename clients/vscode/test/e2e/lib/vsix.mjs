import cp from "node:child_process";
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

/**
 * The target of the platform VSIX for this host: `win32-x64` on Windows, `alpine-x64` on
 * Alpine, `linux-x64` on any other Linux.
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
