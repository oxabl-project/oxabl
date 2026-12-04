// Install of the released `oxabl` binary, the way `install.sh` and
// `oxabl self-update` do it: download into the target directory, verify the
// SHA-256, run `--version`, then rename over the target in one step. Any
// failure removes the staged file and leaves the old binary. The Linux asset is
// the binary itself; the Windows asset is a zip that holds `oxabl.exe`.
//
// Like `server.ts`, this module is free of any `vscode` import.

import * as crypto from "node:crypto";
import * as fs from "node:fs";
import * as os from "node:os";
import * as path from "node:path";

import { parseVersionOutput, runCli } from "./cli";
import {
  REPO_PATH,
  UpdateError,
  compareVersions,
  getJson,
  listTags,
  parseVersion,
  request,
  type UpdateEnv,
  type Version,
} from "./net";
import { executableName } from "./server";
import { readZipEntry } from "./zip";

const TAG_PREFIX = "oxabl-v";
export const BINARY_ASSET = "oxabl-x86_64-unknown-linux-musl";
export const WINDOWS_ASSET = "oxabl-x86_64-pc-windows-msvc.zip";
const MAX_CHECKSUM_BYTES = 4096;
const MAX_BINARY_BYTES = 300 * 1024 * 1024;
const VERSION_TIMEOUT_MS = 15_000;

/** The release asset for `platform`. Only Linux and Windows x86_64 have one: the caller checked the host. */
export function binaryAsset(platform: NodeJS.Platform = process.platform): string {
  if (platform === "linux") {
    return BINARY_ASSET;
  }
  if (platform === "win32") {
    return WINDOWS_ASSET;
  }
  throw new UpdateError(`no oxabl release is built for ${platform}`);
}

/** The highest `<prefix>X.Y.Z` release version among Git refs, if any. */
export function newestVersion(refs: unknown, prefix = TAG_PREFIX): string | undefined {
  if (!Array.isArray(refs)) {
    throw new UpdateError("unexpected tag list from the release API");
  }
  let best: Version | undefined;
  for (const entry of refs) {
    const ref = (entry as { ref?: unknown } | null)?.ref;
    if (typeof ref !== "string" || !ref.startsWith(`refs/tags/${prefix}`)) {
      continue;
    }
    const v = parseVersion(ref.slice(`refs/tags/${prefix}`.length));
    if (v && (!best || compareVersions(v, best) > 0)) {
      best = v;
    }
  }
  return best?.join(".");
}

/** Parse `sha256sum` output: a 64-hex digest, then optionally the file name, which must be `asset`. */
export function parseChecksum(text: string, asset: string): string {
  const m = /^([0-9a-f]{64})(?:\s+\*?(\S.*?))?$/i.exec(text.trim());
  if (!m) {
    throw new UpdateError("malformed checksum file");
  }
  if (m[2] !== undefined && m[2] !== asset) {
    throw new UpdateError("checksum file is for a different file");
  }
  return m[1].toLowerCase();
}

/** The newest release of the CLI, with both assets present. */
export interface CliRelease {
  version: string;
  /** The name of the binary asset; its checksum asset has `.sha256` after it. */
  asset: string;
  binaryUrl: string;
  sha256Url: string;
}

/**
 * The newest `oxabl-vX.Y.Z` release. A missing tag, a draft, a pre-release or
 * a missing asset throws: that is "not established", never "up to date".
 */
export async function findCliRelease(
  env: UpdateEnv,
  log: (message: string) => void,
  platform: NodeJS.Platform = process.platform,
): Promise<CliRelease> {
  const asset = binaryAsset(platform);
  const newest = newestVersion(await listTags(TAG_PREFIX, env));
  if (!newest) {
    throw new UpdateError("no oxabl releases found");
  }
  const tag = `${TAG_PREFIX}${newest}`;
  const { json } = await getJson(`${env.apiBase}${REPO_PATH}/releases/tags/${tag}`, env);
  const r = json as { draft?: unknown; prerelease?: unknown; assets?: unknown } | null;
  if (!r || typeof r !== "object" || !Array.isArray(r.assets)) {
    throw new UpdateError("unexpected release JSON");
  }
  if (r.draft !== false || r.prerelease !== false) {
    throw new UpdateError(`release ${tag} is a draft or a pre-release`);
  }
  const urlOf = (name: string): string | undefined => {
    const asset = (r.assets as { name?: unknown; browser_download_url?: unknown }[]).find(
      (a) => a?.name === name,
    );
    return typeof asset?.browser_download_url === "string" ? asset.browser_download_url : undefined;
  };
  const binaryUrl = urlOf(asset);
  const sha256Url = urlOf(`${asset}.sha256`);
  if (!binaryUrl || !sha256Url) {
    throw new UpdateError(`release ${tag} has no complete assets yet`);
  }
  log(`newest oxabl release is v${newest}`);
  return { version: newest, asset, binaryUrl, sha256Url };
}

/**
 * `${XDG_DATA_HOME:-$HOME/.local/share}/oxabl/install.json`, on Windows too
 * (`HOME`, or `USERPROFILE` where `HOME` is not set): the path that
 * `oxabl self-update`, `install.sh` and `install.ps1` use.
 */
export function installRecordPath(
  env: NodeJS.ProcessEnv = process.env,
  home: string = env.HOME || env.USERPROFILE || os.homedir(),
  platform: NodeJS.Platform = process.platform,
): string {
  const p = platform === "win32" ? path.win32 : path.posix;
  return p.join(env.XDG_DATA_HOME || p.join(home, ".local", "share"), "oxabl", "install.json");
}

interface InstallRecord {
  format: 1;
  installer: string;
  path: string;
  version: string;
}

/** The recorded install path, or `undefined` when the record is absent or malformed. */
export async function readInstallRecord(recordPath: string): Promise<InstallRecord | undefined> {
  try {
    const parsed = JSON.parse(await fs.promises.readFile(recordPath, "utf8")) as Partial<InstallRecord> | null;
    if (parsed?.format === 1 && typeof parsed.path === "string" && path.isAbsolute(parsed.path)) {
      return parsed as InstallRecord;
    }
  } catch {
    // Absent or unreadable: nothing is managed.
  }
  return undefined;
}

/** A binary is managed when the record's path is the binary, both canonicalised. */
export async function isManaged(binary: string, recordPath: string): Promise<boolean> {
  const record = await readInstallRecord(recordPath);
  if (!record) {
    return false;
  }
  try {
    const [a, b] = await Promise.all([fs.promises.realpath(record.path), fs.promises.realpath(binary)]);
    return a === b;
  } catch {
    return false;
  }
}

/** The binary that the record names, when the record is valid and the file exists. Nothing is written. */
export async function managedBinaryPath(recordPath: string): Promise<string | undefined> {
  const record = await readInstallRecord(recordPath);
  if (!record) {
    return undefined;
  }
  try {
    await fs.promises.realpath(record.path);
    return record.path;
  } catch {
    return undefined;
  }
}

export interface InstallTarget {
  /** The binary to write, e.g. `~/.local/bin/oxabl`. */
  path: string;
  /** The install record to write. */
  recordPath: string;
}

/** The checked bytes of the binary: the asset itself on Linux, `oxabl.exe` out of the zip on Windows. */
export function binaryFromAsset(asset: string, body: Buffer, platform: NodeJS.Platform): Buffer {
  if (platform !== "win32") {
    return body;
  }
  try {
    return readZipEntry(body, executableName("win32"), MAX_BINARY_BYTES);
  } catch (err) {
    throw new UpdateError(`${asset}: ${err instanceof Error ? err.message : err}`);
  }
}

const STALE_ASIDE = /^\.oxabl-old-[0-9a-f]+\.exe$/;

/**
 * Put `staged` at `target` in one step. On Windows a running `oxabl.exe` cannot
 * be overwritten or deleted but it can be renamed, so the old file moves aside
 * (`.oxabl-old-*.exe`, as `install.ps1` does) and a later run removes it; a
 * failure puts it back.
 */
export async function replaceBinary(staged: string, target: string, platform: NodeJS.Platform): Promise<void> {
  if (platform !== "win32") {
    await fs.promises.rename(staged, target);
    return;
  }
  const dir = path.dirname(target);
  for (const name of await fs.promises.readdir(dir)) {
    if (STALE_ASIDE.test(name)) {
      await fs.promises.rm(path.join(dir, name), { force: true }).catch(() => undefined);
    }
  }
  let aside: string | undefined;
  if (fs.existsSync(target)) {
    aside = path.join(dir, `.oxabl-old-${crypto.randomBytes(6).toString("hex")}.exe`);
    await fs.promises.rename(target, aside);
  }
  try {
    await fs.promises.rename(staged, target);
  } catch (err) {
    if (aside) {
      await fs.promises.rename(aside, target);
    }
    throw new UpdateError(`cannot replace ${target}: ${err instanceof Error ? err.message : err}`);
  }
  if (aside) {
    await fs.promises.rm(aside, { force: true }).catch(() => undefined);
  }
}

/** Download, verify and install `release`; write the record. Throws an `UpdateError` and installs nothing on a failure. */
export async function installCli(
  release: CliRelease,
  env: UpdateEnv,
  target: InstallTarget,
  platform: NodeJS.Platform = process.platform,
): Promise<void> {
  const sumFile = await request(release.sha256Url, env, undefined, MAX_CHECKSUM_BYTES);
  const expected = parseChecksum(sumFile.body.toString("utf8"), release.asset);
  const downloaded = await request(release.binaryUrl, env, undefined, MAX_BINARY_BYTES);
  if (crypto.createHash("sha256").update(downloaded.body).digest("hex") !== expected) {
    throw new UpdateError("checksum mismatch");
  }
  const binary = binaryFromAsset(release.asset, downloaded.body, platform);

  const dir = path.dirname(target.path);
  await fs.promises.mkdir(dir, { recursive: true });
  const canonical = path.join(await fs.promises.realpath(dir), path.basename(target.path));
  // Windows runs a file by its extension, so the staged file keeps `.exe`.
  const staged = path.join(dir, `.oxabl-install-${crypto.randomBytes(6).toString("hex")}${platform === "win32" ? ".exe" : ""}`);
  try {
    await fs.promises.writeFile(staged, binary, { mode: 0o755, flag: "wx" });
    if (platform !== "win32") {
      await fs.promises.chmod(staged, 0o755);
    }
    const out = await runCli(staged, ["--version"], VERSION_TIMEOUT_MS).catch((err: Error) => {
      throw new UpdateError(`the downloaded binary does not run: ${err.message}`);
    });
    if (parseVersionOutput(out.stdout) !== release.version) {
      throw new UpdateError(`the downloaded binary says "${out.stdout.trim()}", not oxabl ${release.version}`);
    }
    await replaceBinary(staged, target.path, platform);
  } catch (err) {
    await fs.promises.rm(staged, { force: true });
    throw err;
  }

  const record: InstallRecord = { format: 1, installer: "vscode", path: canonical, version: release.version };
  const tmp = `${target.recordPath}.tmp-${crypto.randomBytes(6).toString("hex")}`;
  try {
    await fs.promises.mkdir(path.dirname(target.recordPath), { recursive: true });
    await fs.promises.writeFile(tmp, `${JSON.stringify(record)}\n`);
    await fs.promises.rename(tmp, target.recordPath);
  } catch (err) {
    await fs.promises.rm(tmp, { force: true });
    throw new UpdateError(
      `installed ${target.path}, but could not write the install record: ${err instanceof Error ? err.message : err}`,
    );
  }
}
