import * as crypto from "node:crypto";
import * as fs from "node:fs";
import * as http from "node:http";
import * as os from "node:os";
import * as path from "node:path";
import * as zlib from "node:zlib";
import { afterEach, beforeEach, describe, expect, it } from "vitest";

import {
  BINARY_ASSET,
  WINDOWS_ASSET,
  binaryAsset,
  binaryFromAsset,
  findCliRelease,
  installCli,
  installRecordPath,
  managedBinaryPath,
  newestVersion,
  parseChecksum,
  replaceBinary,
  type CliRelease,
} from "./install";
import { UpdateError, type UpdateEnv } from "./net";
import { exe, standInBytes } from "./standIn";
import { crc32 } from "./zip";

const VERSION = "9.8.7";
/** A program that answers `--version` as the release binary of `version` does. */
const programOf = (version: string) => standInBytes(`process.stdout.write("oxabl ${version}\\n");`);
const PROGRAM = programOf(VERSION);

/** A one-entry deflated zip, as the Windows release asset is. */
function zipOf(name: string, body: Buffer): Buffer {
  const packed = zlib.deflateRawSync(body);
  const n = Buffer.from(name);
  const local = Buffer.alloc(30);
  local.writeUInt32LE(0x04034b50, 0);
  local.writeUInt16LE(8, 8);
  local.writeUInt32LE(crc32(body), 14);
  local.writeUInt32LE(packed.length, 18);
  local.writeUInt32LE(body.length, 22);
  local.writeUInt16LE(n.length, 26);
  const entry = Buffer.alloc(46);
  entry.writeUInt32LE(0x02014b50, 0);
  entry.writeUInt16LE(8, 10);
  entry.writeUInt32LE(crc32(body), 16);
  entry.writeUInt32LE(packed.length, 20);
  entry.writeUInt32LE(body.length, 24);
  entry.writeUInt16LE(n.length, 28);
  const end = Buffer.alloc(22);
  end.writeUInt32LE(0x06054b50, 0);
  end.writeUInt16LE(1, 8);
  end.writeUInt16LE(1, 10);
  end.writeUInt32LE(entry.length + n.length, 12);
  end.writeUInt32LE(local.length + n.length + packed.length, 16);
  return Buffer.concat([local, n, packed, entry, n, end]);
}

const sha = (b: Buffer) => crypto.createHash("sha256").update(b).digest("hex");

describe("newestVersion", () => {
  it("takes the highest numeric version and ignores other tags", () => {
    const refs = [
      "oxabl-v0.9.0",
      "oxabl-v0.10.0",
      "oxabl-v1.0.0-rc.1",
      "oxabl-v0.10.0-beta",
      "oxabl-v9.9",
      "oxabl_vscode-v5.0.0",
    ].map((t) => ({ ref: `refs/tags/${t}` }));
    expect(newestVersion(refs)).toBe("0.10.0");
  });

  it("rejects a non-array answer", () => {
    expect(() => newestVersion({ message: "x" })).toThrow(UpdateError);
  });
});

describe("parseChecksum", () => {
  const digest = sha(Buffer.from("asset"));

  it("accepts sha256sum output and a bare digest", () => {
    expect(parseChecksum(`${digest.toUpperCase()}  a.bin\n`, "a.bin")).toBe(digest);
    expect(parseChecksum(`${digest} *a.bin`, "a.bin")).toBe(digest);
    expect(parseChecksum(digest, "a.bin")).toBe(digest);
  });

  it("rejects another file name and junk", () => {
    expect(() => parseChecksum(`${digest}  b.bin`, "a.bin")).toThrow("different file");
    expect(() => parseChecksum("deadbeef  a.bin", "a.bin")).toThrow("malformed");
  });
});

describe("binaryAsset", () => {
  it("is the musl binary on Linux and the zip on Windows", () => {
    expect(binaryAsset("linux")).toBe("oxabl-x86_64-unknown-linux-musl");
    expect(binaryAsset("win32")).toBe("oxabl-x86_64-pc-windows-msvc.zip");
  });

  it("throws for a platform with no release", () => {
    expect(() => binaryAsset("darwin")).toThrow(UpdateError);
  });
});

describe("installRecordPath", () => {
  it("is ${XDG_DATA_HOME:-~/.local/share}/oxabl/install.json on Linux", () => {
    expect(installRecordPath({}, "/home/u", "linux")).toBe("/home/u/.local/share/oxabl/install.json");
    expect(installRecordPath({ XDG_DATA_HOME: "/data" }, "/home/u", "linux")).toBe("/data/oxabl/install.json");
  });

  it("is the same rule under the home directory on Windows, as `oxabl self-update` and install.ps1 read it", () => {
    expect(installRecordPath({}, "C:\\Users\\u", "win32")).toBe("C:\\Users\\u\\.local\\share\\oxabl\\install.json");
    expect(installRecordPath({ XDG_DATA_HOME: "D:\\data" }, "C:\\Users\\u", "win32")).toBe("D:\\data\\oxabl\\install.json");
  });

  it("takes HOME, then USERPROFILE, for the home directory", () => {
    expect(installRecordPath({ HOME: "/h", USERPROFILE: "/p" }, undefined, "linux")).toBe("/h/.local/share/oxabl/install.json");
    expect(installRecordPath({ USERPROFILE: "C:\\p" }, undefined, "win32")).toBe("C:\\p\\.local\\share\\oxabl\\install.json");
  });
});

describe("managedBinaryPath", () => {
  let dir: string;
  beforeEach(() => {
    dir = fs.mkdtempSync(path.join(os.tmpdir(), "oxabl-managed-"));
  });
  afterEach(() => {
    fs.rmSync(dir, { recursive: true, force: true });
  });
  const record = (body: unknown) => {
    const file = path.join(dir, "install.json");
    fs.writeFileSync(file, typeof body === "string" ? body : JSON.stringify(body));
    return file;
  };

  it("is the path that the record names, when the file exists", async () => {
    const binary = path.join(dir, "oxabl");
    fs.writeFileSync(binary, "");
    expect(await managedBinaryPath(record({ format: 1, installer: "vscode", path: binary, version: "1.0.0" }))).toBe(binary);
  });

  it("is nothing when the file is gone, the record is absent, malformed or names a relative path", async () => {
    expect(await managedBinaryPath(record({ format: 1, installer: "vscode", path: path.join(dir, "gone"), version: "1.0.0" }))).toBeUndefined();
    expect(await managedBinaryPath(path.join(dir, "absent.json"))).toBeUndefined();
    expect(await managedBinaryPath(record("not json"))).toBeUndefined();
    expect(await managedBinaryPath(record({ format: 1, installer: "vscode", path: "oxabl", version: "1.0.0" }))).toBeUndefined();
  });

  it("writes nothing", async () => {
    const binary = path.join(dir, "oxabl");
    fs.writeFileSync(binary, "x");
    const file = record({ format: 1, installer: "vscode", path: binary, version: "1.0.0" });
    const before = fs.readdirSync(dir).sort();
    await managedBinaryPath(file);
    expect(fs.readdirSync(dir).sort()).toEqual(before);
    expect(fs.readFileSync(binary, "utf8")).toBe("x");
  });
});

describe("binaryFromAsset", () => {
  it("returns the Linux asset as it is", () => {
    const body = Buffer.from("elf");
    expect(binaryFromAsset(BINARY_ASSET, body, "linux")).toBe(body);
  });

  it("takes oxabl.exe out of the Windows zip", () => {
    const exe = Buffer.from("MZ exe");
    expect(binaryFromAsset(WINDOWS_ASSET, zipOf("oxabl.exe", exe), "win32")).toEqual(exe);
  });

  it("refuses a Windows asset that is not a zip or holds another name, naming the asset", () => {
    expect(() => binaryFromAsset(WINDOWS_ASSET, Buffer.from("MZ exe, not a zip"), "win32")).toThrow(
      new RegExp(`${WINDOWS_ASSET}: the download is not a zip archive`),
    );
    expect(() => binaryFromAsset(WINDOWS_ASSET, zipOf("evil.exe", Buffer.from("x")), "win32")).toThrow(/holds no oxabl.exe/);
  });
});

describe("with a release server", () => {
  let tmp: string;
  let server: http.Server;
  let base: string;
  let files: Record<string, Buffer>;
  let env: UpdateEnv;

  beforeEach(async () => {
    tmp = fs.mkdtempSync(path.join(os.tmpdir(), "oxabl-install-"));
    files = {};
    server = http.createServer((req, res) => {
      const url = req.url ?? "";
      if (url.includes("/git/matching-refs/tags/oxabl-v")) {
        res.end(JSON.stringify([{ ref: `refs/tags/oxabl-v${VERSION}` }]));
      } else if (url.includes(`/releases/tags/oxabl-v${VERSION}`)) {
        res.end(
          JSON.stringify({
            draft: false,
            prerelease: false,
            assets: Object.keys(files).map((name) => ({ name, browser_download_url: `${base}/dl/${name}` })),
          }),
        );
      } else if (url.startsWith("/dl/") && files[url.slice(4)]) {
        res.end(files[url.slice(4)]);
      } else {
        res.writeHead(404).end();
      }
    });
    await new Promise<void>((resolve) => server.listen(0, "127.0.0.1", resolve));
    base = `http://127.0.0.1:${(server.address() as { port: number }).port}`;
    env = { apiBase: base, allowHttp: true, installedVersion: "0.1.0", timeoutMs: 2000 };
  });

  afterEach(async () => {
    await new Promise((resolve) => server.close(resolve));
    fs.rmSync(tmp, { recursive: true, force: true });
  });

  function publish(asset: string, body: Buffer, digest = sha(body)) {
    files[asset] = body;
    files[`${asset}.sha256`] = Buffer.from(`${digest}  ${asset}\n`);
  }

  describe("findCliRelease", () => {
    it("picks the asset of the platform", async () => {
      publish(BINARY_ASSET, Buffer.from("elf"));
      publish(WINDOWS_ASSET, Buffer.from("zip"));
      const linux = await findCliRelease(env, () => {}, "linux");
      expect(linux).toMatchObject({ version: VERSION, asset: BINARY_ASSET, binaryUrl: `${base}/dl/${BINARY_ASSET}` });
      const win = await findCliRelease(env, () => {}, "win32");
      expect(win).toMatchObject({ asset: WINDOWS_ASSET, sha256Url: `${base}/dl/${WINDOWS_ASSET}.sha256` });
    });

    it("fails when the release has no complete assets for the platform", async () => {
      publish(BINARY_ASSET, Buffer.from("elf"));
      await expect(findCliRelease(env, () => {}, "win32")).rejects.toThrow("no complete assets");
    });
  });

  // The stand-in program runs on this system whatever its name, so the Windows flow (zip, `.exe` names,
  // the old file moved aside) runs end to end on every system.
  describe("installCli", () => {
    const releaseFor = (asset: string): CliRelease => ({
      version: VERSION,
      asset,
      binaryUrl: `${base}/dl/${asset}`,
      sha256Url: `${base}/dl/${asset}.sha256`,
    });

    it("installs the Linux binary and writes the record", async () => {
      publish(BINARY_ASSET, PROGRAM);
      const target = { path: path.join(tmp, "bin", exe("oxabl")), recordPath: path.join(tmp, "data", "install.json") };
      await installCli(releaseFor(BINARY_ASSET), env, target, "linux");
      expect(fs.readFileSync(target.path).equals(PROGRAM)).toBe(true);
      if (process.platform !== "win32") {
        // Windows has no execute bit: a file runs by its extension.
        expect(fs.statSync(target.path).mode & 0o111).not.toBe(0);
      }
      expect(JSON.parse(fs.readFileSync(target.recordPath, "utf8"))).toMatchObject({ format: 1, version: VERSION });
      expect(fs.readdirSync(path.join(tmp, "bin"))).toEqual([exe("oxabl")]);
    });

    it("installs oxabl.exe from the Windows zip over an old one and leaves no staged or old file", async () => {
      publish(WINDOWS_ASSET, zipOf("oxabl.exe", PROGRAM));
      const dir = path.join(tmp, "bin");
      fs.mkdirSync(dir);
      fs.writeFileSync(path.join(dir, "oxabl.exe"), "old");
      fs.writeFileSync(path.join(dir, ".oxabl-old-abc123.exe"), "left by an earlier run");
      const target = { path: path.join(dir, "oxabl.exe"), recordPath: path.join(tmp, "data", "install.json") };
      await installCli(releaseFor(WINDOWS_ASSET), env, target, "win32");
      expect(fs.readFileSync(target.path).equals(PROGRAM)).toBe(true);
      expect(fs.readdirSync(dir)).toEqual(["oxabl.exe"]);
      expect(JSON.parse(fs.readFileSync(target.recordPath, "utf8")).path).toBe(fs.realpathSync.native(target.path));
    });

    it("installs nothing on a checksum mismatch and keeps the old binary", async () => {
      publish(WINDOWS_ASSET, zipOf("oxabl.exe", PROGRAM), "0".repeat(64));
      const dir = path.join(tmp, "bin");
      fs.mkdirSync(dir);
      fs.writeFileSync(path.join(dir, "oxabl.exe"), "old");
      const target = { path: path.join(dir, "oxabl.exe"), recordPath: path.join(tmp, "data", "install.json") };
      await expect(installCli(releaseFor(WINDOWS_ASSET), env, target, "win32")).rejects.toThrow("checksum mismatch");
      expect(fs.readFileSync(target.path, "utf8")).toBe("old");
      expect(fs.readdirSync(dir)).toEqual(["oxabl.exe"]);
      expect(fs.existsSync(target.recordPath)).toBe(false);
    });

    it("installs nothing when the zip holds no oxabl.exe", async () => {
      publish(WINDOWS_ASSET, zipOf("other.exe", PROGRAM));
      const target = { path: path.join(tmp, "bin", "oxabl.exe"), recordPath: path.join(tmp, "data", "install.json") };
      await expect(installCli(releaseFor(WINDOWS_ASSET), env, target, "win32")).rejects.toThrow("holds no oxabl.exe");
      expect(fs.existsSync(target.path)).toBe(false);
    });

    it("installs nothing when the binary reports another version", async () => {
      publish(BINARY_ASSET, programOf("1.2.3"));
      const target = { path: path.join(tmp, "bin", exe("oxabl")), recordPath: path.join(tmp, "data", "install.json") };
      await expect(installCli(releaseFor(BINARY_ASSET), env, target, "linux")).rejects.toThrow("not oxabl 9.8.7");
      expect(fs.readdirSync(path.join(tmp, "bin"))).toEqual([]);
    });
  });

  describe("replaceBinary on Windows", () => {
    it("puts the staged file in place and removes the old one", async () => {
      const staged = path.join(tmp, ".oxabl-install-1.exe");
      const target = path.join(tmp, "oxabl.exe");
      fs.writeFileSync(staged, "new");
      fs.writeFileSync(target, "old");
      await replaceBinary(staged, target, "win32");
      expect(fs.readFileSync(target, "utf8")).toBe("new");
      expect(fs.readdirSync(tmp)).toEqual(["oxabl.exe"]);
    });

    it("works when there is no old file", async () => {
      const staged = path.join(tmp, ".oxabl-install-1.exe");
      fs.writeFileSync(staged, "new");
      await replaceBinary(staged, path.join(tmp, "oxabl.exe"), "win32");
      expect(fs.readdirSync(tmp)).toEqual(["oxabl.exe"]);
    });

    it("puts the old file back when the staged file cannot move", async () => {
      const target = path.join(tmp, "oxabl.exe");
      fs.writeFileSync(target, "old");
      await expect(replaceBinary(path.join(tmp, "missing.exe"), target, "win32")).rejects.toThrow("cannot replace");
      expect(fs.readFileSync(target, "utf8")).toBe("old");
      expect(fs.readdirSync(tmp)).toEqual(["oxabl.exe"]);
    });
  });
});
