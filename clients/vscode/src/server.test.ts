import * as fs from "node:fs";
import * as os from "node:os";
import * as path from "node:path";
import { describe, expect, it } from "vitest";

import {
  bundledBinaryPath,
  bundledTargetPath,
  defaultInstallDir,
  defaultInstallPath,
  prepareBundledBinary,
  resolveServerBinary,
  serverCandidateNames,
  sourceReason,
  splitPath,
  type DiscoveryEnv,
  type ModeOps,
} from "./server";

describe("resolveServerBinary", () => {
  it("returns the configured oxabl.server.path when set (highest precedence)", () => {
    const result = resolveServerBinary({
      configuredPath: "/opt/oxabl/bin/oxabl",
      // A PATH hit exists too, but the setting must win.
      pathDirs: ["/usr/bin"],
      fileExists: () => true,
      platform: "linux",
    });
    expect(result).toEqual({
      kind: "found",
      command: "/opt/oxabl/bin/oxabl",
      source: "setting",
    });
  });

  it("ignores a blank/whitespace setting and falls back to PATH", () => {
    const result = resolveServerBinary({
      configuredPath: "   ",
      pathDirs: ["/nope", "/usr/local/bin"],
      fileExists: (p) => p === path.join("/usr/local/bin", "oxabl"),
      platform: "linux",
    });
    expect(result).toEqual({
      kind: "found",
      command: path.join("/usr/local/bin", "oxabl"),
      source: "path",
    });
  });

  it("falls back to `oxabl` on PATH when the setting is unset", () => {
    const result = resolveServerBinary({
      configuredPath: undefined,
      pathDirs: ["/a", "/b"],
      fileExists: (p) => p === path.join("/b", "oxabl"),
      platform: "linux",
    });
    expect(result).toEqual({ kind: "found", command: path.join("/b", "oxabl"), source: "path" });
  });

  it("reports not-found when neither the setting nor PATH resolves (drives R8)", () => {
    const result = resolveServerBinary({
      configuredPath: "",
      pathDirs: ["/a", "/b"],
      fileExists: () => false,
      platform: "linux",
    });
    expect(result).toEqual({ kind: "not-found" });
  });

  it("looks for a .exe on Windows", () => {
    const result = resolveServerBinary({
      pathDirs: ["C:\\tools"],
      fileExists: (p) => p === path.join("C:\\tools", "oxabl.exe"),
      platform: "win32",
    });
    expect(result.kind).toBe("found");
    if (result.kind === "found") {
      expect(result.command).toContain("oxabl.exe");
      expect(result.source).toBe("path");
    }
  });
});

describe("install path", () => {
  const installPath = "/home/u/.local/bin/oxabl";

  it("beats PATH and loses to the setting", () => {
    const base = { pathDirs: ["/usr/bin"], installPath, fileExists: () => true, platform: "linux" as const };
    expect(resolveServerBinary({ ...base })).toEqual({ kind: "found", command: installPath, source: "install" });
    expect(resolveServerBinary({ ...base, configuredPath: "/opt/oxabl" })).toMatchObject({ source: "setting" });
  });

  it("falls through to PATH when nothing is installed there", () => {
    const result = resolveServerBinary({
      pathDirs: ["/usr/bin"],
      installPath,
      fileExists: (p) => p === path.join("/usr/bin", "oxabl"),
      platform: "linux",
    });
    expect(result).toMatchObject({ source: "path" });
  });

  it("is ~/.local/bin/oxabl, or OXABL_INSTALL_DIR when set", () => {
    expect(defaultInstallPath({}, "/home/u", "linux")).toBe(installPath);
    expect(defaultInstallPath({ OXABL_INSTALL_DIR: "/opt/bin" }, "/home/u", "linux")).toBe("/opt/bin/oxabl");
  });
});

describe("bundledBinaryPath", () => {
  it("is server/oxabl in the extension on Unix and server\\oxabl.exe on Windows", () => {
    expect(bundledBinaryPath("/ext/oxabl-1.0.0-linux-x64", "linux")).toBe("/ext/oxabl-1.0.0-linux-x64/server/oxabl");
    expect(bundledBinaryPath("C:\\ext\\oxabl", "win32")).toBe("C:\\ext\\oxabl\\server\\oxabl.exe");
  });
});

describe("bundledTargetPath", () => {
  it("is server/target beside the bundled binary", () => {
    expect(bundledTargetPath("/ext/oxabl-1.0.0-linux-x64", "linux")).toBe("/ext/oxabl-1.0.0-linux-x64/server/target");
    expect(bundledTargetPath("C:\\ext\\oxabl", "win32")).toBe("C:\\ext\\oxabl\\server\\target");
  });
});

describe("the lookup order", () => {
  const cases = [
    {
      platform: "linux" as const,
      configuredPath: "/opt/custom/oxabl",
      bundledPath: "/ext/server/oxabl",
      installPath: "/home/u/.local/bin/oxabl",
      pathHit: path.join("/usr/bin", "oxabl"),
      pathDirs: ["/usr/bin"],
    },
    {
      platform: "win32" as const,
      configuredPath: "D:\\tools\\oxabl.exe",
      bundledPath: "C:\\ext\\server\\oxabl.exe",
      installPath: "C:\\Users\\u\\AppData\\Local\\oxabl\\bin\\oxabl.exe",
      pathHit: path.join("C:\\tools", "oxabl.exe"),
      pathDirs: ["C:\\tools"],
    },
  ];
  for (const c of cases) {
    describe(c.platform, () => {
      const present = new Set([c.bundledPath, c.installPath, c.pathHit]);
      const resolve = (over: object) =>
        resolveServerBinary({
          bundledPath: c.bundledPath,
          installPath: c.installPath,
          pathDirs: c.pathDirs,
          fileExists: (p) => present.has(p),
          platform: c.platform,
          ...over,
        });

      it("takes the setting before everything", () => {
        expect(resolve({ configuredPath: c.configuredPath })).toEqual({
          kind: "found",
          command: c.configuredPath,
          source: "setting",
        });
      });

      it("takes the bundled binary before the install path and PATH", () => {
        expect(resolve({})).toEqual({ kind: "found", command: c.bundledPath, source: "bundled" });
      });

      it("takes the install path before PATH when nothing is bundled", () => {
        expect(resolve({ bundledPath: undefined })).toEqual({ kind: "found", command: c.installPath, source: "install" });
      });

      it("skips a bundled path that is not on disk", () => {
        present.delete(c.bundledPath);
        try {
          expect(resolve({})).toMatchObject({ source: "install" });
        } finally {
          present.add(c.bundledPath);
        }
      });

      it("takes PATH last", () => {
        expect(resolve({ bundledPath: undefined, installPath: undefined })).toEqual({
          kind: "found",
          command: c.pathHit,
          source: "path",
        });
      });

      it("finds nothing when nothing exists", () => {
        expect(resolve({ fileExists: () => false })).toEqual({ kind: "not-found" });
      });
    });
  }
});

describe("defaultInstallPath on Windows", () => {
  it("is %LOCALAPPDATA%\\oxabl\\bin\\oxabl.exe", () => {
    expect(defaultInstallPath({ LOCALAPPDATA: "C:\\Users\\u\\AppData\\Local" }, "C:\\Users\\u", "win32")).toBe(
      "C:\\Users\\u\\AppData\\Local\\oxabl\\bin\\oxabl.exe",
    );
  });

  it("falls back to AppData\\Local under the home when LOCALAPPDATA is unset", () => {
    expect(defaultInstallDir({}, "C:\\Users\\u", "win32")).toBe("C:\\Users\\u\\AppData\\Local\\oxabl\\bin");
  });

  it("takes OXABL_INSTALL_DIR first", () => {
    expect(defaultInstallPath({ OXABL_INSTALL_DIR: "D:\\bin", LOCALAPPDATA: "C:\\L" }, "C:\\Users\\u", "win32")).toBe(
      "D:\\bin\\oxabl.exe",
    );
  });

  it("stays ~/.local/bin/oxabl on Linux, whatever LOCALAPPDATA says", () => {
    expect(defaultInstallPath({ LOCALAPPDATA: "/x" }, "/home/u", "linux")).toBe("/home/u/.local/bin/oxabl");
  });
});

describe("prepareBundledBinary", () => {
  const ops = (state: { mode: boolean; chmodFails?: boolean; chmodHolds?: boolean }, calls: string[]): ModeOps => ({
    isExecutable: () => state.mode,
    makeExecutable: (file) => {
      calls.push(`chmod ${file}`);
      if (state.chmodFails) {
        throw new Error("EPERM: operation not permitted");
      }
      state.mode = state.chmodHolds ?? true;
    },
  });

  it("leaves an executable file alone", () => {
    const calls: string[] = [];
    expect(prepareBundledBinary("/ext/server/oxabl", "linux", ops({ mode: true }, calls))).toEqual({ ok: true });
    expect(calls).toEqual([]);
  });

  it("restores the executable bit that the unpack lost", () => {
    const calls: string[] = [];
    expect(prepareBundledBinary("/ext/server/oxabl", "linux", ops({ mode: false }, calls))).toEqual({ ok: true });
    expect(calls).toEqual(["chmod /ext/server/oxabl"]);
  });

  it("fails closed with the reason when chmod fails", () => {
    const result = prepareBundledBinary("/ext/server/oxabl", "linux", ops({ mode: false, chmodFails: true }, []));
    expect(result.ok).toBe(false);
    expect(!result.ok && result.reason).toContain("not executable and chmod failed: EPERM");
  });

  it("fails closed when chmod does not make the file executable", () => {
    const result = prepareBundledBinary("/ext/server/oxabl", "linux", ops({ mode: false, chmodHolds: false }, []));
    expect(result.ok).toBe(false);
    expect(!result.ok && result.reason).toContain("still not executable");
  });

  it("does nothing on Windows", () => {
    const calls: string[] = [];
    expect(prepareBundledBinary("C:\\ext\\server\\oxabl.exe", "win32", ops({ mode: false }, calls))).toEqual({ ok: true });
    expect(calls).toEqual([]);
  });

  it("works on a real file: the bit is set after the call", () => {
    if (process.platform === "win32") {
      return;
    }
    const dir = fs.mkdtempSync(path.join(os.tmpdir(), "oxabl-bundled-"));
    try {
      const file = path.join(dir, "oxabl");
      fs.writeFileSync(file, "#!/bin/sh\n", { mode: 0o644 });
      expect(prepareBundledBinary(file)).toEqual({ ok: true });
      expect(fs.statSync(file).mode & 0o111).not.toBe(0);
    } finally {
      fs.rmSync(dir, { recursive: true, force: true });
    }
  });
});

describe("the order with a bundled and a managed binary", () => {
  const bundled = "/ext/server/oxabl";
  const managed = "/home/u/.local/bin/oxabl";
  // `resolveServerBinary` joins a PATH directory with the host's `path.join`.
  const cargo = path.join("/home/u/.cargo/bin", "oxabl");
  const present = new Set([bundled, managed, cargo]);
  const resolve = (over: Partial<DiscoveryEnv>) =>
    resolveServerBinary({
      bundledPath: bundled,
      bundledVersion: "8.1.0",
      managed: { path: managed, version: "8.1.0" },
      installPath: managed,
      pathDirs: ["/home/u/.cargo/bin"],
      fileExists: (p) => present.has(p),
      platform: "linux",
      ...over,
    });
  const found = (command: string, source: string) => ({ kind: "found", command, source });

  it("takes a managed binary that is newer", () => {
    expect(resolve({ managed: { path: managed, version: "8.2.0" } })).toEqual(found(managed, "managed"));
    expect(resolve({ managed: { path: managed, version: "10.0.0" } })).toEqual(found(managed, "managed"));
  });

  it("takes a managed binary of the same version", () => {
    expect(resolve({})).toEqual(found(managed, "managed"));
  });

  it("takes the bundled binary when the managed one is older", () => {
    expect(resolve({ managed: { path: managed, version: "8.0.9" } })).toEqual(found(bundled, "bundled"));
    expect(resolve({ managed: { path: managed, version: "7.9.9" } })).toEqual(found(bundled, "bundled"));
  });

  it("compares the numbers of a version, not its text", () => {
    expect(resolve({ managed: { path: managed, version: "8.10.0" }, bundledVersion: "8.9.0" })).toMatchObject({
      source: "managed",
    });
    expect(resolve({ managed: { path: managed, version: "8.9.0" }, bundledVersion: "8.10.0" })).toMatchObject({
      source: "bundled",
    });
  });

  it("takes the bundled binary when the version of the managed one cannot be read", () => {
    expect(resolve({ managed: { path: managed, version: undefined } })).toMatchObject({ source: "bundled" });
    expect(resolve({ managed: { path: managed, version: "eight" } })).toMatchObject({ source: "bundled" });
  });

  it("takes the bundled binary when its own version cannot be read", () => {
    expect(resolve({ bundledVersion: undefined })).toMatchObject({ source: "bundled" });
  });

  it("takes the bundled binary when there is no managed binary, or it is not on disk", () => {
    expect(resolve({ managed: undefined })).toMatchObject({ source: "bundled" });
    const gone = new Set([bundled, cargo]);
    expect(resolve({ fileExists: (p) => gone.has(p) })).toMatchObject({ source: "bundled" });
  });

  it("takes the setting before the managed binary", () => {
    expect(resolve({ configuredPath: "/opt/oxabl", managed: { path: managed, version: "9.0.0" } })).toEqual(
      found("/opt/oxabl", "setting"),
    );
  });

  it("goes on to the install path and PATH when the bundled binary cannot run", () => {
    expect(resolve({ bundledPath: undefined, bundledVersion: undefined, managed: undefined })).toEqual(
      found(managed, "install"),
    );
    present.delete(managed);
    try {
      expect(resolve({ bundledPath: undefined, bundledVersion: undefined, managed: undefined })).toEqual(
        found(cargo, "path"),
      );
    } finally {
      present.add(managed);
    }
  });

  it("ignores a managed binary in an install with no bundled binary: the order stays as it was", () => {
    const env = { bundledPath: undefined, bundledVersion: undefined, managed: { path: managed, version: "9.0.0" } };
    expect(resolve({ ...env, installPath: cargo })).toEqual(found(cargo, "install"));
    expect(resolve({ ...env, installPath: undefined })).toEqual(found(cargo, "path"));
  });
});

describe("sourceReason", () => {
  it("names the reason of each source for the log", () => {
    expect(["setting", "managed", "bundled", "install", "path"].map((s) => sourceReason(s as never))).toEqual([
      "setting",
      "managed install",
      "bundled",
      "install path",
      "PATH",
    ]);
  });
});

describe("serverCandidateNames", () => {
  it("is just oxabl on unix", () => {
    expect(serverCandidateNames("linux")).toEqual(["oxabl"]);
  });
  it("includes windows executable extensions on win32", () => {
    expect(serverCandidateNames("win32")).toContain("oxabl.exe");
  });
});

describe("splitPath", () => {
  it("splits on : for unix and drops empties", () => {
    expect(splitPath("/a::/b", "linux")).toEqual(["/a", "/b"]);
  });
  it("splits on ; for windows", () => {
    expect(splitPath("C:\\a;C:\\b", "win32")).toEqual(["C:\\a", "C:\\b"]);
  });
  it("returns [] for an undefined PATH", () => {
    expect(splitPath(undefined, "linux")).toEqual([]);
  });
});

describe("language contribution manifest", () => {
  it("registers the abl language for all five ABL extensions", () => {
    const manifest = JSON.parse(
      fs.readFileSync(path.join(__dirname, "..", "package.json"), "utf8"),
    );
    const abl = manifest.contributes.languages.find((l: { id: string }) => l.id === "abl");
    expect(abl).toBeDefined();
    expect(new Set(abl.extensions)).toEqual(new Set([".p", ".w", ".cls", ".i", ".v"]));
  });
});
