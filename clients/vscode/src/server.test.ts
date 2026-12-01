import * as fs from "node:fs";
import * as os from "node:os";
import * as path from "node:path";
import { describe, expect, it } from "vitest";

import {
  BUNDLED_UPDATE_MESSAGE,
  bundledBinaryPath,
  defaultInstallDir,
  defaultInstallPath,
  prepareBundledBinary,
  resolveServerBinary,
  serverCandidateNames,
  splitPath,
  updatesWithExtension,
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
    expect(defaultInstallPath({}, "/home/u")).toBe(installPath);
    expect(defaultInstallPath({ OXABL_INSTALL_DIR: "/opt/bin" }, "/home/u")).toBe("/opt/bin/oxabl");
  });
});

describe("bundledBinaryPath", () => {
  it("is server/oxabl in the extension on Unix and server\\oxabl.exe on Windows", () => {
    expect(bundledBinaryPath("/ext/oxabl-1.0.0-linux-x64", "linux")).toBe("/ext/oxabl-1.0.0-linux-x64/server/oxabl");
    expect(bundledBinaryPath("C:\\ext\\oxabl", "win32")).toBe("C:\\ext\\oxabl\\server\\oxabl.exe");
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

describe("updatesWithExtension", () => {
  it("is true only for the bundled binary, which the extension never updates itself", () => {
    expect(updatesWithExtension("bundled")).toBe(true);
    for (const source of ["setting", "install", "path"] as const) {
      expect(updatesWithExtension(source)).toBe(false);
    }
    expect(BUNDLED_UPDATE_MESSAGE).toContain("updates with the extension");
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
