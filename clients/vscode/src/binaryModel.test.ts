import { describe, expect, it } from "vitest";

import {
  DONT_SHOW_AGAIN,
  KEEP_BUTTON,
  UPDATE_BUTTON,
  cliAction,
  cliUpdateTarget,
  compareVersions,
  decideNotices,
  effectiveMode,
  managedIsPreferred,
  parseVersion,
  useInEditorButton,
  type NoticeInput,
  type NoticeKind,
} from "./binaryModel";

describe("versions", () => {
  it("parses X.Y.Z and nothing else", () => {
    expect(parseVersion("8.10.2")).toEqual([8, 10, 2]);
    for (const bad of [undefined, "", "8.1", "8.1.0-rc1", "v8.1.0", "8.1.x", "oxabl 8.1.0"]) {
      expect(parseVersion(bad)).toBeUndefined();
    }
  });

  it("compares the numbers", () => {
    expect(compareVersions("8.10.0", "8.9.0")).toBeGreaterThan(0);
    expect(compareVersions("8.1.0", "8.1.0")).toBe(0);
    expect(compareVersions("8.1.9", "8.2.0")).toBeLessThan(0);
    expect(compareVersions("9.0.0", "8.99.99")).toBeGreaterThan(0);
    expect(compareVersions("8.1.0", undefined)).toBeUndefined();
    expect(compareVersions("junk", "8.1.0")).toBeUndefined();
  });

  it("prefers the managed binary only when it is known to be at or above the bundled one", () => {
    expect(managedIsPreferred("8.1.0", "8.1.0")).toBe(true);
    expect(managedIsPreferred("8.2.0", "8.1.0")).toBe(true);
    expect(managedIsPreferred("8.0.0", "8.1.0")).toBe(false);
    expect(managedIsPreferred(undefined, "8.1.0")).toBe(false);
    expect(managedIsPreferred("8.1.0", undefined)).toBe(false);
    expect(managedIsPreferred(undefined, undefined)).toBe(false);
  });
});

describe("the binary that an update may write", () => {
  const managedPath = "/home/u/.local/bin/oxabl";
  const other = "/home/u/.cargo/bin/oxabl";

  it("is the record's binary beside a bundled binary, whatever the editor runs", () => {
    for (const resolved of [
      undefined,
      { command: "/ext/server/oxabl", managed: false },
      { command: other, managed: false },
      { command: managedPath, managed: true },
    ]) {
      expect(cliUpdateTarget({ bundled: true, managedPath, resolved })).toBe(managedPath);
    }
  });

  it("is nothing beside a bundled binary when the record names no file", () => {
    expect(cliUpdateTarget({ bundled: true, resolved: { command: other, managed: false } })).toBeUndefined();
    expect(cliUpdateTarget({ bundled: true })).toBeUndefined();
  });

  it("is the resolved binary without a bundled binary, only when the record names it", () => {
    expect(cliUpdateTarget({ bundled: false, resolved: { command: managedPath, managed: true } })).toBe(managedPath);
    expect(cliUpdateTarget({ bundled: false, resolved: { command: other, managed: false } })).toBeUndefined();
    expect(cliUpdateTarget({ bundled: false })).toBeUndefined();
  });

  it("is never a path that the record does not name", () => {
    const resolvedChoices = [
      undefined,
      { command: other, managed: false },
      { command: "/ext/server/oxabl", managed: false },
      { command: managedPath, managed: true },
    ];
    for (const bundled of [true, false]) {
      for (const record of [undefined, managedPath]) {
        for (const resolved of resolvedChoices) {
          const target = cliUpdateTarget({ bundled, managedPath: record, resolved });
          if (target !== undefined) {
            const named = target === record || (!bundled && resolved?.managed === true && target === resolved.command);
            expect(named).toBe(true);
            expect([other, "/ext/server/oxabl"]).not.toContain(target);
          }
        }
      }
    }
  });
});

describe("Install or Update the CLI", () => {
  const installPath = "/home/u/.local/bin/oxabl";
  const base = { installPath, installPathExists: false };

  it("updates the managed CLI beside a bundled binary", () => {
    expect(cliAction({ ...base, bundled: true, managedPath: installPath, installPathExists: true })).toEqual({
      kind: "update",
      path: installPath,
    });
  });

  it("installs the CLI beside a bundled binary when nothing is at the install path", () => {
    expect(cliAction({ ...base, bundled: true, resolved: { command: "/ext/server/oxabl", managed: false } })).toEqual({
      kind: "install",
    });
  });

  it("never writes a file at the install path that the record does not name", () => {
    expect(cliAction({ ...base, bundled: true, installPathExists: true })).toEqual({ kind: "refuse", path: installPath });
  });

  it("keeps the rules of an install with no bundled binary", () => {
    expect(cliAction({ ...base, bundled: false })).toEqual({ kind: "install" });
    expect(cliAction({ ...base, bundled: false, resolved: { command: installPath, managed: true } })).toEqual({
      kind: "update",
      path: installPath,
    });
    expect(cliAction({ ...base, bundled: false, resolved: { command: "/usr/bin/oxabl", managed: false } })).toEqual({
      kind: "refuse",
      path: "/usr/bin/oxabl",
    });
  });
});

describe("effectiveMode", () => {
  it("reads oxabl.updates, and turns auto into notify without the editor's extension auto-update", () => {
    expect(effectiveMode(undefined, undefined)).toBe("auto");
    expect(effectiveMode("notify", true)).toBe("notify");
    expect(effectiveMode("off", true)).toBe("off");
    expect(effectiveMode("auto", false)).toBe("notify");
    expect(effectiveMode("junk", undefined)).toBe("auto");
  });
});

describe("the notices", () => {
  const input: NoticeInput = {
    bundledInUse: true,
    bundledVersion: "8.1.0",
    mode: "notify",
    declinedCli: false,
    shown: new Set<NoticeKind>(),
    muted: new Set<NoticeKind>(),
  };
  const kinds = (over: Partial<NoticeInput>) => decideNotices({ ...input, ...over }).map((n) => n.kind);
  const older = { path: "/home/u/.local/bin/oxabl", version: "8.0.0" };
  const cargo = { path: "/home/u/.cargo/bin/oxabl", version: "8.0.5" };

  it("shows nothing for a clean install", () => {
    expect(kinds({})).toEqual([]);
    expect(kinds({ managed: { path: older.path, version: "8.1.0" } })).toEqual([]);
  });

  it("shows nothing when the editor does not run the bundled binary", () => {
    expect(kinds({ bundledInUse: false, managed: older, unmanaged: cargo, declinedCli: true })).toEqual([]);
  });

  it("says that an older managed CLI is older, with notify or off, and asks to update", () => {
    for (const mode of ["notify", "off"] as const) {
      const [notice] = decideNotices({ ...input, mode, managed: older });
      expect(notice.kind).toBe("older-managed");
      expect(notice.text).toBe(
        "oxabl 8.0.0 at /home/u/.local/bin/oxabl is older than the oxabl 8.1.0 that the extension carries. " +
          "The editor uses 8.1.0. Update the CLI so that the terminal and agents run the same version.",
      );
      expect(notice.buttons).toEqual([UPDATE_BUTTON, DONT_SHOW_AGAIN]);
    }
  });

  it("says nothing about an older managed CLI with auto, which updates it, or when its version is unknown", () => {
    expect(kinds({ mode: "auto", managed: older })).toEqual([]);
    expect(kinds({ managed: { path: older.path, version: undefined } })).toEqual([]);
  });

  it("explains an unmanaged oxabl, with a button that opens the setting", () => {
    const [notice] = decideNotices({ ...input, unmanaged: cargo });
    expect(notice.kind).toBe("unmanaged");
    expect(notice.text).toContain("The editor now uses the oxabl 8.1.0 that the extension carries.");
    expect(notice.text).toContain("/home/u/.cargo/bin/oxabl (oxabl 8.0.5) is not used by the editor.");
    expect(notice.text).toContain("the two stop each other's daemon");
    expect(notice.buttons).toEqual([useInEditorButton(cargo.path), KEEP_BUTTON, DONT_SHOW_AGAIN]);
  });

  it("says nothing about an unmanaged oxabl of the same version, but does when a version is unknown", () => {
    expect(kinds({ unmanaged: { path: cargo.path, version: "8.1.0" } })).toEqual([]);
    expect(kinds({ unmanaged: { path: cargo.path, version: undefined } })).toEqual(["unmanaged"]);
    expect(kinds({ bundledVersion: undefined, unmanaged: cargo })).toEqual(["unmanaged"]);
  });

  it("notes once that the extension carries the CLI for a person who declined it", () => {
    const [notice] = decideNotices({ ...input, declinedCli: true });
    expect(notice.kind).toBe("declined");
    expect(notice.text).toContain("now carries the oxabl CLI");
    expect(notice.text).toContain("`oxabl.enable` and `oxabl.build.enable`");
  });

  it("shows several notices in a fixed order", () => {
    expect(kinds({ managed: older, unmanaged: cargo, declinedCli: true })).toEqual([
      "older-managed",
      "unmanaged",
      "declined",
    ]);
  });

  it("shows no kind twice for an extensions folder", () => {
    const all = { managed: older, unmanaged: cargo, declinedCli: true };
    expect(kinds({ ...all, shown: new Set<NoticeKind>(["unmanaged"]) })).toEqual(["older-managed", "declined"]);
    expect(kinds({ ...all, shown: new Set<NoticeKind>(["older-managed", "unmanaged", "declined"]) })).toEqual([]);
  });

  it("shows no kind after Don't Show Again", () => {
    const all = { managed: older, unmanaged: cargo, declinedCli: true };
    expect(kinds({ ...all, muted: new Set<NoticeKind>(["older-managed", "declined"]) })).toEqual(["unmanaged"]);
  });
});
