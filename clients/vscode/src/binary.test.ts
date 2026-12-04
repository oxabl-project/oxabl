// The choice of the binary, the CLI update and the notices, through the real `CliManager`. `vscode` is a
// stand-in that records what is shown and asked; the binaries are stand-in programs that answer `--version` and
// the `self-update` commands and record every call, so a call that was not wanted shows in the log.

import * as fs from "node:fs";
import * as os from "node:os";
import * as path from "node:path";
import { afterEach, beforeEach, describe, expect, it, vi } from "vitest";

import { exe, writeStandIn } from "./standIn";

const state = vi.hoisted(() => ({
  extensionPath: "",
  serverPath: "",
  updates: "auto" as string,
  /** The answer to every notice; a function decides by the text. */
  answer: undefined as ((text: string, buttons: string[]) => string | undefined) | undefined,
  shown: [] as { text: string; buttons: string[] }[],
  commands: [] as unknown[][],
  settingWrites: 0,
  memory: new Map<string, unknown>(),
  subscriptions: [] as { dispose(): void }[],
  extensionMode: 1,
}));

vi.mock("vscode", () => ({
  workspace: {
    getConfiguration: (section?: string) => ({
      get: (key: string, fallback?: unknown) => {
        const full = section ? `${section}.${key}` : key;
        if (full === "oxabl.server.path") {
          return state.serverPath;
        }
        if (full === "oxabl.updates") {
          return state.updates;
        }
        return fallback;
      },
      update: async () => {
        state.settingWrites += 1;
      },
    }),
  },
  extensions: { getExtension: () => ({ extensionPath: state.extensionPath }) },
  window: {
    showInformationMessage: async (text: string, ...buttons: string[]) => {
      state.shown.push({ text, buttons });
      return state.answer?.(text, buttons);
    },
    showErrorMessage: async (text: string) => void state.shown.push({ text, buttons: [] }),
    showWarningMessage: async (text: string) => void state.shown.push({ text, buttons: [] }),
    withProgress: async (_options: unknown, task: () => Promise<unknown>) => task(),
    setStatusBarMessage: () => ({ dispose() {} }),
  },
  commands: {
    executeCommand: async (...args: unknown[]) => void state.commands.push(args),
    getCommands: async () => [],
  },
  env: { remoteName: undefined, openExternal: async () => true },
  Uri: { parse: (value: string) => ({ value }) },
  ProgressLocation: { Notification: 15 },
  ExtensionMode: { Production: 1, Development: 2, Test: 3 },
}));

type Binary = typeof import("./binary");

describe("the binary of the editor, its updates and its notices", () => {
  let root: string;
  let calls: string;
  let binary: Binary;
  let manager: InstanceType<Binary["CliManager"]>;
  let changes: number;
  const saved = { ...process.env };

  const lines = () => (fs.existsSync(calls) ? fs.readFileSync(calls, "utf8").split("\n").filter(Boolean) : []);
  const invocations = (file: string) => lines().filter((l) => l.startsWith(`${file} `));
  const updatesOf = (file: string) => invocations(file).filter((l) => l.includes("self-update") && !l.includes("--help"));

  /**
   * A stand-in program that is a binary of version `version` (a file next to it holds the version, so
   * `self-update` can change it). `version` "junk" makes `--version` print nothing useful, and `badCheck`
   * does the same for `self-update --check --json`.
   */
  function script(file: string, version: string, latest = "9.9.9", badCheck = false): string {
    fs.mkdirSync(path.dirname(file), { recursive: true });
    fs.writeFileSync(`${file}.version`, version);
    writeStandIn(
      file,
      `const fs = require("fs");
const self = process.argv[1];
const args = process.argv.slice(2);
fs.appendFileSync(${JSON.stringify(calls)}, [self, ...args].join(" ") + "\\n");
const version = fs.readFileSync(self + ".version", "utf8").trim();
const say = (text) => process.stdout.write(text + "\\n");
if (args[0] === "--version") {
  say(version === "junk" ? "garbage" : "oxabl " + version);
} else if (args[0] === "self-update" && args[1] === "--check") {
  say(${badCheck} ? "garbage" : JSON.stringify({ installed: version, latest: ${JSON.stringify(latest)}, update: true, managed: true }));
} else if (args[0] === "self-update" && args[1] !== "--help") {
  fs.writeFileSync(self + ".version", ${JSON.stringify(latest)} + "\\n");
  say("updated to " + ${JSON.stringify(latest)});
}
`,
    );
    return file;
  }

  const bundledFile = () => path.join(state.extensionPath, "server", exe("oxabl"));
  const installDir = () => path.join(root, "bin");
  const managedFile = () => path.join(installDir(), exe("oxabl"));
  const cargoFile = () => path.join(root, "path", exe("oxabl"));

  function record(file: string): void {
    const recordFile = path.join(root, "data", "oxabl", "install.json");
    fs.mkdirSync(path.dirname(recordFile), { recursive: true });
    fs.writeFileSync(recordFile, JSON.stringify({ format: 1, installer: "vscode", path: file, version: "1.0.0" }));
  }

  async function start(): Promise<void> {
    vi.resetModules();
    binary = await import("./binary.js");
    manager = new binary.CliManager(
      {
        globalState: {
          get: (key: string) => state.memory.get(key),
          update: async (key: string, value: unknown) => void state.memory.set(key, value),
        },
        extensionUri: { fsPath: state.extensionPath },
        extension: { packageJSON: { version: "1.0.0" } },
        extensionMode: state.extensionMode,
        subscriptions: state.subscriptions,
      } as never,
      { info() {}, warn() {}, error() {}, debug() {} } as never,
      async () => {
        changes += 1;
      },
    );
  }

  const chosen = () => {
    const found = binary.resolveBinary();
    return found.kind === "found" ? { command: found.command, source: found.source } : undefined;
  };

  beforeEach(() => {
    root = fs.realpathSync.native(fs.mkdtempSync(path.join(os.tmpdir(), "oxabl-binary-")));
    calls = path.join(root, "calls.log");
    state.extensionPath = path.join(root, "exts", "oxabl-1.0.0");
    fs.mkdirSync(state.extensionPath, { recursive: true });
    state.serverPath = "";
    state.updates = "auto";
    state.answer = undefined;
    state.shown = [];
    state.commands = [];
    state.settingWrites = 0;
    state.memory = new Map();
    state.subscriptions = [];
    state.extensionMode = 1;
    changes = 0;
    process.env.XDG_DATA_HOME = path.join(root, "data");
    process.env.OXABL_INSTALL_DIR = installDir();
    process.env.PATH = path.join(root, "path");
    delete process.env.OXABL_NO_SELF_UPDATE;
  });

  afterEach(() => {
    for (const subscription of state.subscriptions) {
      subscription.dispose();
    }
    process.env = { ...saved };
    fs.rmSync(root, { recursive: true, force: true });
  });

  describe("the choice", () => {
    it("starts nothing before the first measurement", async () => {
      script(bundledFile(), "8.1.0");
      script(managedFile(), "8.1.0");
      record(managedFile());
      await start();
      expect(chosen()).toBeUndefined();
      expect(lines()).toEqual([]);
    });

    for (const [name, managedVersion, expected] of [
      ["a newer managed binary", "8.2.0", "managed"],
      ["a managed binary of the same version", "8.1.0", "managed"],
      ["an older managed binary", "8.0.0", "bundled"],
      ["a managed binary that gives no version", "junk", "bundled"],
    ] as const) {
      it(`takes ${expected} for ${name}`, async () => {
        script(bundledFile(), "8.1.0");
        script(managedFile(), managedVersion);
        record(managedFile());
        await start();
        await manager.measure();
        expect(chosen()).toEqual({ command: expected === "managed" ? managedFile() : bundledFile(), source: expected });
      });
    }

    it("takes the bundled binary when no record names the file at the install path", async () => {
      script(bundledFile(), "8.1.0");
      script(managedFile(), "9.0.0");
      await start();
      await manager.measure();
      expect(chosen()).toEqual({ command: bundledFile(), source: "bundled" });
    });

    it("takes the setting before everything", async () => {
      script(bundledFile(), "8.1.0");
      script(managedFile(), "9.0.0");
      record(managedFile());
      state.serverPath = "/opt/own/oxabl";
      await start();
      await manager.measure();
      expect(chosen()).toEqual({ command: "/opt/own/oxabl", source: "setting" });
    });

    it("keeps the order of the universal VSIX when there is no bundled binary", async () => {
      script(managedFile(), "9.0.0");
      script(cargoFile(), "9.0.0");
      record(managedFile());
      await start();
      await manager.measure();
      expect(chosen()).toEqual({ command: managedFile(), source: "install" });
      fs.rmSync(managedFile());
      await manager.measure();
      expect(chosen()).toEqual({ command: cargoFile(), source: "path" });
    });

    it("finds nothing when there is no binary at all", async () => {
      await start();
      await manager.measure();
      expect(chosen()).toBeUndefined();
    });

    it("chooses again after the CLI was updated: the editor goes back to the managed binary", async () => {
      script(bundledFile(), "8.1.0");
      script(managedFile(), "8.0.0", "8.3.0");
      record(managedFile());
      await start();
      await manager.measure();
      expect(chosen()?.source).toBe("bundled");
      await manager.startUpdateChecks();
      expect(chosen()).toEqual({ command: managedFile(), source: "managed" });
      expect(changes).toBe(1);
    });
  });

  describe("the CLI update", () => {
    it("checks and updates the managed binary beside a bundled one, and never another file", async () => {
      script(bundledFile(), "8.1.0");
      script(managedFile(), "8.0.0");
      script(cargoFile(), "7.0.0");
      record(managedFile());
      await start();
      await manager.measure();
      await manager.startUpdateChecks();
      expect(updatesOf(managedFile()).map((l) => l.split(" ").slice(1).join(" "))).toEqual([
        "self-update --check --json",
        "self-update",
      ]);
      expect(updatesOf(bundledFile())).toEqual([]);
      expect(updatesOf(cargoFile())).toEqual([]);
      expect(fs.readFileSync(`${cargoFile()}.version`, "utf8")).toBe("7.0.0");
    });

    it("does nothing to a binary that no record names", async () => {
      script(bundledFile(), "8.1.0");
      script(managedFile(), "8.0.0");
      script(cargoFile(), "7.0.0");
      await start();
      await manager.measure();
      await manager.startUpdateChecks();
      await manager.installOrUpdate();
      for (const file of [bundledFile(), managedFile(), cargoFile()]) {
        expect(updatesOf(file)).toEqual([]);
      }
      expect(fs.readFileSync(`${managedFile()}.version`, "utf8")).toBe("8.0.0");
      expect(fs.existsSync(path.join(root, "data", "oxabl", "install.json"))).toBe(false);
    });

    it("does not update a managed binary that the setting does not name when there is no bundled binary", async () => {
      script(managedFile(), "8.0.0");
      script(cargoFile(), "7.0.0");
      record(managedFile());
      state.serverPath = cargoFile();
      await start();
      await manager.measure();
      await manager.startUpdateChecks();
      expect(updatesOf(managedFile())).toEqual([]);
      expect(updatesOf(cargoFile())).toEqual([]);
    });

    it("asks with notify and does not update before the answer", async () => {
      script(bundledFile(), "8.1.0");
      script(managedFile(), "8.0.0");
      record(managedFile());
      state.answer = () => undefined;
      state.updates = "notify";
      await start();
      await manager.measure();
      await manager.startUpdateChecks();
      expect(updatesOf(managedFile()).map((l) => l.split(" ").slice(1).join(" "))).toEqual(["self-update --check --json"]);
    });

    it("asks nothing by itself with off, in a window that is not a production one, or a second time in a day", async () => {
      script(managedFile(), "8.0.0");
      record(managedFile());
      state.updates = "off";
      await start();
      await manager.measure();
      await manager.startUpdateChecks();
      expect(updatesOf(managedFile())).toEqual([]);

      state.updates = "auto";
      state.extensionMode = 2;
      await start();
      await manager.measure();
      await manager.startUpdateChecks();
      expect(updatesOf(managedFile())).toEqual([]);

      state.extensionMode = 1;
      await start();
      await manager.measure();
      await manager.startUpdateChecks();
      expect(updatesOf(managedFile())).toHaveLength(2);
      await start();
      await manager.measure();
      await manager.startUpdateChecks();
      expect(updatesOf(managedFile())).toHaveLength(2);
    });

    it("logs a check that fails and shows no error", async () => {
      script(managedFile(), "8.0.0", "9.9.9", true);
      record(managedFile());
      await start();
      await manager.measure();
      await expect(manager.startUpdateChecks()).resolves.toBeUndefined();
      expect(updatesOf(managedFile()).map((l) => l.split(" ").slice(1).join(" "))).toEqual(["self-update --check --json"]);
      expect(state.shown).toEqual([]);
    });

    it("Install or Update the CLI updates the managed binary beside a bundled one", async () => {
      script(bundledFile(), "8.1.0");
      script(managedFile(), "8.0.0", "8.2.0");
      record(managedFile());
      await start();
      await manager.measure();
      await manager.installOrUpdate();
      expect(updatesOf(managedFile())).toHaveLength(1);
      expect(updatesOf(bundledFile())).toEqual([]);
      expect(state.shown.map((s) => s.text).join("\n")).not.toContain("bundled with the oxabl extension");
      expect(chosen()).toEqual({ command: managedFile(), source: "managed" });
    });

    it("Install or Update the CLI never overwrites a file that the record does not name", async () => {
      script(bundledFile(), "8.1.0");
      script(managedFile(), "8.0.0");
      await start();
      await manager.measure();
      const before = fs.readFileSync(managedFile());
      await manager.installOrUpdate();
      expect(fs.readFileSync(managedFile()).equals(before)).toBe(true);
      expect(state.shown.at(-1)?.text).toContain("was not installed by the oxabl installer");
      expect(changes).toBe(0);
    });
  });

  describe("the notices", () => {
    const shownTexts = () => state.shown.map((s) => s.text);

    it("shows nothing for a managed binary that is not older", async () => {
      script(bundledFile(), "8.1.0");
      script(managedFile(), "8.1.0");
      record(managedFile());
      await start();
      await manager.measure();
      await manager.showNotices();
      expect(shownTexts()).toEqual([]);
    });

    it("tells about an older managed binary with notify, updates on Update, and does not repeat", async () => {
      state.updates = "notify";
      script(bundledFile(), "8.1.0");
      script(managedFile(), "8.0.0", "8.1.0");
      record(managedFile());
      state.answer = (_text, buttons) => (buttons.includes("Update") ? "Update" : undefined);
      await start();
      await manager.measure();
      await manager.showNotices();
      const older = () => shownTexts().filter((t) => t.includes("is older than the oxabl 8.1.0 that the extension carries"));
      expect(older()).toHaveLength(1);
      expect(updatesOf(managedFile())).toHaveLength(1);
      expect(chosen()?.source).toBe("managed");
      await manager.showNotices();
      expect(older()).toHaveLength(1);
    });

    it("tells nothing about an older managed binary with auto", async () => {
      script(bundledFile(), "8.1.0");
      script(managedFile(), "8.0.0");
      record(managedFile());
      await start();
      await manager.measure();
      await manager.showNotices();
      expect(shownTexts()).toEqual([]);
    });

    it("tells about an unmanaged binary; its button opens the setting and writes nothing", async () => {
      script(bundledFile(), "8.1.0");
      script(cargoFile(), "8.0.5");
      state.answer = (_text, buttons) => buttons.find((b) => b.startsWith("Use "));
      await start();
      await manager.measure();
      await manager.showNotices();
      expect(shownTexts()).toHaveLength(1);
      expect(shownTexts()[0]).toContain(`${cargoFile()} (oxabl 8.0.5) is not used by the editor.`);
      expect(state.commands).toEqual([["workbench.action.openSettings", "oxabl.server.path"]]);
      expect(state.settingWrites).toBe(0);
      expect(chosen()).toEqual({ command: bundledFile(), source: "bundled" });
      for (const file of [cargoFile()]) {
        expect(invocations(file).every((l) => l.endsWith(" --version"))).toBe(true);
      }
    });

    it("does not tell about an unmanaged binary of the same version", async () => {
      script(bundledFile(), "8.1.0");
      script(cargoFile(), "8.1.0");
      await start();
      await manager.measure();
      await manager.showNotices();
      expect(shownTexts()).toEqual([]);
    });

    it("Don't Show Again keeps a notice away, also in another extensions folder", async () => {
      script(bundledFile(), "8.1.0");
      script(cargoFile(), "8.0.5");
      state.answer = () => "Don't Show Again";
      await start();
      await manager.measure();
      await manager.showNotices();
      expect(shownTexts()).toHaveLength(1);
      state.extensionPath = path.join(root, "exts2", "oxabl-1.0.0");
      fs.mkdirSync(path.join(root, "exts2", "oxabl-1.0.0", "server"), { recursive: true });
      script(bundledFile(), "8.1.0");
      await start();
      await manager.measure();
      await manager.showNotices();
      expect(shownTexts()).toHaveLength(1);
    });

    it("tells a person who declined the CLI, once", async () => {
      script(bundledFile(), "8.1.0");
      state.memory.set("oxabl.install.dontAsk", true);
      await start();
      await manager.measure();
      await manager.showNotices();
      await manager.showNotices();
      expect(shownTexts()).toHaveLength(1);
      expect(shownTexts()[0]).toContain("now carries the oxabl CLI");
    });

    it("shows no notice in an install with no bundled binary", async () => {
      script(cargoFile(), "8.0.5");
      state.memory.set("oxabl.install.dontAsk", true);
      await start();
      await manager.measure();
      await manager.showNotices();
      expect(shownTexts()).toEqual([]);
    });
  });
});
