// The build loop and the tool builds that join it (`BuildController`). `vscode`,
// the CLI reader and the child processes are stand-ins; the code under test is
// the real `builds.ts` and `scheduler.ts`. The cases are about a tool call that
// still waits for the build of the loop: Cancel Build, stop, dispose, the
// removal of its root and its own token must give it up, and no build may start
// after them.

import { EventEmitter } from "node:events";
import * as fs from "node:fs";
import * as os from "node:os";
import * as path from "node:path";
import { afterEach, beforeEach, describe, expect, it, vi } from "vitest";

const state = vi.hoisted(() => ({
  warnings: [] as string[],
  spawned: [] as { args: string[]; child: unknown }[],
  /** The setup of every root that `readRootConfig` finds; none removes the root. */
  config: undefined as unknown,
  folder: "",
  /** The diagnostics of each file, by path, as the controller last set them. */
  diagnostics: new Map<string, { message: string; severity: number }[]>(),
  /** How many times the controller called `diagnostics.set`. */
  diagnosticSets: 0,
  /** What the controller does when the editor saves a document. */
  onSave: undefined as ((doc: { uri: { fsPath: string; scheme: string } }) => void) | undefined,
  /** What the controller does when a file changes on disk, one entry for each watcher. */
  onDiskChange: [] as ((uri: { fsPath: string }) => void)[],
}));

vi.mock("node:child_process", async () => {
  const { EventEmitter } = await import("node:events");
  const { PassThrough } = await import("node:stream");
  class FakeChild extends EventEmitter {
    stdout = new PassThrough();
    stderr = new PassThrough();
    exitCode: number | null = null;
    signalCode: string | null = null;
    signals: string[] = [];
    kill(signal: string): boolean {
      this.signals.push(signal);
      return true;
    }
    /** The process ends, as `SIGINT` makes `oxabl build` end. */
    end(code: number): void {
      this.exitCode = code;
      this.emit("close", code);
    }
  }
  return {
    spawn: (_binary: string, args: string[]) => {
      const child = new FakeChild();
      state.spawned.push({ args, child });
      return child;
    },
  };
});

vi.mock("./cli", () => ({
  readRootConfig: async () => (state.config ? { config: state.config } : {}),
}));

const { disposable, item } = vi.hoisted(() => ({
  disposable: () => ({ dispose() {} }),
  item: () => ({ show() {}, hide() {}, dispose() {}, name: "", text: "", tooltip: "", command: undefined as unknown }),
}));

vi.mock("vscode", () => ({
  StatusBarAlignment: { Left: 1 },
  DiagnosticSeverity: { Error: 0, Warning: 1 },
  Diagnostic: class {
    constructor(
      readonly range: unknown,
      readonly message: string,
      readonly severity: number,
    ) {}
  },
  Range: class {},
  Uri: { file: (fsPath: string) => ({ fsPath, scheme: "file" }) },
  window: {
    createOutputChannel: () => ({ appendLine() {}, append() {}, show() {}, dispose() {} }),
    createStatusBarItem: item,
    showErrorMessage: () => Promise.resolve(undefined),
    showInformationMessage: () => Promise.resolve(undefined),
    showWarningMessage: (text: string) => {
      state.warnings.push(text);
      return Promise.resolve(undefined);
    },
    withProgress: (_options: unknown, task: (progress: unknown, token: unknown) => unknown) =>
      task({}, { isCancellationRequested: false, onCancellationRequested: () => ({ dispose() {} }) }),
  },
  ProgressLocation: { Notification: 15 },
  languages: {
    createDiagnosticCollection: () => ({
      set(uri: { fsPath: string }, list: { message: string; severity: number }[]) {
        state.diagnosticSets += 1;
        state.diagnostics.set(uri.fsPath, list.map(({ message, severity }) => ({ message, severity })));
      },
      dispose() {},
    }),
  },
  commands: { executeCommand: () => Promise.resolve() },
  workspace: {
    getConfiguration: () => ({ get: (key: string, fallback: unknown) => (key === "debounce" ? 0 : fallback) }),
    findFiles: async () => [{ fsPath: path.join(state.folder, "oxabl.toml") }],
    createFileSystemWatcher: () => ({
      dispose() {},
      onDidCreate: disposable,
      onDidChange: (handler: (uri: { fsPath: string }) => void) => {
        state.onDiskChange.push(handler);
        return disposable();
      },
      onDidDelete: disposable,
    }),
    onDidSaveTextDocument: (handler: typeof state.onSave) => {
      state.onSave = handler;
      return disposable();
    },
  },
}));

import { BuildController, type ToolBuild } from "./builds";
import { Scheduler } from "./scheduler";

interface Child extends EventEmitter {
  signals: string[];
  end(code: number): void;
}

const config = { ignore: [], command: ["/opt/dlc/bin/_progres", "-b"], env: {}, output: "build/r" };

let storage: string;
let controller: BuildController;

const token = () => {
  const handlers: (() => void)[] = [];
  return {
    isCancellationRequested: false,
    onCancellationRequested: (handler: () => void) => {
      handlers.push(handler);
      return disposable();
    },
    cancel() {
      this.isCancellationRequested = true;
      handlers.forEach((handler) => handler());
    },
  };
};

/** The build of the loop: it yields to a newer build and names no files. */
const loopBuild = () => state.spawned.find((run) => run.args.includes("--yield"))?.child as Child | undefined;
/** The builds that tool calls started. */
const toolBuilds = () => state.spawned.filter((run) => !run.args.includes("--yield"));

/** A window whose loop has a build running, and a tool call that waits for it. */
async function waitingCall(recheck?: () => Promise<string | undefined>): Promise<{ call: Promise<ToolBuild>; loop: Child; cancel: () => void }> {
  controller = new BuildController({
    log: { debug() {}, info() {}, warn() {} } as never,
    prepare: async () => "/bin/oxabl",
    binary: () => "/bin/oxabl",
    storageDir: storage,
    memory: { keys: () => [], get: () => undefined, update: async () => undefined },
  });
  await controller.start();
  await vi.waitFor(() => expect(loopBuild()).toBeDefined());
  const own = token();
  const call = controller.runTool(state.folder, [], own as never, recheck);
  return { call, loop: loopBuild()!, cancel: () => own.cancel() };
}

/** The loop's build ends after the signal that it was sent. */
async function endLoop(loop: Child): Promise<void> {
  await vi.waitFor(() => expect(loop.signals).toContain("SIGINT"));
  loop.end(130);
}

/** Let what a granted claim starts run: the tool's build would be spawned by now. */
const settle = () => new Promise((resolve) => setTimeout(resolve, 150));

beforeEach(() => {
  storage = fs.mkdtempSync(path.join(os.tmpdir(), "oxabl-builds-"));
  state.folder = path.join(storage, "project");
  fs.mkdirSync(state.folder);
  state.spawned = [];
  state.warnings = [];
  state.diagnostics.clear();
  state.diagnosticSets = 0;
  state.onSave = undefined;
  state.onDiskChange = [];
  state.config = config;
});

afterEach(async () => {
  for (const run of state.spawned) {
    (run.child as Child).end(130);
  }
  await controller?.dispose().catch(() => undefined);
  // A build that was about to start can still make its report folder below `storage`.
  await fs.promises.rm(storage, { recursive: true, force: true, maxRetries: 10, retryDelay: 20 });
});

describe("a tool call that waits for the build of the loop", () => {
  it("starts its build when the loop's build ends on its own", async () => {
    const { call, loop } = await waitingCall();

    loop.end(1);
    await vi.waitFor(() => expect(toolBuilds()).toHaveLength(1));
    (toolBuilds()[0].child as Child).end(0);

    expect(await call).toMatchObject({ kind: "ran", exit: 0 });
  });

  it("checks the plan once it has the root, and starts no build that the check refuses", async () => {
    let checked = 0;
    const { call, loop } = await waitingCall(async () => {
      checked++;
      return "the setup changed";
    });
    await settle();
    expect(checked).toBe(0);

    loop.end(1);
    await settle();

    expect(await call).toEqual({ kind: "refused", reason: "the setup changed" });
    expect(checked).toBe(1);
    expect(toolBuilds()).toHaveLength(0);
  });

  it("starts its build when the check passes", async () => {
    const { call, loop } = await waitingCall(async () => undefined);

    loop.end(1);
    await vi.waitFor(() => expect(toolBuilds()).toHaveLength(1));
    (toolBuilds()[0].child as Child).end(0);

    expect(await call).toMatchObject({ kind: "ran", exit: 0 });
  });

  it("is given up by Cancel Build and starts no build", async () => {
    const { call, loop } = await waitingCall();

    controller.cancelBuilds();
    await endLoop(loop);
    await settle();

    expect(await call).toEqual({ kind: "cancelled" });
    expect(toolBuilds()).toHaveLength(0);
  });

  it("is given up when the controller stops and starts no build", async () => {
    const { call, loop } = await waitingCall();

    controller.stop();
    await endLoop(loop);
    await settle();

    expect(await call).toEqual({ kind: "cancelled" });
    expect(toolBuilds()).toHaveLength(0);
  });

  it("is given up when the window is disposed and starts no build", async () => {
    const { call, loop } = await waitingCall();

    const disposed = controller.dispose();
    loop.end(130);
    await disposed;
    await settle();

    expect(await call).toEqual({ kind: "cancelled" });
    expect(toolBuilds()).toHaveLength(0);
  });

  it("is given up when its root goes away and starts no build", async () => {
    const { call, loop } = await waitingCall();

    state.config = undefined;
    await controller.reconfigure();
    await endLoop(loop);
    await settle();

    expect(await call).toEqual({ kind: "cancelled" });
    expect(toolBuilds()).toHaveLength(0);
  });

  it("is given up by the cancel of its own token and starts no build", async () => {
    const { call, loop, cancel } = await waitingCall();

    cancel();
    loop.end(1);
    await settle();

    expect(await call).toEqual({ kind: "cancelled" });
    expect(toolBuilds()).toHaveLength(0);
  });

  it("is told that a build runs when another call of the tool holds the root", async () => {
    const { loop } = await waitingCall();

    expect(await controller.runTool(state.folder, [], token() as never)).toEqual({ kind: "busy" });

    loop.end(1);
  });
});

describe("a run that waits for the build of the loop", () => {
  it("starts once the build that is running has ended, and at once for a root with nothing to build", async () => {
    controller = new BuildController({
      log: { debug() {}, info() {}, warn() {} } as never,
      prepare: async () => "/bin/oxabl",
      binary: () => "/bin/oxabl",
      storageDir: storage,
      memory: { keys: () => [], get: () => undefined, update: async () => undefined },
    });
    await controller.start();
    await vi.waitFor(() => expect(loopBuild()).toBeDefined());
    const loop = loopBuild()!;
    let ready = false;
    const settled = controller.settled(state.folder).then((outcome) => {
      ready = true;
      return outcome;
    });
    await settle();
    expect(ready).toBe(false);

    loop.end(1);
    expect(await settled).toBe(true);
    expect(await controller.settled(state.folder)).toBe(true);
    expect(await controller.settled("/no/such/root")).toBe(true);
    expect(state.warnings).toEqual([]);
  });

  it("gives up after its limit, starts, and says so in a warning", async () => {
    controller = new BuildController({
      log: { debug() {}, info() {}, warn() {} } as never,
      prepare: async () => "/bin/oxabl",
      binary: () => "/bin/oxabl",
      storageDir: storage,
      memory: { keys: () => [], get: () => undefined, update: async () => undefined },
      runWaitMs: 50,
    });
    await controller.start();
    await vi.waitFor(() => expect(loopBuild()).toBeDefined());
    expect(await controller.settled(state.folder)).toBe(true);
    expect(state.warnings).toHaveLength(1);
    expect(state.warnings[0]).toContain("did not end");
  });
});

describe("the compiler messages in the Problems panel", () => {
  const loopBuilds = () => state.spawned.filter((run) => run.args.includes("--yield")).map((run) => run.child as Child & { stdout: NodeJS.WritableStream });
  const send = (child: { stdout: NodeJS.WritableStream }, events: object[]) => events.forEach((e) => child.stdout.write(`${JSON.stringify(e)}\n`));
  const started = { event: "build-started", format: 1, kept_messages: true, rebuild: 1, units: 2, workers: 1 };
  const warning = { event: "message", path: "w.p", type: "warning", number: 214, file: "w.p", row: 0, column: 0, text: "nested" };
  const shown = () => state.diagnostics.get(path.join(state.folder, "w.p"));

  async function firstBuild(): Promise<void> {
    controller = new BuildController({
      log: { debug() {}, info() {}, warn() {} } as never,
      prepare: async () => "/bin/oxabl",
      binary: () => "/bin/oxabl",
      storageDir: storage,
      memory: { keys: () => [], get: () => undefined, update: async () => undefined },
    });
    await controller.start();
    await vi.waitFor(() => expect(loopBuilds()).toHaveLength(1));
    // A window that opens on a project built before: the unit is up to date.
    send(loopBuilds()[0], [{ ...started, rebuild: 0 }, warning, { event: "unit-up-to-date", path: "w.p" }, { event: "summary", exit: 0 }]);
    await vi.waitFor(() => expect(shown()).toEqual([{ message: "nested", severity: 1 }]));
    loopBuilds()[0].end(0);
  }

  async function secondBuild(events: object[], exit: number): Promise<void> {
    await controller.buildNow();
    await vi.waitFor(() => expect(loopBuilds()).toHaveLength(2));
    send(loopBuilds()[1], [...events, { event: "summary", exit }]);
    await settle();
    loopBuilds()[1].end(exit);
  }

  it("shows the warning of an up-to-date unit, and clears it when the unit compiles without it", async () => {
    await firstBuild();

    await secondBuild([started, { event: "unit-started", path: "w.p" }, { event: "unit-finished", path: "w.p", status: "ok" }], 0);

    expect(shown()).toEqual([]);
  });

  it("clears the warning of a unit that a complete build no longer names", async () => {
    await firstBuild();

    await secondBuild([{ ...started, rebuild: 0 }], 0);

    expect(shown()).toEqual([]);
  });

  it("keeps the warning of a unit after a failed build that did not name it", async () => {
    await firstBuild();

    await secondBuild([started, { event: "unit-started", path: "x.p" }, { event: "unit-finished", path: "x.p", status: "fail" }], 1);

    expect(shown()).toEqual([{ message: "nested", severity: 1 }]);
  });

  it("sets no diagnostics for a unit whose messages did not change", async () => {
    await firstBuild();
    const before = state.diagnosticSets;

    await secondBuild([{ ...started, rebuild: 0 }, warning, { event: "unit-up-to-date", path: "w.p" }], 0);

    expect(state.diagnosticSets - before).toBe(0);
    expect(shown()).toEqual([{ message: "nested", severity: 1 }]);
  });

  it("puts the message of a file outside the root where it is, and none for a name that no build resolved", async () => {
    await firstBuild();
    const dlc = { ...warning, file: "/psc/dlc/src/x.i" };
    const unresolved = { ...warning, file: "$DLC/src/y.i" };

    await secondBuild([{ ...started, rebuild: 0 }, dlc, unresolved, { event: "unit-up-to-date", path: "w.p" }], 0);

    expect(state.diagnostics.get("/psc/dlc/src/x.i")).toEqual([{ message: "nested", severity: 1 }]);
    expect([...state.diagnostics.keys()].filter((file) => file.includes("$DLC"))).toEqual([]);
    expect(state.diagnostics.has(path.join(state.folder, "psc/dlc/src/x.i"))).toBe(false);
  });

  it("shows the warning of a unit that a cache gave", async () => {
    await firstBuild();

    await secondBuild([started, warning, { event: "unit-fetched", path: "w.p", cache: "local" }], 0);

    expect(shown()).toEqual([{ message: "nested", severity: 1 }]);
  });
});

// A disk change waits longer than a save, because a tool writes many files. The
// watcher event of a save must not bring that wait to the build of the save.
describe("a save and the watcher event it causes", () => {
  /** The added wait of each request that the controller made, for a file that `first` and `then` touch. */
  async function requestsOf(
    first: (uri: { fsPath: string; scheme: string }) => void,
    then?: (uri: { fsPath: string }) => void,
  ): Promise<number[]> {
    const { loop } = await waitingCall();
    const requested = vi.spyOn(Scheduler.prototype, "request");
    try {
      const uri = { fsPath: path.join(state.folder, "a.p"), scheme: "file" };
      fs.writeFileSync(uri.fsPath, "/* a */\n");
      first(uri);
      await vi.waitFor(() => expect(requested).toHaveBeenCalled());
      then?.(uri);
      await settle();
      return requested.mock.calls.map(([slackMs]) => slackMs ?? 0);
    } finally {
      requested.mockRestore();
      loop.end(130);
    }
  }

  it("ask for one build, with no wait but the debounce", async () => {
    const slacks = await requestsOf(
      (uri) => state.onSave?.({ uri }),
      (uri) => state.onDiskChange[0]?.(uri),
    );
    expect(slacks).toEqual([0]);
  });

  it("keep the running build when the save writes the same content again", async () => {
    const { loop } = await waitingCall();
    const requested = vi.spyOn(Scheduler.prototype, "request");
    try {
      const uri = { fsPath: path.join(state.folder, "a.p"), scheme: "file" };
      const save = async (text: string, second: number) => {
        fs.writeFileSync(uri.fsPath, text);
        // A stamp of its own for each save, on any file system.
        fs.utimesSync(uri.fsPath, second, second);
        state.onSave?.({ uri });
        await settle();
        return requested.mock.calls.length;
      };
      expect(await save("/* a */\n", 1)).toBe(1);
      expect(loop.signals).toEqual(["SIGINT"]);
      expect(await save("/* a */\n", 2)).toBe(1);
      expect(await save("/* a */\n", 3)).toBe(1);
      // The same length: the content decides, not the size.
      expect(await save("/* b */\n", 4)).toBe(2);
      expect(await save("/* a */\n", 5)).toBe(3);

      // A write that is no save is a change even with the content of the last save, because
      // the running build may have read what was there between the two.
      fs.utimesSync(uri.fsPath, 6, 6);
      state.onDiskChange[0]?.(uri);
      await settle();
      expect(requested).toHaveBeenCalledTimes(4);
      expect(await save("/* a */\n", 7)).toBe(5);
    } finally {
      requested.mockRestore();
      loop.end(130);
    }
  });

  it("start a build for the same content when none runs or waits", async () => {
    const { loop, cancel } = await waitingCall();
    cancel();
    const uri = { fsPath: path.join(state.folder, "a.p"), scheme: "file" };
    const save = (second: number) => {
      fs.writeFileSync(uri.fsPath, "/* a */\n");
      fs.utimesSync(uri.fsPath, second, second);
      state.onSave?.({ uri });
    };
    save(1);
    await endLoop(loop);
    await vi.waitFor(() => expect(state.spawned).toHaveLength(2));
    (state.spawned[1].child as Child).end(1);
    await settle();
    save(2);
    await vi.waitFor(() => expect(state.spawned).toHaveLength(3));
  });

  it("differ from a change on disk alone, which waits longer", async () => {
    const slacks = await requestsOf((uri) => state.onDiskChange[0]?.(uri));
    expect(slacks).toHaveLength(1);
    expect(slacks[0]).toBeGreaterThan(0);
  });
});
