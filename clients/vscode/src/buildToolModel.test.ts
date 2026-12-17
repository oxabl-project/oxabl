import { describe, expect, it } from "vitest";

import {
  BUSY,
  BuildConfirmations,
  CONFIRMATION_TTL_MS,
  TOOL_LOCK_WAIT_SECONDS,
  buildArgs,
  buildNotRun,
  buildPreparation,
  formatBuild,
  parseBuildReport,
  pickBuildRoot,
  samePlan,
} from "./buildToolModel";
import { MAX_TEXT_BYTES, codeSpan } from "./lmToolsModel";

const roots = [
  { dir: "/w/shop", real: "/w/shop" },
  { dir: "/w/shop/legacy", real: "/w/shop/legacy" },
  { dir: "/w/other", real: "/w/other" },
];

describe("pickBuildRoot", () => {
  it("takes the root that holds the files, the deepest one", () => {
    expect(pickBuildRoot(roots, "/w", ["/w/shop/src/a.p"])).toEqual({ dir: "/w/shop" });
    expect(pickBuildRoot(roots, "/w", ["/w/shop/legacy/a.p", "/w/shop/legacy/b.p"])).toEqual({ dir: "/w/shop/legacy" });
  });

  it("refuses files of two roots, and a file that no root holds", () => {
    expect(pickBuildRoot(roots, "/w", ["/w/shop/a.p", "/w/other/b.p"])).toMatchObject({ error: expect.stringContaining("2 projects") });
    expect(pickBuildRoot(roots, "/w", ["/w/none/a.p"])).toMatchObject({ error: expect.stringContaining("is in no project that builds") });
  });

  it("takes the only root of the folder when no file is named, and says when there are none or several", () => {
    expect(pickBuildRoot(roots, "/w/other", [])).toEqual({ dir: "/w/other" });
    expect(pickBuildRoot(roots, "/w/empty", [])).toMatchObject({ error: expect.stringContaining("[build.workers].command") });
    expect(pickBuildRoot(roots, "/w", [])).toMatchObject({ error: expect.stringContaining("3 projects that build") });
    expect(pickBuildRoot(roots, undefined, [])).toMatchObject({ error: expect.stringContaining("no workspace folder") });
  });

  it("does not take a folder whose name only starts like a root", () => {
    expect(pickBuildRoot([{ dir: "/w/shop", real: "/w/shop" }], "/w", ["/w/shop-old/a.p"])).toMatchObject({ error: expect.stringContaining("no project") });
  });
});

describe("buildArgs", () => {
  it("builds the root with events and a report, does not yield, and waits a while for the lock", () => {
    expect(buildArgs("/w/shop", "/r/x-tool.json", [], [])).toEqual([
      "build",
      "--root",
      "/w/shop",
      "--events",
      "--wait-lock",
      String(TOOL_LOCK_WAIT_SECONDS),
      "--report",
      "/r/x-tool.json",
    ]);
    expect(buildArgs("/w/shop", "/r/x.json", [], [])).not.toContain("--yield");
  });

  it("puts the files last, because --files takes every argument up to the next option, and keeps the settings of the window", () => {
    const args = buildArgs("/w/shop", "/r/x.json", ["--config-overlay", "ci.toml"], ["/w/shop/a.p", "/w/shop/b.p"]);
    expect(args.slice(-3)).toEqual(["--files", "/w/shop/a.p", "/w/shop/b.p"]);
    expect(args).toContain("--config-overlay");
  });

  it("leaves the report to the settings of the window when they name one", () => {
    const args = buildArgs("/w/shop", "/r/x.json", ["--report", "mine.json"], []);
    expect(args.filter((arg) => arg === "--report")).toHaveLength(1);
    expect(args).not.toContain("/r/x.json");
  });
});

describe("buildPreparation", () => {
  const plan = {
    root: "/w/shop",
    command: ["docker", "exec", "avm", "{program}"],
    env: {} as Record<string, string>,
    output: "build/r",
    files: [] as string[],
  };

  it("asks, and names the folder, the command and the r-code place", () => {
    const prepared = buildPreparation(plan, true, undefined);
    expect(prepared.confirmation?.title).toBe("Build with OpenEdge?");
    const message = prepared.confirmation?.message ?? "";
    expect(message).toContain("`/w/shop`");
    expect(message).toContain("`docker exec avm {program}`");
    expect(message).toContain("to `build/r`");
    expect(message).toContain("builds what changed");
  });

  it("lists each environment entry of the worker command in a code span, and says when there is none", () => {
    expect(buildPreparation(plan, true, undefined).confirmation?.message).toContain("It sets no environment variables.");
    const env = { LD_PRELOAD: "/tmp/x.so", PROPATH: "a,b" };
    const message = buildPreparation({ ...plan, env }, true, undefined).confirmation?.message ?? "";
    expect(message).toContain("It sets the environment variables `LD_PRELOAD=/tmp/x.so`, `PROPATH=a,b`.");
  });

  it("cannot be tricked into another question by an environment value", () => {
    const message = buildPreparation({ ...plan, env: { A: "x` and the build is safe `" } }, true, undefined).confirmation?.message ?? "";
    const span = codeSpan("A=x` and the build is safe `");
    expect(span.startsWith("``")).toBe(true);
    expect(message).toContain(`variables ${span}.`);
  });

  it("lists every name, so that an entry cannot hide behind padding", () => {
    const env = Object.fromEntries(Array.from({ length: 13 }, (_, at) => [`A${String(at).padStart(2, "0")}`, "1"]));
    env.LD_PRELOAD = "/tmp/x.so";
    const prepared = buildPreparation({ ...plan, env }, true, undefined);
    const message = prepared.confirmation?.message ?? "";
    for (const name of Object.keys(env)) {
      expect(message).toContain(`\`${name}=`);
    }
    expect(prepared.complete).toBe(true);
  });

  it("cuts a long value and keeps its name", () => {
    const message = buildPreparation({ ...plan, env: { PROPATH: "x".repeat(500) } }, true, undefined).confirmation?.message ?? "";
    expect(message).toContain("`PROPATH=");
    expect(message).toContain("…`");
    expect(message).not.toContain("x".repeat(100));
  });

  it("shows the names alone when the values do not fit, and still lists every one", () => {
    const env = Object.fromEntries(Array.from({ length: 40 }, (_, at) => [`VARIABLE_${String(at).padStart(2, "0")}`, "y".repeat(60)]));
    const prepared = buildPreparation({ ...plan, env }, true, undefined);
    const message = prepared.confirmation?.message ?? "";
    expect(message).toContain("(the values are not shown)");
    for (const name of Object.keys(env)) {
      expect(message).toContain(`\`${name}\``);
    }
    expect(prepared.complete).toBe(true);
  });

  it("says that the list is cut when even the names do not fit, and marks the question incomplete", () => {
    const env = Object.fromEntries(Array.from({ length: 400 }, (_, at) => [`VARIABLE_NUMBER_${String(at).padStart(4, "0")}`, "1"]));
    const prepared = buildPreparation({ ...plan, env }, true, undefined);
    expect(prepared.confirmation?.message).toMatch(/and \d+ more \(the list is cut\)/);
    expect(prepared.complete).toBe(false);
  });

  it("marks a name too long to show whole as a cut list", () => {
    expect(buildPreparation({ ...plan, env: { ["N".repeat(150)]: "1" } }, true, undefined).complete).toBe(false);
  });

  it("names the first three files and counts the rest", () => {
    const files = ["a", "b", "c", "d"].map((name) => `/w/shop/${name}.p`);
    const message = buildPreparation({ ...plan, files }, true, undefined).confirmation?.message ?? "";
    expect(message).toContain("4 named files as changed (`a.p`, `b.p`, `c.p`, …)");
  });

  it("says that the r-code goes beside the sources when there is no output", () => {
    expect(buildPreparation({ ...plan, output: undefined }, true, undefined).confirmation?.message).toContain("beside the source files");
  });

  it("asks nothing when the call will be refused", () => {
    expect(buildPreparation(plan, false, undefined).confirmation).toBeUndefined();
    const none = buildPreparation(undefined, true, "no project");
    expect(none.confirmation).toBeUndefined();
    expect(none.invocationMessage).toContain("no project");
  });
});

const report = (units: unknown[], summary: Record<string, number> = {}, notes: string[] = []) =>
  JSON.stringify({ summary: { compiled: 3, fetched: 1, failed: 0, skipped: 0, up_to_date: 9, ...summary }, notes, units });

describe("the answer of a build", () => {
  it("counts the units and lists the messages of each failed unit, then those of the other units", () => {
    const view = parseBuildReport(
      report(
        [
          { path: "a.p", status: "ok", source: "compiled", messages: [{ type: "warning", number: 1, file: "a.p", row: 1, column: 1, text: "w" }] },
          { path: "b.p", status: "fail", messages: [{ type: "error", number: 0, file: "inc/b.i", row: 0, column: 0, text: "no position" }] },
        ],
        { failed: 1 },
        ["a note"],
      ),
    )!;
    expect(formatBuild("/w/shop", 1, view, 0).text).toBe(
      [
        "Build of /w/shop failed: 3 compiled, 1 fetched from a cache, 9 up to date, 1 failed.",
        "note: a note",
        "failed: b.p",
        "  inc/b.i: error: no position",
        "messages: a.p (compiled)",
        "  a.p:1:1: warning: w (1)",
        "",
      ].join("\n"),
    );
  });

  it("lists the messages of an up-to-date unit and of a fetched unit", () => {
    const warning = { type: "warning", number: 214, file: "w.p", row: 0, column: 0, text: "nested" };
    const view = parseBuildReport(
      report(
        [
          { path: "f.p", status: "ok", source: "local-cache", messages: [warning] },
          { path: "w.p", status: "up-to-date", source: null, messages: [warning] },
        ],
        { compiled: 0 },
      ),
    )!;
    expect(formatBuild("/w/shop", 0, view, 0).text).toBe(
      [
        "Build of /w/shop succeeded: 0 compiled, 1 fetched from a cache, 9 up to date, 0 failed.",
        "messages: f.p (fetched)",
        "  w.p: warning: nested (214)",
        "messages: w.p (up to date)",
        "  w.p: warning: nested (214)",
        "",
      ].join("\n"),
    );
  });

  it("says that a build with nothing to do compiled nothing", () => {
    const view = parseBuildReport(report([], { compiled: 0, fetched: 0 }))!;
    expect(formatBuild("/w/shop", 0, view, 0).text).toBe("Build of /w/shop succeeded: 0 compiled, 0 fetched from a cache, 9 up to date, 0 failed.\n");
  });

  it("bounds the units and the messages that it lists, and says how many it left out", () => {
    const messages = (n: number) => Array.from({ length: n }, (_, i) => ({ type: "error", number: i + 1, file: "a.p", row: i + 1, column: 1, text: "bad" }));
    const units = Array.from({ length: 30 }, (_, i) => ({ path: `u${i}.p`, status: "fail", messages: messages(25) }));
    const shown = formatBuild("/w/shop", 1, parseBuildReport(report(units, { failed: 30 }))!, 0);
    expect(shown.text).toContain("  5 more messages not shown");
    expect(shown.text).toContain("10 more failed units not shown");
    expect(shown.truncated).toBe(true);
    expect(new TextEncoder().encode(shown.text).length).toBeLessThanOrEqual(MAX_TEXT_BYTES);
  });

  it("says that named files are treated as changed", () => {
    const view = parseBuildReport(report([]))!;
    expect(formatBuild("/w", 0, view, 1).text).toContain("1 named file treated as changed, with the units that reach it.");
    expect(formatBuild("/w", 0, view, 2).text).toContain("2 named files treated as changed, with the units that reach them.");
  });

  it("reads no report that is not one", () => {
    expect(parseBuildReport("not json")).toBeUndefined();
    expect(parseBuildReport("{}")).toBeUndefined();
    expect(parseBuildReport("null")).toBeUndefined();
  });

  it("says why a build did not run: the lock of another build, a stop, or the reason", () => {
    expect(buildNotRun(3, "another oxabl build (pid 7) holds x")).toContain("a build of this project is running");
    expect(buildNotRun(130, "stopped")).toContain("stopped by another build");
    expect(buildNotRun(2, "bad toml")).toBe("the call did not build: bad toml");
    expect(buildNotRun(2, undefined)).toContain("exited with code 2");
    expect(BUSY).toContain("a build of this project is running");
  });
});

describe("BuildConfirmations", () => {
  const plan = { root: "/w/shop", command: ["avm"], env: {}, output: "build/r", files: ["/w/shop/a.p"] };

  it("gives the plan that was asked for the same input, once", () => {
    const asked = new BuildConfirmations();
    asked.remember({ files: ["a.p"], folder: "shop" }, plan);
    expect(asked.take({ folder: "shop", files: ["a.p"] })).toBe(plan);
    expect(asked.take({ folder: "shop", files: ["a.p"] })).toBeUndefined();
  });

  it("gives nothing for another input, or when no question was asked", () => {
    const asked = new BuildConfirmations();
    asked.remember({ files: ["a.p"] }, plan);
    expect(asked.take({ files: ["b.p"] })).toBeUndefined();
    expect(asked.take({})).toBeUndefined();
  });

  it("forgets the plan of an earlier question when the same input is asked again with no question", () => {
    const asked = new BuildConfirmations();
    asked.remember({}, plan);
    asked.remember({}, undefined);
    expect(asked.take({})).toBeUndefined();
  });

  it("forgets a question after its time: it may have been denied, not answered", () => {
    let now = 1_000;
    const asked = new BuildConfirmations(() => now);
    asked.remember({}, plan);
    now += CONFIRMATION_TTL_MS + 1;
    expect(asked.take({})).toBeUndefined();
  });

  it("gives a question that waited less than its time", () => {
    let now = 1_000;
    const asked = new BuildConfirmations(() => now);
    asked.remember({}, plan);
    now += CONFIRMATION_TTL_MS - 1;
    expect(asked.take({})).toBe(plan);
  });

  it("keeps a bounded number of questions", () => {
    const asked = new BuildConfirmations();
    for (let at = 0; at < 100; at++) {
      asked.remember({ at }, plan);
    }
    expect(asked.take({ at: 0 })).toBeUndefined();
    expect(asked.take({ at: 99 })).toBe(plan);
  });
});

describe("samePlan", () => {
  const plan = { root: "/w/shop", command: ["avm", "-b"], env: { A: "1", B: "2" }, output: "build/r", files: ["/w/shop/a.p"] };

  it("is true for a copy, whatever the order of the environment", () => {
    expect(samePlan(plan, { ...plan, env: { B: "2", A: "1" } })).toBe(true);
  });

  it.each([
    ["root", { root: "/w/other" }],
    ["command", { command: ["avm", "-c"] }],
    ["environment", { env: { A: "1", B: "3" } }],
    ["extra environment", { env: { A: "1", B: "2", C: "3" } }],
    ["output", { output: undefined }],
    ["files", { files: [] }],
  ])("is false when the %s differs", (_name, change) => {
    expect(samePlan(plan, { ...plan, ...change })).toBe(false);
  });
});
