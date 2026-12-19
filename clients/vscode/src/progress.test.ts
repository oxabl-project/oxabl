import * as path from "node:path";
import { describe, expect, it } from "vitest";

import {
  BuildProgress,
  MessageStore,
  messagePath,
  finishedText,
  formatDuration,
  renderStatus,
  shouldWarnUnkeyed,
  unkeyedFromReport,
  unkeyedText,
} from "./progress";

const apply = (p: BuildProgress, ...events: object[]) => events.flatMap((e) => p.apply(e));

describe("BuildProgress", () => {
  it("counts a unit once, also when the retry pass compiles it again", () => {
    const p = new BuildProgress();
    apply(
      p,
      { event: "build-started", rebuild: 3, units: 5 },
      { event: "unit-fetched", path: "a.p", cache: "local" },
      { event: "unit-started", path: "b.p" },
      { event: "unit-finished", path: "b.p", status: "fail" },
      { event: "unit-started", path: "b.p" },
      { event: "unit-finished", path: "b.p", status: "ok" },
    );
    expect(p.done).toBe(2);
    expect(p.failedNow).toBe(0);
    expect(p.cachedPercent).toBe(60);
  });

  it("shows the workspace share that needs no compile from the start", () => {
    const p = new BuildProgress();
    apply(p, { event: "build-started", rebuild: 3, units: 5 });
    expect(p.cachedPercent).toBe(40);
    expect(renderStatus([{ phase: "building", progress: p }])?.text).toBe("oxabl 0/3 · 40% cached");
  });

  it("shows 99%, not 100%, while one unit of a large workspace compiles", () => {
    const p = new BuildProgress();
    apply(p, { event: "build-started", rebuild: 1, units: 10_300 }, { event: "unit-started", path: "a.p" });
    expect(renderStatus([{ phase: "building", progress: p }])?.text).toBe("oxabl 0/1 · 99% cached");
  });

  it("shows no percent before build-started", () => {
    const p = new BuildProgress();
    expect(p.cachedPercent).toBeUndefined();
  });

  it("shows progress and the cache hit rate", () => {
    const p = new BuildProgress();
    apply(p, { event: "build-started", rebuild: 4, units: 4 });
    for (const path of ["a.p", "b.p", "c.p"]) apply(p, { event: "unit-fetched", path, cache: "remote" });
    apply(p, { event: "unit-finished", path: "d.p", status: "ok" });
    expect(renderStatus([{ phase: "building", progress: p }])?.text).toBe("oxabl 4/4 · 75% cached");
    expect(p.fetchedFrom("remote")).toBe(3);
  });

  it("returns the messages of a unit at its unit-finished, and none at a unit-fetched with no message", () => {
    const p = new BuildProgress();
    const effects = apply(
      p,
      { event: "unit-started", path: "a.p" },
      { event: "message", path: "a.p", file: "inc/x.i", row: 3, column: 0, number: 12, text: "bad", type: "error" },
      { event: "unit-finished", path: "a.p", status: "fail" },
      { event: "unit-fetched", path: "b.p", cache: "local" },
    );
    expect(effects).toEqual([
      {
        kind: "messages",
        unit: "a.p",
        messages: [{ type: "error", file: "inc/x.i", row: 3, column: 0, number: 12, text: "bad" }],
      },
      { kind: "messages", unit: "b.p", messages: [] },
    ]);
  });

  it("returns the messages that come before a unit-fetched or a unit-up-to-date", () => {
    const p = new BuildProgress();
    const warning = (path: string) => ({ event: "message", path, file: path, row: 2, column: 1, number: 214, text: "nested", type: "warning" });
    const effects = apply(
      p,
      warning("a.p"),
      { event: "unit-up-to-date", path: "a.p" },
      warning("b.p"),
      { event: "unit-fetched", path: "b.p", cache: "remote" },
    );
    expect(effects).toEqual(
      ["a.p", "b.p"].map((unit) => ({
        kind: "messages",
        unit,
        messages: [{ type: "warning", file: unit, row: 2, column: 1, number: 214, text: "nested" }],
      })),
    );
  });

  it("names the units with messages at the summary of a complete build that names them all", () => {
    const events = (keptMessages: boolean, exit: number) => [
      { event: "build-started", rebuild: 2, units: 3, kept_messages: keptMessages },
      { event: "message", path: "a.p", file: "a.p", row: 1, column: 1, number: 214, text: "w", type: "warning" },
      { event: "unit-up-to-date", path: "a.p" },
      { event: "unit-started", path: "b.p" },
      { event: "unit-finished", path: "b.p", status: "ok" },
      { event: "summary", compiled: 1, failed: 0, fetched: 0, exit },
    ];
    expect(apply(new BuildProgress(), ...events(true, 0)).at(-1)).toEqual({ kind: "only", units: ["a.p"] });
    expect(apply(new BuildProgress(), ...events(true, 1)).at(-1)).toMatchObject({ kind: "messages", unit: "b.p" });
    expect(apply(new BuildProgress(), ...events(false, 0)).at(-1)).toMatchObject({ kind: "messages", unit: "b.p" });
  });

  it("attributes a message with no file to its unit and keeps row 0 as no position", () => {
    const p = new BuildProgress();
    const effects = apply(
      p,
      { event: "unit-started", path: "a.p" },
      { event: "message", path: "a.p", file: "", row: 0, column: 0, number: 214, text: "nested", type: "warning" },
      { event: "unit-finished", path: "a.p", status: "ok" },
    );
    expect(effects).toEqual([
      {
        kind: "messages",
        unit: "a.p",
        messages: [{ type: "warning", file: "a.p", row: 0, column: 0, number: 214, text: "nested" }],
      },
    ]);
  });
});

describe("messagePath", () => {
  it("joins a relative name under the root and keeps an absolute one", () => {
    expect(messagePath("/w/root", "src/a.p")).toBe(path.join("/w/root", "src/a.p"));
    expect(messagePath("/w/root", "/psc/dlc/src/x.i")).toBe("/psc/dlc/src/x.i");
  });

  it("names no file for a canonical form that no build resolved", () => {
    expect(messagePath("/w/root", "$DLC/src/x.i")).toBeUndefined();
    expect(messagePath("/w/root", "$LIB:acme<<a.p>>")).toBeUndefined();
  });
});

describe("MessageStore", () => {
  const msg = (file: string, text: string) => ({ type: "error" as const, file, row: 1, column: 1, number: 0, text });

  it("replaces a unit's set and reports every file it touched", () => {
    const store = new MessageStore();
    expect(store.set("a.p", [msg("a.p", "one"), msg("x.i", "two")]).sort()).toEqual(["a.p", "x.i"]);
    expect(store.set("a.p", [msg("a.p", "three")]).sort()).toEqual(["a.p", "x.i"]);
    expect(store.forFile("x.i")).toEqual([]);
    expect(store.forFile("a.p").map((m) => m.text)).toEqual(["three"]);
  });

  it("reports no file for a set equal to the stored one", () => {
    const store = new MessageStore();
    store.set("a.p", [msg("a.p", "one")]);
    expect(store.set("a.p", [msg("a.p", "one")])).toEqual([]);
    expect(store.clear("b.p")).toEqual([]);
    expect(store.set("a.p", [msg("a.p", "two")])).toEqual(["a.p"]);
  });

  it("answers forFile from the messages of that file only", () => {
    const store = new MessageStore();
    store.set("a.p", [msg("a.p", "one"), msg("x.i", "two"), msg("a.p", "three")]);
    expect(store.forFile("a.p").map((m) => m.text)).toEqual(["one", "three"]);
    expect(store.forFile("none.p")).toEqual([]);
  });

  it("keeps the messages of two units about one include", () => {
    const store = new MessageStore();
    store.set("a.p", [msg("x.i", "from a")]);
    store.set("b.p", [msg("x.i", "from b")]);
    store.clear("a.p");
    expect(store.forFile("x.i").map((m) => m.text)).toEqual(["from b"]);
  });
});

describe("renderStatus", () => {
  it("shows a failure until a success replaces it, and hides when idle", () => {
    expect(renderStatus([{ phase: "idle", last: { failed: 2 } }])).toMatchObject({
      text: "$(error) oxabl: 2 failed",
      action: "problems",
    });
    expect(renderStatus([{ phase: "idle", last: "ok" }])?.text).toBe("$(check) oxabl");
    expect(renderStatus([{ phase: "idle", last: "none" }])).toBeUndefined();
  });

  it("puts the first line of stderr in the tooltip of a warning", () => {
    expect(renderStatus([{ phase: "idle", last: { warning: "no worker command" } }])).toMatchObject({
      text: "$(warning) oxabl",
      tooltip: "no worker command",
      action: "log",
    });
  });

  it("says when another process took over", () => {
    expect(renderStatus([{ phase: "elsewhere" }])?.text).toContain("build running elsewhere");
  });
});

describe("finishedText", () => {
  it("names the units, the cache share and the time", () => {
    const p = new BuildProgress();
    apply(p, { event: "build-started", rebuild: 10, units: 12 });
    for (let i = 0; i < 8; i++) apply(p, { event: "unit-fetched", path: `${i}.p`, cache: "local" });
    apply(p, { event: "summary", compiled: 2, failed: 0, fetched: 8, exit: 0 });
    expect(finishedText(p, 72_000)).toBe(
      "oxabl build finished in 1m 12s: 10 of 12 units rebuilt, 80% from cache (8 local, 0 remote), 2 compiled",
    );
  });

  it("says so when nothing needed a build", () => {
    const p = new BuildProgress();
    apply(p, { event: "build-started", rebuild: 0, units: 12 }, { event: "summary", compiled: 0, failed: 0, fetched: 0, exit: 0 });
    expect(finishedText(p, 2_000)).toBe("oxabl build finished: 12 units up to date in 2s");
  });

  it("formats durations", () => {
    expect(formatDuration(59_400)).toBe("59s");
    expect(formatDuration(61_000)).toBe("1m 1s");
  });
});

describe("unkeyedFromReport", () => {
  const dlc = "the PROPATH entry $DLC/tty needs [workspace.sources].dlc";
  it("counts units whose plan reason or compile note says they have no key, once each", () => {
    const report = {
      units: [
        { path: "a.p", reason: `unverified: ${dlc}` },
        { path: "b.p", reason: "unkeyable: class-with-two-propaths" },
        { path: "c.p", reason: "source-changed" },
      ],
      notes: [
        `a.p: no key from what the compiler read: ${dlc}; the unit compiles at each build`,
        `d.p: no key from what the compiler read: ${dlc}; the unit compiles at each build`,
        "local: 3 sets offered, 3 stored",
      ],
    };
    expect(unkeyedFromReport(JSON.stringify(report))).toEqual({ count: 3, reason: dlc, reasonCount: 2 });
  });

  it("is undefined when every unit has a key or the report is not JSON", () => {
    expect(unkeyedFromReport(JSON.stringify({ units: [{ path: "a.p", reason: "new" }], notes: [] }))).toBeUndefined();
    expect(unkeyedFromReport("not json")).toBeUndefined();
  });

  it("tells how to finish the setup when the reason is the DLC copy", () => {
    const text = unkeyedText({ count: 2143, reason: dlc, reasonCount: 2143 });
    expect(text).toContain("2,143 units have no compile key");
    expect(text).toContain(dlc);
    expect(text).toContain("OXABL_DLC_SOURCES");
  });
});

describe("shouldWarnUnkeyed", () => {
  it("warns for a missing setting, or a tenth of the workspace, not for a few units with an unhashable PROPATH entry", () => {
    const missing = { count: 3, reason: "the PROPATH entry $DLC/tty needs [workspace.sources].dlc", reasonCount: 3 };
    const encrypted = { count: 3, reason: "encrypted-propath: cannot list the workspace: permission denied", reasonCount: 1 };
    expect(shouldWarnUnkeyed(missing, 10_300)).toBe(true);
    expect(shouldWarnUnkeyed(encrypted, 10_300)).toBe(false);
    expect(shouldWarnUnkeyed({ ...encrypted, count: 1_030 }, 10_300)).toBe(true);
  });
});

describe("the building tooltip", () => {
  it("splits this build from the workspace", () => {
    const p = new BuildProgress();
    apply(p, { event: "build-started", rebuild: 2578, units: 10300 }, { event: "unit-fetched", path: "a.p", cache: "remote" });
    const tooltip = renderStatus([{ phase: "building", progress: p, unkeyed: 3 }])?.tooltip ?? "";
    expect(tooltip).toContain("This build: 2,578 units to rebuild");
    expect(tooltip).toContain("Workspace: 10,300 units, 7,722 up to date before this build");
    expect(tooltip).toContain("3 units have no compile key");
  });

  it("says that the first build of a large project takes several minutes", () => {
    const p = new BuildProgress();
    apply(p, { event: "build-started", rebuild: 10300, units: 10300 });
    const tooltip = renderStatus([{ phase: "building", progress: p }])?.tooltip ?? "";
    expect(tooltip).toContain("First build of this project");
    expect(tooltip).toContain("10 minutes or more");
    expect(tooltip).toContain("Later builds compile only what changed");
  });

  it("keeps the usual tooltip when some units were built before, or the project is small", () => {
    for (const [rebuild, units] of [
      [2578, 10300],
      [10299, 10300],
      [3, 3],
      [0, 0],
    ]) {
      const p = new BuildProgress();
      apply(p, { event: "build-started", rebuild, units });
      const tooltip = renderStatus([{ phase: "building", progress: p }])?.tooltip ?? "";
      expect(tooltip, `${rebuild} of ${units}`).not.toContain("First build");
    }
  });

  it("keeps the first-build tooltip while units finish", () => {
    const p = new BuildProgress();
    apply(p, { event: "build-started", rebuild: 1000, units: 1000 });
    const tooltip = () => renderStatus([{ phase: "building", progress: p }])?.tooltip;
    const before = tooltip();
    apply(p, { event: "unit-fetched", path: "a.p", cache: "remote" }, { event: "unit-finished", path: "b.p", status: "ok" });
    expect(tooltip()).toBe(before);
    expect(before).toContain("First build");
  });

  it("does not change while units finish, so an open hover does not redraw", () => {
    const p = new BuildProgress();
    apply(p, { event: "build-started", rebuild: 3, units: 10 });
    const tooltip = () => renderStatus([{ phase: "building", progress: p, unkeyed: 1 }])?.tooltip;
    const before = tooltip();
    apply(
      p,
      { event: "unit-fetched", path: "a.p", cache: "remote" },
      { event: "unit-fetched", path: "b.p", cache: "local" },
      { event: "unit-finished", path: "c.p", status: "fail" },
    );
    expect(tooltip()).toBe(before);
  });
});
