import { describe, expect, it } from "vitest";

import { type BuiltinMethod, isSuperMethodAnswer, planSuperMethod } from "./superMethodModel";

const place = (uri: string) => ({ uri, range: {} });

const builtin = (className: string, member: string, kind: BuiltinMethod["kind"] = "class"): BuiltinMethod => ({
  class: className,
  kind,
  member,
  signature: `METHOD ${member}() AS CHARACTER`,
  docEntry: {
    kind: "member",
    title: `${className}:${member}`,
    bundle: "reference",
    page: `${className}-class.html`,
    member: { name: member, kind: "method" },
  },
});

describe("planSuperMethod", () => {
  it("opens the one method that was found", () => {
    expect(planSuperMethod({ locations: [place("file:///a.cls")], gaps: [] })).toEqual({ action: "open" });
  });

  it("lists several methods", () => {
    expect(planSuperMethod({ locations: [place("file:///a.cls"), place("file:///b.cls")], gaps: [] })).toEqual({ action: "peek" });
  });

  it("says that a method overrides nothing only when the answer has no gap", () => {
    expect(planSuperMethod({ locations: [], gaps: [] })).toEqual({
      action: "none",
      message: { level: "info", text: "oxabl: this method does not override or implement another." },
    });
  });

  it("never turns an empty answer with a gap into 'overrides nothing'", () => {
    const plan = planSuperMethod({ locations: [], gaps: ["`app.Heir` names `app.Gone`, which oxabl cannot resolve"] });
    expect(plan.action).toBe("none");
    expect(plan.message?.level).toBe("warning");
    expect(plan.message?.text).toContain("`app.Gone`");
    expect(plan.message?.text).not.toContain("does not override");
  });

  it("says that the cursor is on no method, and never that the method overrides nothing", () => {
    const reason = "oxabl finds no method at the cursor: the name is not one that it resolves to a method of a class";
    expect(planSuperMethod({ locations: [], gaps: [], notAMethod: reason })).toEqual({
      action: "none",
      message: { level: "info", text: `${reason}.` },
    });
  });

  it("warns when a list with a method can be short", () => {
    const plan = planSuperMethod({ locations: [place("file:///a.cls")], gaps: ["one"] });
    expect(plan.action).toBe("open");
    expect(plan.message).toEqual({ level: "warning", text: "oxabl: the super method found. The list can be short: one." });
  });
});

describe("planSuperMethod with built-in methods", () => {
  const toString = builtin("Progress.Lang.Object", "ToString");

  it("opens the documentation at the member when the one match is a built-in method", () => {
    expect(planSuperMethod({ locations: [], builtins: [toString], gaps: [] })).toEqual({
      action: "docs",
      message: {
        level: "info",
        text: "oxabl: overrides or implements METHOD ToString() AS CHARACTER of the built-in class Progress.Lang.Object.",
      },
    });
  });

  it("keeps a gap beside the one built-in method and warns", () => {
    const plan = planSuperMethod({ locations: [], builtins: [toString], gaps: ["`app.Gone` cannot be resolved"] });
    expect(plan.action).toBe("docs");
    expect(plan.message?.level).toBe("warning");
    expect(plan.message?.text).toContain("`app.Gone`");
  });

  it("never says that a method overrides nothing when it overrides a built-in method", () => {
    const plan = planSuperMethod({ locations: [], builtins: [toString], gaps: [] });
    expect(plan.message?.text).not.toContain("does not override");
  });

  it("opens the location and offers the documentation when there is a location and a built-in method", () => {
    const plan = planSuperMethod({ locations: [place("file:///a.cls")], builtins: [toString], gaps: [] });
    expect(plan.action).toBe("open");
    expect(plan.message).toEqual({
      level: "info",
      text: "oxabl: also overrides or implements METHOD ToString() AS CHARACTER of the built-in class Progress.Lang.Object.",
      offer: [toString],
    });
  });

  it("peeks several locations and still offers the documentation", () => {
    const plan = planSuperMethod({
      locations: [place("file:///a.cls"), place("file:///b.cls")],
      builtins: [toString],
      gaps: [],
    });
    expect(plan.action).toBe("peek");
    expect(plan.message?.offer).toEqual([toString]);
  });

  it("names every built-in method and offers each when there is no location and several", () => {
    const getMessage = builtin("Progress.Lang.ProError", "GetMessage");
    const fromInterface = builtin("Progress.Lang.Error", "GetMessage", "interface");
    const plan = planSuperMethod({ locations: [], builtins: [getMessage, fromInterface], gaps: [] });
    expect(plan.action).toBe("none");
    expect(plan.message?.offer).toEqual([getMessage, fromInterface]);
    expect(plan.message?.text).toContain("built-in class Progress.Lang.ProError");
    expect(plan.message?.text).toContain("built-in interface Progress.Lang.Error");
  });

  it("says nothing of built-in methods when the server sends none", () => {
    expect(planSuperMethod({ locations: [place("file:///a.cls")], builtins: [], gaps: [] })).toEqual({ action: "open" });
  });

  it("shows the reason before the built-in methods when the cursor is on no method", () => {
    const plan = planSuperMethod({ locations: [], builtins: [toString], gaps: [], notAMethod: "no method" });
    expect(plan).toEqual({ action: "none", message: { level: "info", text: "no method." } });
  });
});

describe("isSuperMethodAnswer", () => {
  it("accepts the answer of the server", () => {
    expect(isSuperMethodAnswer({ locations: [], gaps: [] })).toBe(true);
    expect(isSuperMethodAnswer({ locations: [], gaps: [], notAMethod: "no method" })).toBe(true);
    expect(isSuperMethodAnswer({ locations: [], gaps: [], builtins: [builtin("Progress.Lang.Object", "ToString")] })).toBe(true);
  });

  it("refuses a built-in method that the view cannot open", () => {
    const good = builtin("Progress.Lang.Object", "ToString");
    expect(isSuperMethodAnswer({ locations: [], gaps: [], builtins: "none" })).toBe(false);
    expect(isSuperMethodAnswer({ locations: [], gaps: [], builtins: [{ ...good, docEntry: null }] })).toBe(false);
    expect(isSuperMethodAnswer({ locations: [], gaps: [], builtins: [{ ...good, kind: "struct" }] })).toBe(false);
    expect(isSuperMethodAnswer({ locations: [], gaps: [], builtins: [{ ...good, signature: 3 }] })).toBe(false);
  });

  it("refuses what is not an answer", () => {
    expect(isSuperMethodAnswer(null)).toBe(false);
    expect(isSuperMethodAnswer([])).toBe(false);
    expect(isSuperMethodAnswer({ locations: [] })).toBe(false);
    expect(isSuperMethodAnswer({ locations: [], gaps: [1] })).toBe(false);
    expect(isSuperMethodAnswer({ locations: [], gaps: [], notAMethod: 3 })).toBe(false);
  });
});
