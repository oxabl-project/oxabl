import { describe, expect, it } from "vitest";

import { type CompileAnswer, type CompilerMessage, countsOf, isCompileAnswer, messageText, messagesByFile, plan, viewName } from "./compileViewModel";

const at = { line: 0, character: 0 };
const message = (over: Partial<CompilerMessage> = {}): CompilerMessage => ({
  severity: "error",
  number: 1234,
  file: "src/a.p",
  uri: "file:///w/src/a.p",
  range: { start: at, end: at },
  message: "boom",
  ...over,
});
const answer = (over: Partial<CompileAnswer> = {}): CompileAnswer => ({
  unit: "src/a.p",
  view: "listing",
  ok: true,
  text: "listing\n",
  messages: [],
  links: [],
  notes: [],
  ...over,
});

describe("viewName", () => {
  it("names the view after the file and the view, with the suffix of its language", () => {
    expect(viewName("src/a.p", "listing")).toBe("a.p (listing).lst");
    expect(viewName("a.p", "xref-xml")).toBe("a.p (xref-xml).xref.xml");
  });

  it("takes the name after a backslash too, as a Windows path has", () => {
    expect(viewName("C:\\proj\\src\\a.p", "listing")).toBe("a.p (listing).lst");
    expect(viewName("src\\sub/a.p", "listing")).toBe("a.p (listing).lst");
  });
});

describe("messagesByFile", () => {
  it("groups the messages by the file they are in, and a message with no URI goes to the fallback", () => {
    const grouped = messagesByFile(
      answer({
        messages: [message(), message({ uri: "file:///w/src/inc.i", file: "src/inc.i" }), message({ uri: null, file: "/odd" }), message()],
      }),
      "file:///w/src/a.p",
    );
    expect([...grouped.keys()]).toEqual(["file:///w/src/a.p", "file:///w/src/inc.i"]);
    expect(grouped.get("file:///w/src/a.p")?.length).toBe(3);
  });
});

describe("countsOf and messageText", () => {
  it("counts each kind and spells the plural", () => {
    expect(countsOf([message(), message({ severity: "warning" })])).toBe("1 error, 1 warning");
    expect(countsOf([message(), message()])).toBe("2 errors, 0 warnings");
  });

  it("shows the number of the compiler only when it has one", () => {
    expect(messageText(message())).toBe("boom (1234)");
    expect(messageText(message({ number: 0 }))).toBe("boom");
  });
});

describe("plan", () => {
  it("opens a clean view and says nothing", () => {
    expect(plan(answer(), "listing")).toEqual({ open: true, warnings: [] });
  });

  it("opens a view of a compile with errors and says that it may be incomplete", () => {
    const result = plan(answer({ ok: false, messages: [message()] }), "listing");
    expect(result.open).toBe(true);
    expect(result.warnings[0]).toContain("compile errors (1 error, 0 warnings)");
  });

  it("never opens an empty view: a compile that wrote no output says why", () => {
    const result = plan(answer({ ok: false, text: null, messages: [message()] }), "xref");
    expect(result.open).toBe(false);
    expect(result.warnings).toEqual(["the compiler wrote no xref for src/a.p: boom"]);
  });

  it("keeps the notes of the server", () => {
    expect(plan(answer({ notes: ["not on the PROPATH"] }), "listing").warnings).toEqual(["not on the PROPATH"]);
  });
});

describe("isCompileAnswer", () => {
  it("accepts an answer and refuses what a server without the request or a broken one gives", () => {
    expect(isCompileAnswer(answer())).toBe(true);
    expect(isCompileAnswer(answer({ text: null }))).toBe(true);
    for (const bad of [null, undefined, "x", {}, { ...answer(), messages: null }, { ...answer(), ok: "yes" }, { ...answer(), text: 3 }]) {
      expect(isCompileAnswer(bad)).toBe(false);
    }
  });
});
