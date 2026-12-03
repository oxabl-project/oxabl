import { describe, expect, it } from "vitest";

import { evaluatableRange } from "./evaluatableModel";

// The text that a hover at the `|` of `line` evaluates.
function hover(line: string): string | undefined {
  const at = line.indexOf("|");
  const text = line.replace("|", "");
  const range = evaluatableRange(text, at);
  return range === undefined ? undefined : text.slice(range.start, range.end);
}

describe("evaluatableRange", () => {
  it("keeps the hyphens of an ABL name", () => {
    expect(hover("iCount = my-v|ar-name + 1.")).toBe("my-var-name");
    expect(hover("x = THIS-OBJECT:Next-Sib|ling.")).toBe("THIS-OBJECT:Next-Sibling");
    expect(hover("DISPLAY |Next-Sibling.")).toBe("Next-Sibling");
  });

  it("takes an item of an array, a field of a buffer and a member of an object", () => {
    expect(hover("x = aInt[|2].")).toBe("aInt[2]");
    expect(hover("x = ttOrder.ord|Name.")).toBe("ttOrder.ordName");
    expect(hover("x = oHolder:In|ner.")).toBe("oHolder:Inner");
  });

  it("evaluates a path up to the part that the cursor is on", () => {
    expect(hover("x = o|Holder:Inner:Memo.")).toBe("oHolder");
    expect(hover("x = oHolder:Inn|er:Memo.")).toBe("oHolder:Inner");
    expect(hover("x = oHolder:Inner:Me|mo.")).toBe("oHolder:Inner:Memo");
  });

  it("leaves the period or the colon that ends a statement out", () => {
    expect(hover("iCount = iCo|unt.")).toBe("iCount");
    expect(hover("DO WHILE iCo|unt:")).toBe("iCount");
    expect(hover("RETURN oHolder:Ta|g.")).toBe("oHolder:Tag");
  });

  it("does not evaluate a call", () => {
    expect(hover('x = oHolder:Desc|ribe("pre-").')).toBeUndefined();
    expect(hover("x = LENGT|H (cText).")).toBeUndefined();
    // The receiver and the arguments of a call are references of their own.
    expect(hover('x = o|Holder:Describe("pre-").')).toBe("oHolder");
    expect(hover("x = LENGTH (cT|ext).")).toBe("cText");
    expect(hover("x = Describe(cT|ext, 3).")).toBe("cText");
  });

  it("does not evaluate a literal, a number or a comment", () => {
    expect(hover('MESSAGE "the cou|nt".')).toBeUndefined();
    expect(hover("MESSAGE 'the cou|nt'.")).toBeUndefined();
    expect(hover('MESSAGE "a ~" cou|nt".')).toBeUndefined();
    expect(hover("x = 12|3.")).toBeUndefined();
    expect(hover("x = 1. // the cou|nt")).toBeUndefined();
    expect(hover("x = 1. /* the cou|nt */")).toBeUndefined();
    // After a closed literal or comment the text is code again.
    expect(hover('MESSAGE "text" iCo|unt.')).toBe("iCount");
    expect(hover("x = 1. /* a count */ iCo|unt.")).toBe("iCount");
  });

  it("does not evaluate where there is no name", () => {
    expect(hover("x = 1 +| 2.")).toBeUndefined();
    expect(hover("|")).toBeUndefined();
    expect(hover("   |   ")).toBeUndefined();
  });

  it("takes a name with letters outside ASCII", () => {
    expect(hover("x = prüfe|Wert.")).toBe("prüfeWert");
  });
});
