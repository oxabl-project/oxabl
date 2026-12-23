import fs from "node:fs";
import path from "node:path";
import { describe, expect, it } from "vitest";

import {
  type Answer,
  type Block,
  barsByLine,
  destinationAt,
  hoversOf,
  statusAt,
  treeOf,
} from "./transactionModel";

const at = (line: number, character = 0) => ({ line, character });
const span = (from: number, to: number) => ({ start: at(from), end: at(to, 4) });

function block(kind: Block["kind"], from: number, to: number, more: Partial<Block> = {}): Block {
  return {
    kind,
    range: span(from, to),
    headRange: span(from, from),
    excludedRanges: [],
    label: `block at ${from}`,
    reason: "why.",
    inTransaction: !kind.endsWith("Scope") && kind !== "unknown",
    causeRange: null,
    parent: null,
    locks: [],
    buffer: null,
    table: null,
    ...more,
  };
}

const answer = (blocks: Block[], more: Partial<Answer> = {}): Answer => ({
  blocks,
  unknownScopes: [],
  incomplete: null,
  ...more,
});

// A main block with a buffer scope around an internal procedure, and a
// transaction block with a subtransaction inside it.
const NESTED = answer([
  block("bufferScope", 0, 20, { buffer: "customer", table: "customer", excludedRanges: [span(15, 18)] }),
  block("bufferScope", 0, 20, { buffer: "invoice", table: "invoice", excludedRanges: [span(15, 18)] }),
  block("explicit", 2, 10, { label: "DO TRANSACTION" }),
  block("subtransaction", 4, 8, { label: "FOR EACH invoice", parent: 2 }),
  block("tempTableBufferScope", 4, 8, { buffer: "tt", table: "tt", parent: 3 }),
]);

describe("barsByLine", () => {
  it("draws one bar for each level, outermost first", () => {
    const bars = barsByLine(NESTED, "all");
    expect(bars.get(0)).toEqual(["scope"]);
    expect(bars.get(2)).toEqual(["scope", "transaction"]);
    expect(bars.get(5)).toEqual(["scope", "transaction", "transaction", "tempScope"]);
  });

  it("draws nothing of a block on the lines of a routine inside it", () => {
    expect(barsByLine(NESTED, "all").get(16)).toBeUndefined();
    expect(barsByLine(NESTED, "all").get(19)).toEqual(["scope"]);
  });

  it("leaves the buffer scopes out with `transactions`, and everything out with `off`", () => {
    expect(barsByLine(NESTED, "transactions").get(5)).toEqual(["transaction", "transaction"]);
    expect(barsByLine(NESTED, "transactions").get(0)).toBeUndefined();
    expect(barsByLine(NESTED, "off").size).toBe(0);
  });

  it("marks an unknown block as unknown", () => {
    expect(barsByLine(answer([block("unknown", 1, 2)]), "all").get(1)).toEqual(["unknown"]);
  });
});

describe("statusAt", () => {
  const text = (value: Answer, line: number) => statusAt(value, at(line, 1)).text;

  it("names the outermost transaction around the cursor", () => {
    const status = statusAt(NESTED, at(5, 1));
    expect(status.text).toBe("In a transaction: DO TRANSACTION (explicit, line 3)");
    expect(status.header).toEqual(at(2));
  });

  it("says there is none outside every block, and in a routine inside one", () => {
    expect(text(NESTED, 12)).toBe("No transaction");
    const wide = answer([block("procedureWide", 0, 20, { excludedRanges: [span(15, 18)] })]);
    expect(text(wide, 16)).toBe("No transaction");
    expect(statusAt(wide, at(16)).header).toBeUndefined();
  });

  it("says unknown in a block whose transaction is not known", () => {
    expect(text(answer([block("unknown", 1, 4)]), 2)).toBe("Transaction unknown");
  });

  it("says unknown, never none, on a line no block covers in an incomplete answer", () => {
    expect(text(answer([], { incomplete: "an include did not arrive" }), 2)).toBe("Transaction unknown");
  });

  it("names an unknown block whose statements run in a transaction", () => {
    const value = answer([block("unknown", 1, 4, { inTransaction: true, label: "FOR EACH a" })]);
    expect(text(value, 2)).toBe("In a transaction: FOR EACH a (kind unknown, line 2)");
  });

  it("ends a block at its last character", () => {
    const value = answer([block("explicit", 1, 4)]);
    expect(statusAt(value, at(4, 4)).text).toContain("In a transaction");
    expect(statusAt(value, at(4, 5)).text).toBe("No transaction");
    expect(statusAt(value, at(1, 0)).text).toContain("In a transaction");
  });
});

describe("destinationAt", () => {
  const implicit = (more: Partial<Block> = {}) =>
    block("implicit", 1, 8, { headRange: span(1, 1), causeRange: span(3, 3), ...more });
  const sub = block("subtransaction", 4, 6, { causeRange: span(5, 5), parent: 0 });

  it("goes to the header of the outermost transaction, or to the update that began it", () => {
    const value = answer([implicit(), sub]);
    expect(destinationAt(value, at(5, 1), "start")).toEqual({ at: at(1) });
    expect(destinationAt(value, at(5, 1), "cause")).toEqual({ at: at(3) });
  });

  it("takes the header as the cause of an explicit transaction", () => {
    const value = answer([block("explicit", 1, 8)]);
    expect(destinationAt(value, at(5), "cause")).toEqual({ at: at(1) });
  });

  it("names the file of a cause that another file writes", () => {
    const causeFile = { uri: "file:///upd.i", range: span(7, 7) };
    const value = answer([implicit({ causeRange: null, causeFile })]);
    expect(destinationAt(value, at(5), "cause")).toEqual({ at: at(7), uri: "file:///upd.i" });
    expect(destinationAt(value, at(5), "start")).toEqual({ at: at(1) });
  });

  const message = (value: Answer, line: number, to: "start" | "cause" = "start") => {
    const found = destinationAt(value, at(line, 1), to);
    return "message" in found ? found.message : `went to ${JSON.stringify(found)}`;
  };

  it("says that there is no transaction", () => {
    expect(message(answer([implicit()]), 12)).toContain("No transaction at the cursor.");
  });

  it("says that it does not know, and never that there is none, in an incomplete answer", () => {
    expect(message(answer([], { incomplete: "an include did not arrive" }), 2)).toBe(
      "oxabl does not know whether the cursor is in a transaction: an include did not arrive.",
    );
  });

  it("does not guess a start inside a block that may have started the transaction", () => {
    const open = block("unknown", 0, 9, { reason: "Not known: why." });
    const value = answer([open, block("explicit", 2, 8, { parent: 0 })]);
    expect(message(value, 3)).toBe("oxabl does not know whether the cursor is in a transaction. Not known: why.");
    const trigger = answer([block("unknown", 0, 9, { inTransaction: true, reason: "Not known: a trigger." })]);
    expect(message(trigger, 3, "cause")).toBe(
      "oxabl does not know where the transaction at the cursor starts. Not known: a trigger.",
    );
  });

  it("does not take a subtransaction for the start when the block around it is not listed", () => {
    expect(message(answer([sub]), 5)).toContain("has no header in this file");
  });

  it("says when the statement that began it has no place", () => {
    const value = answer([implicit({ causeRange: null, causeFile: null })]);
    expect(message(value, 5, "cause")).toContain("no place for the statement");
    expect(destinationAt(value, at(5), "start")).toEqual({ at: at(1) });
  });

  it("says that an older server does not know where the statement is", () => {
    // A server of contract 12 sends no `causeFile` at all.
    const value = answer([implicit({ causeRange: null })]);
    const said = message(value, 5, "cause");
    expect(said).toContain("This oxabl server does not know");
    expect(said).not.toContain("preprocessor");
  });
});

describe("hoversOf", () => {
  it("is on the header and on the update that made the transaction, with the locks", () => {
    const value = answer([
      block("implicit", 1, 4, {
        label: "FOR EACH a",
        reason: "`CREATE a` creates a record.",
        causeRange: span(2, 2),
        locks: [{ table: "a", lock: "exclusive-lock" }],
      }),
    ]);
    const hovers = hoversOf(value, "all");
    expect(hovers.map((h) => h.range)).toEqual([span(1, 1), span(2, 2)]);
    expect(hovers[0].text).toContain("Implicit transaction block");
    expect(hovers[0].text).toContain("`CREATE a` creates a record.");
    expect(hovers[0].text).toContain("`a` `EXCLUSIVE-LOCK`");
  });

  it("names the buffer and the table of a scope, and follows the setting", () => {
    expect(hoversOf(NESTED, "all")[0].text).toContain("Buffer scope of `customer`");
    expect(hoversOf(NESTED, "transactions")).toHaveLength(2);
    expect(hoversOf(NESTED, "off")).toEqual([]);
  });
});

describe("treeOf", () => {
  it("nests each entry under its parent", () => {
    const tree = treeOf(NESTED);
    expect(tree.map((n) => n.label)).toEqual(["customer", "invoice", "DO TRANSACTION"]);
    const [inner] = tree[2].children;
    expect(inner.label).toBe("FOR EACH invoice");
    expect(inner.description).toBe("subtransaction, lines 5-9");
    expect(inner.children.map((n) => n.label)).toEqual(["tt"]);
    expect(inner.header).toEqual(at(4));
  });

  it("lists a buffer with an unknown scope, with no place to go to", () => {
    const value = answer([], {
      unknownScopes: [{ buffer: "b", table: "t", tempTable: false, reason: "Not known: why." }],
    });
    expect(treeOf(value)).toMatchObject([{ label: "b", description: "scope unknown", header: undefined }]);
  });
});

describe("the manifest", () => {
  const manifest = JSON.parse(fs.readFileSync(path.join(__dirname, "..", "package.json"), "utf8"));

  it("has the setting of the marks, `off` by default", () => {
    expect(manifest.contributes.configuration.properties["oxabl.transactionView.marks"]).toMatchObject({
      type: "string",
      enum: ["all", "transactions", "off"],
      default: "off",
    });
  });

  it("contributes the commands that go to the transaction", () => {
    const commands = manifest.contributes.commands.map((c: { command: string }) => c.command);
    expect(commands).toContain("oxabl.goToTransactionStart");
    expect(commands).toContain("oxabl.goToTransactionCause");
  });

  it("contributes the tree to the Explorer", () => {
    expect(manifest.contributes.views.explorer.map((v: { id: string }) => v.id)).toContain("oxabl.transactions");
  });
});
