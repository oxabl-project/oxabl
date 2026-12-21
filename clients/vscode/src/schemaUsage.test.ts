import { describe, expect, it } from "vitest";

import { escapeHtml } from "./schemaModel";
import {
  type EffectUsage,
  type FieldUsage,
  type IndexUsage,
  type TableUsage,
  type UsageLocation,
  appendToPage,
  fieldUsageHtml,
  indexColumns,
  indexUsageHtml,
  serverGivesSchemaUsage,
  unknownNote,
  usageHtml,
} from "./schemaUsage";

const at = (line: number) => ({ start: { line, character: 2 }, end: { line, character: 9 } });
const loc = (uri: string, line: number): UsageLocation => ({ uri, range: at(line) });
const open = (location: UsageLocation) =>
  `command:oxabl.schema.open?${encodeURIComponent(JSON.stringify([{ uri: location.uri, range: location.range }]))}`;
const href = (location: UsageLocation) => escapeHtml(open(location));

const read: EffectUsage = {
  operation: "read",
  lock: "no-lock",
  read: "first",
  shape: "once",
  access: { kind: "index", index: "CustNum", reason: "unique-equality", tie: "none", whole: false, unknown: null },
  fields: null,
  location: loc("file:///w/main.p", 1),
  include: false,
};
const write: EffectUsage = {
  operation: "update",
  lock: "exclusive-lock",
  read: null,
  shape: "per-row",
  access: null,
  fields: { read: [], written: ["Region"], allRead: false, allWritten: false },
  location: loc("file:///w/main.p", 2),
  include: false,
};
const inInclude: EffectUsage = {
  ...read,
  lock: "share-lock",
  location: loc("file:///w/inc/rd.i", 6),
  include: true,
};
const unknownRead: EffectUsage = {
  ...read,
  access: { kind: "unknown", index: null, reason: null, tie: null, whole: false, unknown: "dynamic-field" },
  location: loc("file:///w/q.p", 4),
};

const tableUsage = (extra: Partial<TableUsage> = {}): TableUsage => ({
  schema: { revision: 1, table_count: 2, loaded: true },
  freshness: { state: { state: "ready" } },
  table: "Customer",
  units: [
    { rootUri: "file:///w/main.p", unit: "main", effects: [read, write, unknownRead] },
    { rootUri: "file:///w/inc/rd.i", unit: "procedure Recalc", effects: [inInclude] },
  ],
  unknowns: [{ rootUri: "file:///w/q.p", unit: "main", reason: "dynamic", location: loc("file:///w/q.p", 4) }],
  next: null,
  totalUnits: 2,
  ...extra,
});

const indexUsage = (extra: Partial<IndexUsage> = {}): IndexUsage => ({
  schema: { revision: 1, table_count: 2, loaded: true },
  freshness: { state: { state: "ready" } },
  table: "Customer",
  indexes: [
    { name: "CustNum", unique: true, primary: true, active: true, word: false, searches: 1, whole: 0, unused: false, useUnknown: false, redundantTo: null },
    { name: "Phone", unique: false, primary: false, active: true, word: false, searches: 0, whole: 0, unused: false, useUnknown: true, redundantTo: null },
    { name: "Region", unique: false, primary: false, active: true, word: false, searches: 2, whole: 1, unused: false, useUnknown: false, redundantTo: "CustNumRegion" },
  ],
  searches: [
    {
      rootUri: "file:///w/main.p",
      unit: "main",
      location: loc("file:///w/main.p", 1),
      access: { kind: "index", index: "CustNum", reason: "unique-equality", tie: "none", whole: false, unknown: null },
    },
  ],
  unknown: [
    {
      rootUri: "file:///w/q.p",
      unit: "main",
      location: loc("file:///w/q.p", 4),
      access: { kind: "unknown", index: null, reason: null, tie: null, whole: false, unknown: "dynamic" },
    },
  ],
  truncated: false,
  ...extra,
});

const fieldUsage = (extra: Partial<FieldUsage> = {}): FieldUsage => ({
  schema: { revision: 1, table_count: 2, loaded: true },
  freshness: { state: { state: "ready" } },
  table: "Customer",
  field: "Phone",
  rows: [
    {
      rootUri: "file:///w/main.p",
      unit: "main",
      location: loc("file:///w/main.p", 3),
      write: false,
      abbreviated: true,
      written: "Pho",
      wholeRecord: false,
      include: false,
    },
    {
      rootUri: "file:///w/copy.p",
      unit: "procedure Copy",
      location: loc("file:///w/copy.p", 9),
      write: true,
      abbreviated: false,
      written: "Phone",
      wholeRecord: true,
      include: false,
    },
  ],
  gaps: ["q.p:4: dynamic"],
  next: null,
  totalRows: 2,
  ...extra,
});

describe("serverGivesSchemaUsage", () => {
  it("is true only when initialize says experimental.schemaUsage", () => {
    expect(serverGivesSchemaUsage({ experimental: { schemaUsage: true } })).toBe(true);
    expect(serverGivesSchemaUsage({ experimental: { dfDocuments: true, schemaUsage: true } })).toBe(true);
    expect(serverGivesSchemaUsage({ experimental: { schemaUsage: false } })).toBe(false);
    expect(serverGivesSchemaUsage({ experimental: { schemaUsage: "yes" } })).toBe(false);
    expect(serverGivesSchemaUsage({ experimental: {} })).toBe(false);
    expect(serverGivesSchemaUsage({ experimental: true })).toBe(false);
    expect(serverGivesSchemaUsage({ experimental: null })).toBe(false);
    expect(serverGivesSchemaUsage({})).toBe(false);
    expect(serverGivesSchemaUsage(undefined)).toBe(false);
  });
});

describe("usageHtml", () => {
  it("groups each effect by operation and lock, with one link to its statement", () => {
    const html = usageHtml(tableUsage(), open);
    expect(html).toContain("<h2>Programs</h2>");
    expect(html).toContain("<h3>read (no-lock)</h3>");
    expect(html).toContain("<h3>read (share-lock)</h3>");
    expect(html).toContain("<h3>update</h3>");
    expect(html).toContain(`href="${href(read.location)}">main — main.p:2</a>`);
    expect(html).toContain(`href="${href(write.location)}">main — main.p:3</a>`);
    expect(html).toContain(`href="${href(inInclude.location)}">procedure Recalc — rd.i:7</a>`);
    expect(html).toContain(`href="${href(unknownRead.location)}">main — q.p:5</a>`);
    expect(html.match(/<a /g)).toHaveLength(4);
    expect(html).toContain("include");
    expect(html).toContain("(index CustNum)");
    expect(html).toContain("(dynamic-field)");
  });

  it("lists an unknown as a gap and never counts it", () => {
    const html = usageHtml(tableUsage(), open);
    expect(html).toContain("Not counted as a use or a non-use: main: dynamic (q.p:5)");
    expect(html.match(/<li>/g)).toHaveLength(4);
  });

  it("says how many of the units the page shows when there is a next page", () => {
    const units = Array.from({ length: 200 }, (_, i) => ({
      rootUri: "file:///w/main.p",
      unit: `procedure P${i}`,
      effects: [{ ...read, location: loc("file:///w/main.p", i) }],
    }));
    const html = usageHtml(tableUsage({ units, totalUnits: 512, next: "2:200" }), open);
    expect(html).toContain("showing 200 of 512 units");
    expect(html.match(/<a /g)).toHaveLength(200);
  });

  it("escapes a unit name", () => {
    const html = usageHtml(
      tableUsage({ units: [{ rootUri: "file:///w/x.p", unit: "p<script>", effects: [read] }] }),
      open,
    );
    expect(html).toContain("p&lt;script&gt;");
    expect(html).not.toContain("p<script>");
  });

  it("says when no program uses the table", () => {
    expect(usageHtml(tableUsage({ units: [], unknowns: [], totalUnits: 0 }), open)).toContain(
      "No program uses this table.",
    );
  });
});

describe("indexColumns", () => {
  it("gives the searches and the unused and redundant marks of each index", () => {
    expect(indexColumns(indexUsage())).toEqual({
      head: ["Searches", "Use"],
      rows: [
        { name: "CustNum", cells: ["1", ""] },
        { name: "Phone", cells: ["0", "use unknown"] },
        { name: "Region", cells: ["2", "redundant to CustNumRegion"] },
      ],
    });
  });

  it("marks an index unused only when the answer has no unknown search", () => {
    const usage = indexUsage({
      unknown: [],
      indexes: [
        { name: "Phone", unique: false, primary: false, active: true, word: false, searches: 0, whole: 0, unused: true, useUnknown: false, redundantTo: null },
      ],
    });
    expect(indexColumns(usage).rows).toEqual([{ name: "Phone", cells: ["0", "unused"] }]);
  });

  it("says why an unused unique or primary index is no candidate to drop", () => {
    const index = (name: string, unique: boolean, primary: boolean) => ({
      name,
      unique,
      primary,
      active: true,
      word: false,
      searches: 0,
      whole: 0,
      unused: true,
      useUnknown: false,
      redundantTo: null,
    });
    const usage = indexUsage({
      unknown: [],
      indexes: [
        index("CustNum", true, true),
        index("Email", true, false),
        index("Name", false, true),
        index("Phone", false, false),
      ],
    });
    expect(indexColumns(usage).rows).toEqual([
      { name: "CustNum", cells: ["0", "unused (unique primary index: it enforces the key and is the default order)"] },
      { name: "Email", cells: ["0", "unused (unique index: it enforces the key)"] },
      { name: "Name", cells: ["0", "unused (primary index: it is the default order)"] },
      { name: "Phone", cells: ["0", "unused"] },
    ]);
  });

  it("marks an index that no known search chose but an unknown search can have as of unknown use", () => {
    const usage = indexUsage({
      indexes: [
        { name: "Phone", unique: false, primary: false, active: true, word: false, searches: 0, whole: 0, unused: false, useUnknown: true, redundantTo: null },
        { name: "Fax", unique: false, primary: false, active: true, word: false, searches: 0, whole: 0, unused: false, useUnknown: true, redundantTo: "Phone" },
      ],
    });
    expect(indexColumns(usage).rows).toEqual([
      { name: "Phone", cells: ["0", "use unknown"] },
      { name: "Fax", cells: ["0", "use unknown, redundant to Phone"] },
    ]);
    expect(indexUsageHtml(usage, open)).not.toContain("unused");
  });

  it("does not count a search with an unknown access as a use", () => {
    const columns = indexColumns(indexUsage());
    expect(columns.rows.find((row) => row.name === "Phone")?.cells).toEqual(["0", "use unknown"]);
    const html = indexUsageHtml(indexUsage(), open);
    expect(html).toContain("Searches with no known index");
    expect(html).toContain(`href="${href(loc("file:///w/q.p", 4))}">main — q.p:5</a>`);
    expect(html).toContain("(dynamic)");
    expect(html).toContain("<h3>Searches</h3>");
    expect(html).toContain(`href="${href(loc("file:///w/main.p", 1))}">main — main.p:2</a>`);
  });

  it("has no row for an empty answer", () => {
    const empty = indexUsage({ indexes: [], searches: [], unknown: [], truncated: false });
    expect(indexColumns(empty)).toEqual({ head: ["Searches", "Use"], rows: [] });
    const html = indexUsageHtml(empty, open);
    expect(html).toContain("<tbody>\n\n</tbody>");
    expect(html).not.toContain("Searches with no known index");
  });

  it("escapes the index names and marks", () => {
    const html = indexUsageHtml(
      indexUsage({
        indexes: [
          { name: "I<x>", unique: false, primary: false, active: true, word: false, searches: 0, whole: 0, unused: true, useUnknown: false, redundantTo: "R<&" },
        ],
      }),
      open,
    );
    expect(html).toContain("I&lt;x&gt;");
    expect(html).toContain("redundant to R&lt;&amp;");
    expect(html).not.toContain("I<x>");
  });
});

describe("fieldUsageHtml", () => {
  it("lists the readers and the writers with the abbreviated and whole-record marks", () => {
    const html = fieldUsageHtml(fieldUsage(), open);
    expect(html).toContain("<h1>Customer.Phone</h1>");
    expect(html).toContain("<h2>Readers</h2>");
    expect(html).toContain("<h2>Writers</h2>");
    expect(html).toContain(`href="${href(loc("file:///w/main.p", 3))}">main — main.p:4</a>`);
    expect(html).toContain("abbreviated: Pho");
    expect(html).toContain(`href="${href(loc("file:///w/copy.p", 9))}">procedure Copy — copy.p:10</a>`);
    expect(html).toContain("whole record");
    expect(html).toContain("Not counted as a use or a non-use: q.p:4: dynamic");
  });

  it("shows no rows for a table or a field that the schema does not have", () => {
    const html = fieldUsageHtml(fieldUsage({ table: null, field: null, rows: [], gaps: [], totalRows: 0 }), open);
    expect(html).toContain("The schema has no such table.");
    expect(html).toContain("<h2>Readers</h2>");
    expect(html).toContain("None.");
    expect(html).not.toContain("Not counted");
  });

  it("escapes a unit name", () => {
    const html = fieldUsageHtml(
      fieldUsage({ rows: [{ ...fieldUsage().rows[0], unit: "p<script>" }], gaps: [] }),
      open,
    );
    expect(html).toContain("p&lt;script&gt;");
    expect(html).not.toContain("p<script>");
  });
});

describe("a place the server could not give a range for", () => {
  const gone: UsageLocation = { uri: "file:///w/gone.p", range: null };
  const unnamed: UsageLocation = { uri: null, range: null };

  it("is shown as text with no link, in the table page, the index page and the field page", () => {
    const table = tableUsage();
    table.units[0].effects[0] = { ...table.units[0].effects[0], location: gone };
    const tableHtml = usageHtml(table, open);
    expect(tableHtml).toContain("main — gone.p");
    expect(tableHtml.match(/<a /g)).toHaveLength(3);

    const field = fieldUsage();
    const rows = [{ ...field.rows[0], location: gone }, { ...field.rows[1], location: unnamed }];
    const fieldHtml = fieldUsageHtml(fieldUsage({ rows }), open);
    expect(fieldHtml).toContain("gone.p");
    expect(fieldHtml).toContain("— ?");
    expect(fieldHtml).not.toContain("gone.p</a>");
    expect(fieldHtml).not.toContain("undefined");

    const index = indexUsage();
    const searches = [{ ...index.searches[0], location: gone }];
    const indexHtml = indexUsageHtml({ ...index, searches }, open);
    expect(indexHtml).toContain("gone.p");
    expect(indexHtml).not.toContain("gone.p</a>");
  });
});

describe("unknownNote", () => {
  it("is empty for no gap and escapes the gaps", () => {
    expect(unknownNote([])).toBe("");
    expect(unknownNote(["  "])).toBe("");
    expect(unknownNote(["a < b"])).toContain("a &lt; b");
    expect(unknownNote(["a < b"])).not.toContain("a < b");
  });
});

describe("appendToPage", () => {
  it("puts a section before the end of the body and leaves an empty section out", () => {
    const page = "<html><body><h1>T</h1></body></html>";
    expect(appendToPage(page, "<section>S</section>")).toBe("<html><body><h1>T</h1><section>S</section>\n</body></html>");
    expect(appendToPage(page, "")).toBe(page);
  });
});