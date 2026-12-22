// The answers of `oxabl/tableUsage`, `oxabl/fieldUsage` and `oxabl/indexUsage`,
// and the HTML of the usage sections of the ABL Schema view. No `vscode` import:
// the logic is tested on its own (schemaUsage.test.ts).

import { type Range, escapeHtml } from "./schemaModel";

/**
 * A place in a file, as the language server renders it. A file that the pass
 * read and that cannot be read when the answer is made has no range (and a
 * path that has no URI has none either): such a place is shown as text only.
 */
export interface UsageLocation {
  uri: string | null;
  range: Range | null;
}

/** The table a usage request asks about; `database` chooses it among two or more, and is absent with one. */
export const usageSubject = (table: string, database?: string): { table: string; database?: string } =>
  database ? { table, database } : { table };

/** Which schema the answer read. */
export interface SchemaIdentity {
  revision: number;
  table_count: number;
  loaded: boolean;
}

/** The freshness of the workspace pass, as the daemon reports it. */
export interface Freshness {
  state: { state: string };
}

export interface AccessUsage {
  /** `index`, `table-scan`, `rowid` or `unknown`. */
  kind: string;
  index: string | null;
  reason: string | null;
  tie: string | null;
  whole: boolean;
  unknown: string | null;
}

export interface FieldSetUsage {
  read: string[];
  written: string[];
  allRead: boolean;
  allWritten: boolean;
  /** The fields an `EXCEPT` list leaves out of `allWritten`. */
  except?: string[];
}

export interface EffectUsage {
  operation: string;
  lock: string | null;
  read: string | null;
  shape: string;
  access: AccessUsage | null;
  fields: FieldSetUsage | null;
  location: UsageLocation;
  /** The statement is in an include file. */
  include: boolean;
}

export interface UnitUsage {
  rootUri: string;
  /** `main`, `procedure Recalc`, and so on. */
  unit: string;
  effects: EffectUsage[];
}

export interface UsageUnknown {
  rootUri: string;
  unit: string | null;
  reason: string;
  location: UsageLocation | null;
}

/** The answer of `oxabl/tableUsage`. */
export interface TableUsage {
  schema: SchemaIdentity;
  freshness: Freshness;
  table: string | null;
  units: UnitUsage[];
  unknowns: UsageUnknown[];
  next: string | null;
  totalUnits: number;
}

export interface FieldUseRow {
  rootUri: string;
  unit: string;
  location: UsageLocation;
  write: boolean;
  abbreviated: boolean;
  written: string;
  wholeRecord: boolean;
  include: boolean;
}

/** The answer of `oxabl/fieldUsage`. */
export interface FieldUsage {
  schema: SchemaIdentity;
  freshness: Freshness;
  table: string | null;
  field: string | null;
  rows: FieldUseRow[];
  gaps: string[];
  next: string | null;
  totalRows: number;
}

export interface IndexUsageRow {
  name: string;
  unique: boolean;
  primary: boolean;
  active: boolean;
  word: boolean;
  searches: number;
  whole: number;
  /** No search chose it, with every search of the workspace known. */
  unused: boolean;
  /** No known search chose it, but an unknown search or a gap can have. */
  useUnknown: boolean;
  redundantTo: string | null;
}

export interface SearchUsage {
  rootUri: string;
  unit: string;
  location: UsageLocation;
  access: AccessUsage;
}

/** The answer of `oxabl/indexUsage`. */
export interface IndexUsage {
  schema: SchemaIdentity;
  freshness: Freshness;
  table: string | null;
  indexes: IndexUsageRow[];
  searches: SearchUsage[];
  unknown: SearchUsage[];
  truncated: boolean;
}

/**
 * Whether the server says in `initialize` that it answers the usage requests.
 * An older server has no such requests: the sections are not shown.
 */
export function serverGivesSchemaUsage(capabilities: { experimental?: unknown } | undefined): boolean {
  const experimental = capabilities?.experimental;
  return (
    typeof experimental === "object" &&
    experimental !== null &&
    (experimental as { schemaUsage?: unknown }).schemaUsage === true
  );
}

/** `main.p` from `file:///w/main.p`, with an escaped name decoded. */
const fileName = (uri: string): string => {
  const path = uri.split(/[?#]/)[0];
  const name = path.slice(path.lastIndexOf("/") + 1);
  try {
    return decodeURIComponent(name);
  } catch {
    return name;
  }
};

/** `main.p:12` for a place: the file name and the 1-based line, as far as known. */
export const placeText = (location: UsageLocation): string => {
  if (location.uri === null) {
    return "?";
  }
  const name = fileName(location.uri);
  return location.range ? `${name}:${location.range.start.line + 1}` : name;
};

/** A link to a place that can be opened; the plain text of one that cannot. */
const link = (location: UsageLocation, text: string, open: (location: UsageLocation) => string): string =>
  location.uri === null || location.range === null
    ? escapeHtml(text)
    : `<a href="${escapeHtml(open(location))}">${escapeHtml(text)}</a>`;

const accessText = (access: AccessUsage | null): string => {
  if (!access) {
    return "";
  }
  if (access.kind === "index" && access.index) {
    return ` (index ${access.index})`;
  }
  if (access.kind === "unknown") {
    return ` (${access.unknown ?? access.reason ?? "unknown"})`;
  }
  return ` (${access.kind})`;
};

const groupTitle = (effect: EffectUsage): string => {
  const operation = effect.operation.toLowerCase();
  if (operation !== "read") {
    return operation;
  }
  const lock = effect.lock?.trim();
  return lock ? `read (${lock})` : "read";
};

const groupRank = (title: string): number => {
  if (title === "read" || title.startsWith("read (")) return 0;
  if (title === "create") return 1;
  if (title === "update") return 2;
  if (title === "delete") return 3;
  return 4;
};

/**
 * A note about what the answer could not count, so a gap is never read as a
 * use or as a non-use. Empty for no gap.
 */
export function unknownNote(lines: string[]): string {
  const notes = lines.map((line) => line.trim()).filter((line) => line !== "");
  if (notes.length === 0) {
    return "";
  }
  return `<p class="note">Not counted as a use or a non-use: ${notes.map(escapeHtml).join("; ")}</p>`;
}

/**
 * The "Programs" section: the effects of a table, grouped by operation (reads
 * by their lock), each row `unit — file:line` and linked to the statement.
 */
export function usageHtml(table: TableUsage, open: (location: UsageLocation) => string): string {
  const groups = new Map<string, { unit: string; effect: EffectUsage }[]>();
  for (const unit of table.units) {
    for (const effect of unit.effects) {
      const title = groupTitle(effect);
      const rows = groups.get(title) ?? [];
      rows.push({ unit: unit.unit, effect });
      groups.set(title, rows);
    }
  }
  const sections = [...groups.entries()]
    .sort(([a], [b]) => groupRank(a) - groupRank(b) || a.localeCompare(b))
    .map(([title, rows]) => {
      const items = rows
        .map(({ unit, effect }) => {
          const marks = [effect.include ? "include" : "", accessText(effect.access).trim()].filter(Boolean);
          const suffix = marks.length ? ` <span class="mark">${escapeHtml(marks.join(", "))}</span>` : "";
          return `<li>${link(effect.location, `${unit} — ${placeText(effect.location)}`, open)}${suffix}</li>`;
        })
        .join("\n");
      return `<h3>${escapeHtml(title)}</h3>\n<ul>\n${items}\n</ul>`;
    });
  const unknowns = table.unknowns.map((unknown) => {
    const who = unknown.unit ?? "the file";
    const where = unknown.location ? ` (${placeText(unknown.location)})` : "";
    return `${who}: ${unknown.reason}${where}`;
  });
  const body = sections.length ? sections.join("\n") : "<p>No program uses this table.</p>";
  const more = table.next
    ? `<p class="note">showing ${table.units.length} of ${table.totalUnits} units</p>`
    : "";
  return `<section class="usage">\n<h2>Programs</h2>\n${body}\n${unknownNote(unknowns)}${more}\n</section>`;
}

/** The extra columns of the indexes table: the searches and the marks. */
export interface IndexColumns {
  /** The header cells after the index name. */
  head: string[];
  /** One row for each index: its name and the cells after it. */
  rows: { name: string; cells: string[] }[];
}

/**
 * Why an unused unique or primary index is no candidate to drop, in the words
 * of the text report of `oxabl effects --index-report`.
 */
const keyNote = (index: { unique: boolean; primary: boolean }): string | null => {
  if (index.unique && index.primary) {
    return "unique primary index: it enforces the key and is the default order";
  }
  if (index.unique) {
    return "unique index: it enforces the key";
  }
  return index.primary ? "primary index: it is the default order" : null;
};

/**
 * The columns that the index-use table adds to the indexes: how many known
 * searches chose each index, and whether it is unused, of unknown use or
 * redundant. A search with an unknown access is not a use and is not counted
 * here, and it is no proof of a non-use: an index that no known search chose is
 * "unused" only when no unknown search and no gap can have chosen it.
 */
export function indexColumns(usage: IndexUsage): IndexColumns {
  return {
    head: ["Searches", "Use"],
    rows: usage.indexes.map((index) => {
      const marks: string[] = [];
      if (index.unused) {
        const note = keyNote(index);
        marks.push(note ? `unused (${note})` : "unused");
      } else if (index.useUnknown) {
        marks.push("use unknown");
      }
      if (index.redundantTo) {
        marks.push(`redundant to ${index.redundantTo}`);
      }
      return { name: index.name, cells: [String(index.searches), marks.join(", ")] };
    }),
  };
}

const searchItem = (search: SearchUsage, open: (location: UsageLocation) => string): string =>
  `<li>${link(search.location, `${search.unit} — ${placeText(search.location)}`, open)}${escapeHtml(
    accessText(search.access),
  )}</li>`;

/** The index-use section: each index, its searches, and the searches with no known index. */
export function indexUsageHtml(usage: IndexUsage, open: (location: UsageLocation) => string): string {
  const { head, rows } = indexColumns(usage);
  const body = rows
    .map(
      (row) =>
        `<tr><td>${escapeHtml(row.name)}</td>${row.cells.map((text) => `<td>${escapeHtml(text)}</td>`).join("")}</tr>`,
    )
    .join("\n");
  const searches = usage.searches.length
    ? `<h3>Searches</h3>\n<ul>\n${usage.searches.map((search) => searchItem(search, open)).join("\n")}\n</ul>`
    : "";
  const unknown = usage.unknown.length
    ? `<h3>Searches with no known index</h3>\n<ul>\n${usage.unknown
        .map((search) => searchItem(search, open))
        .join("\n")}\n</ul>`
    : "";
  const truncated = usage.truncated ? `<p class="note">The search list is cut.</p>` : "";
  return `<section class="index-usage">\n<h2>Index use</h2>\n<table class="index-usage">\n<thead><tr><th>Index</th>${head
    .map((title) => `<th>${escapeHtml(title)}</th>`)
    .join("")}</tr></thead>\n<tbody>\n${body}\n</tbody>\n</table>\n${searches}${unknown}${truncated}\n</section>`;
}

const page = (title: string, body: string): string => `<!DOCTYPE html>
<html lang="en">
<head>
<meta charset="UTF-8">
<meta http-equiv="Content-Security-Policy" content="default-src 'none'; style-src 'unsafe-inline';">
<title>${escapeHtml(title)}</title>
<style>
body { font-family: var(--vscode-font-family); font-size: var(--vscode-font-size); color: var(--vscode-foreground); }
table { border-collapse: collapse; margin-bottom: 1.5em; }
th, td { text-align: left; padding: 2px 10px 2px 0; vertical-align: top; }
thead th { border-bottom: 1px solid var(--vscode-panel-border); }
.note { color: var(--vscode-editorWarning-foreground); }
.mark { color: var(--vscode-descriptionForeground); }
</style>
</head>
<body>
${body}
</body>
</html>
`;

/** The page of `oxabl/fieldUsage`: the readers and the writers of one field. */
export function fieldUsageHtml(answer: FieldUsage, open: (location: UsageLocation) => string): string {
  const title = `${answer.table ?? "?"}.${answer.field ?? "?"}`;
  const row = (use: FieldUseRow): string => {
    const marks: string[] = [];
    if (use.abbreviated) {
      marks.push(`abbreviated: ${use.written}`);
    }
    if (use.wholeRecord) {
      marks.push("whole record");
    }
    if (use.include) {
      marks.push("include");
    }
    const suffix = marks.length ? ` <span class="mark">${escapeHtml(marks.join(", "))}</span>` : "";
    return `<li>${link(use.location, `${use.unit} — ${placeText(use.location)}`, open)}${suffix}</li>`;
  };
  const section = (heading: string, rows: FieldUseRow[]): string => {
    const body = rows.length ? `<ul>\n${rows.map(row).join("\n")}\n</ul>` : "<p>None.</p>";
    return `<h2>${heading}</h2>\n${body}`;
  };
  const readers = answer.rows.filter((use) => !use.write);
  const writers = answer.rows.filter((use) => use.write);
  const more = answer.next ? `<p class="note">showing ${answer.rows.length} of ${answer.totalRows} rows</p>` : "";
  const missing =
    answer.table === null
      ? `<p class="note">The schema has no such table.</p>`
      : answer.field === null
        ? `<p class="note">The table has no such field.</p>`
        : "";
  return page(
    title,
    `<h1>${escapeHtml(title)}</h1>\n${missing}${section("Readers", readers)}\n${section("Writers", writers)}\n${unknownNote(
      answer.gaps,
    )}${more}`,
  );
}

/** Put `section` before the end of the body of a page made by `tableHtml`. */
export function appendToPage(pageHtml: string, section: string): string {
  if (!section) {
    return pageHtml;
  }
  return pageHtml.replace("</body>", `${section}\n</body>`);
}