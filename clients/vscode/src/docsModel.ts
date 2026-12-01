// The model of the documentation view: which bundle holds a version, the shape
// of a table of contents, and the names of pages. Like `config.ts`, this
// module has no `vscode` import, so vitest tests it without an extension host.
//
// The view never ships a page. It asks the Progress documentation API for a
// page or a table of contents when a person opens one, and keeps the answer
// on the person's machine (`docsCache.ts`).

/** The host of the API. A test or a mirror sets another base (`docsService.ts`). */
export const DOCS_ORIGIN = "https://docs-be.progress.com";

/** One OpenEdge version of the documentation, with the bundles that hold it. */
export interface DocVersion {
  /** The value of the setting `oxabl.docs.version`. */
  id: string;
  label: string;
  major: number;
  minor: number;
  /** The ABL Reference. */
  reference: string;
  /** The API reference of the `OpenEdge.*` classes, when the version has one. */
  api: string | undefined;
}

/** The versions that have a bundle, oldest first. */
export const DOC_VERSIONS: readonly DocVersion[] = [
  { id: "12.2", label: "OpenEdge 12.2", major: 12, minor: 2, reference: "openedge-abl-reference-122", api: undefined },
  {
    id: "12.8",
    label: "OpenEdge 12.8",
    major: 12,
    minor: 8,
    reference: "openedge-abl-reference-128",
    api: "openedge-abl-api-reference-128",
  },
  {
    id: "13",
    label: "OpenEdge 13 (latest)",
    major: 13,
    minor: 0,
    reference: "abl-reference",
    api: "openedge-abl-api-reference",
  },
];

export const LATEST_VERSION: DocVersion = DOC_VERSIONS[DOC_VERSIONS.length - 1];

/** `12.8` or `12.8.1` as `[12, 8]`; anything else is `undefined`. */
export function parseProversion(text: string): [number, number] | undefined {
  const m = /^\s*(\d{1,2})\.(\d{1,2})(?:\.\d+)?\s*$/.exec(text);
  return m ? [Number(m[1]), Number(m[2])] : undefined;
}

/** The version that a setting names, or `undefined` for `auto` and for a value that is no version. */
export function versionById(id: string): DocVersion | undefined {
  return DOC_VERSIONS.find((v) => v.id === id);
}

export interface VersionChoice {
  version: DocVersion;
  /** Why the version is not the exact one, when it is not. */
  note: string | undefined;
}

/**
 * The version to open. `setting` is `oxabl.docs.version`: a version id, or
 * `auto` to follow `proversion` (the `PROVERSION` of the project). A project
 * version with no bundle of its own gets the newest bundle at or below it, or
 * the oldest bundle when it is older than all of them. With no `PROVERSION`,
 * the latest bundle is shown, with a note.
 */
export function chooseVersion(proversion: string | undefined, setting: string): VersionChoice {
  const named = versionById(setting);
  if (named) {
    return { version: named, note: undefined };
  }
  if (proversion === undefined) {
    return { version: LATEST_VERSION, note: "No PROVERSION is set in oxabl.toml, so this is the latest documentation." };
  }
  const parsed = parseProversion(proversion);
  if (!parsed) {
    return { version: LATEST_VERSION, note: `PROVERSION "${proversion}" is not a version, so this is the latest documentation.` };
  }
  const [major, minor] = parsed;
  const atOrBelow = DOC_VERSIONS.filter((v) => v.major < major || (v.major === major && v.minor <= minor));
  const exact = atOrBelow.find((v) => v.major === major && v.minor === minor);
  if (exact || (major === 13 && atOrBelow.length > 0)) {
    // Every 13.x release is served by the newest bundle.
    return { version: atOrBelow[atOrBelow.length - 1], note: undefined };
  }
  const chosen = atOrBelow.length > 0 ? atOrBelow[atOrBelow.length - 1] : DOC_VERSIONS[0];
  return { version: chosen, note: `There is no documentation bundle for OpenEdge ${major}.${minor}; this is the nearest one.` };
}

/** The other versions, nearest to `from` first. */
export function nearestVersions(from: DocVersion): DocVersion[] {
  const distance = (v: DocVersion) => Math.abs(v.major * 100 + v.minor - (from.major * 100 + from.minor));
  return DOC_VERSIONS.filter((v) => v.id !== from.id).sort((a, b) => distance(a) - distance(b));
}

/** The bundle of `version` that holds a page of `kind`, when it has one. */
export function bundleOf(version: DocVersion, kind: "reference" | "api-reference"): string | undefined {
  return kind === "api-reference" ? version.api : version.reference;
}

/** The kind of page that `bundle` holds. */
export function kindOfBundle(bundle: string): "reference" | "api-reference" {
  return DOC_VERSIONS.some((v) => v.api === bundle) ? "api-reference" : "reference";
}

/** The version that owns `bundle`. */
export function versionOfBundle(bundle: string): DocVersion | undefined {
  return DOC_VERSIONS.find((v) => v.reference === bundle || v.api === bundle);
}

/** A name that is safe to put in a URL path and in a file name: no separator and no control character. */
const BUNDLE_NAME = /^[A-Za-z0-9][A-Za-z0-9._-]{0,100}$/;
const PAGE_NAME = /^[^/\\?#\s<>"'\u0000-\u001f%][^/\\?#\s<>"'\u0000-\u001f]{0,250}\.html$/;

export function isBundleName(name: string): boolean {
  return BUNDLE_NAME.test(name);
}

export function isPageName(name: string): boolean {
  return PAGE_NAME.test(name) && !name.startsWith(".");
}

/** A place in the documentation. */
export interface PageRef {
  bundle: string;
  page: string;
  anchor: string | undefined;
}

/**
 * The bundle, the page and the anchor of a documentation URL
 * (`<host>/bundle/<bundle>/page/<page>[#anchor]`), or `undefined` when the
 * URL has another shape. The host is not read: the view asks its own API base.
 */
export function pageRefOf(url: string): PageRef | undefined {
  let parsed: URL;
  try {
    parsed = new URL(url);
  } catch {
    return undefined;
  }
  const m = /^\/bundle\/([^/]+)\/page\/([^/]+)$/.exec(parsed.pathname);
  if (!m) {
    return undefined;
  }
  let page: string;
  try {
    page = decodeURIComponent(m[2]);
  } catch {
    return undefined;
  }
  if (!isBundleName(m[1]) || !isPageName(page)) {
    return undefined;
  }
  const anchor = parsed.hash.length > 1 ? decodeFragment(parsed.hash.slice(1)) : undefined;
  return { bundle: m[1], page, anchor };
}

function decodeFragment(text: string): string | undefined {
  try {
    const anchor = decodeURIComponent(text);
    return /^[A-Za-z0-9_.:-]{1,200}$/.test(anchor) ? anchor : undefined;
  } catch {
    return undefined;
  }
}

/** The public page of a place, which the browser shows. */
export function websiteUrl(ref: { bundle: string; page: string }): string {
  return `https://docs.progress.com/bundle/${ref.bundle}/page/${encodeURIComponent(ref.page)}`;
}

/** One node of a table of contents. */
export interface TocNode {
  title: string;
  /** The page file name, when the node has a page. */
  page: string | undefined;
  children: TocNode[];
}

const MAX_TOC_NODES = 300_000;
const MAX_TOC_DEPTH = 40;
const MAX_TITLE = 500;

export class DocsError extends Error {}

/**
 * The table of contents of a bundle from the JSON of the API: an array of
 * `{ title, url, childEntries }`. Throws on any other shape, so a damaged
 * answer gives no tree instead of a wrong one. A node whose URL names no
 * page keeps its title and has no page.
 */
export function parseToc(json: unknown): TocNode[] {
  if (!Array.isArray(json)) {
    throw new DocsError("the table of contents is not a list");
  }
  let count = 0;
  const read = (entries: unknown[], depth: number): TocNode[] => {
    if (depth > MAX_TOC_DEPTH) {
      throw new DocsError("the table of contents is nested too deep");
    }
    return entries.map((entry) => {
      if (typeof entry !== "object" || entry === null) {
        throw new DocsError("the table of contents has an entry that is not an object");
      }
      if (++count > MAX_TOC_NODES) {
        throw new DocsError("the table of contents is too large");
      }
      const { title, url, childEntries } = entry as { title?: unknown; url?: unknown; childEntries?: unknown };
      if (typeof title !== "string") {
        throw new DocsError("the table of contents has an entry with no title");
      }
      const children = childEntries === undefined || childEntries === null ? [] : childEntries;
      if (!Array.isArray(children)) {
        throw new DocsError("the table of contents has an entry whose children are not a list");
      }
      return {
        title: title.slice(0, MAX_TITLE),
        page: typeof url === "string" ? pageRefOf(url)?.page : undefined,
        children: read(children, depth + 1),
      };
    });
  };
  return read(json, 0);
}

/**
 * `json` as a table of contents when it has the shape that `parseToc` makes
 * (a title, an optional page, a list of children) inside the same limits, and
 * `undefined` otherwise. The cache is read through it: a file that was
 * damaged or written by another version is a miss.
 */
export function validToc(json: unknown): TocNode[] | undefined {
  let count = 0;
  const check = (nodes: unknown, depth: number): boolean => {
    if (!Array.isArray(nodes) || depth > MAX_TOC_DEPTH) {
      return false;
    }
    return nodes.every((node: unknown) => {
      if (typeof node !== "object" || node === null || ++count > MAX_TOC_NODES) {
        return false;
      }
      const { title, page, children } = node as { title?: unknown; page?: unknown; children?: unknown };
      return typeof title === "string" && (page === undefined || typeof page === "string") && check(children, depth + 1);
    });
  };
  return check(json, 0) ? (json as TocNode[]) : undefined;
}

/** An entry of the flat list that the search reads. */
export interface TocEntry {
  title: string;
  bundle: string;
  page: string;
  /** The titles of the ancestors, from the root. */
  path: string[];
}

/** Every node of `bundle` that has a page, in tree order. */
export function flattenToc(nodes: TocNode[], bundle: string): TocEntry[] {
  const entries: TocEntry[] = [];
  const walk = (list: TocNode[], path: string[]): void => {
    for (const node of list) {
      if (node.page !== undefined) {
        entries.push({ title: node.title, bundle, page: node.page, path });
      }
      if (node.children.length > 0) {
        walk(node.children, [...path, node.title]);
      }
    }
  };
  walk(nodes, []);
  return entries;
}

/**
 * The number of a compiler message in `text`: `12886`, `(12886)` or a line
 * that ends in `(12886)`. `undefined` when there is none.
 */
export function messageNumberOf(text: string): number | undefined {
  const m = /^\s*\(?(\d{1,6})\)?\s*$/.exec(text) ?? /\((\d{1,6})\)\s*$/.exec(text);
  return m ? Number(m[1]) : undefined;
}

/** The kind of a member that the language server names, and the suffix of its page. */
export const MEMBER_SUFFIX: Record<string, string> = {
  method: "-method",
  property: "-property",
  event: "-event",
};
