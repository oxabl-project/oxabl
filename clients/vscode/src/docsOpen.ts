// What the view opens for the answer of the language server: the page of a
// keyword, a handle attribute, a class, or a member of a class. Like
// `docsService.ts`, this module has no `vscode` import, so vitest runs it
// against a stub server.

import { memberPage } from "./docsHtml";
import { type DocVersion, MEMBER_SUFFIX, bundleOf } from "./docsModel";
import type { DocsService, PageResult } from "./docsService";

/** The answer of `oxabl/docEntry`. */
export interface ServerEntry {
  kind: string;
  title: string;
  bundle: "reference" | "api-reference";
  page: string;
  member: { name: string; kind: "method" | "property" | "event" } | null;
}

export function isServerEntry(value: unknown): value is ServerEntry {
  if (typeof value !== "object" || value === null) {
    return false;
  }
  const entry = value as Record<string, unknown>;
  const member = entry.member as Record<string, unknown> | null | undefined;
  return (
    typeof entry.kind === "string" &&
    typeof entry.title === "string" &&
    (entry.bundle === "reference" || entry.bundle === "api-reference") &&
    typeof entry.page === "string" &&
    (member === null ||
      member === undefined ||
      (typeof member.name === "string" && typeof member.kind === "string" && member.kind in MEMBER_SUFFIX))
  );
}

export type Resolved =
  /** The version has no bundle for this kind of page. */
  | { kind: "no-bundle"; entry: ServerEntry }
  | { kind: "page"; bundle: string; page: string; result: PageResult; note: string | undefined };

/**
 * Fetch the page that `entry` names in `version`. For a member of a class,
 * the page of the class is read first (the person asked for the member, so
 * this is part of the request) and the member's own page is fetched from its
 * link. When the class page names no such member, the class page is shown
 * with a note.
 */
export async function resolveEntry(service: DocsService, version: DocVersion, entry: ServerEntry): Promise<Resolved> {
  const bundle = bundleOf(version, entry.bundle);
  if (bundle === undefined) {
    return { kind: "no-bundle", entry };
  }
  const classPage = await service.page(bundle, entry.page);
  if (!entry.member || classPage.kind !== "ok") {
    return { kind: "page", bundle, page: entry.page, result: classPage, note: undefined };
  }
  const found = memberPage(classPage.html, entry.member.name, entry.member.kind);
  if (found === undefined) {
    return {
      kind: "page",
      bundle,
      page: entry.page,
      result: classPage,
      note: `The page of ${entry.member.name} was not found from this page.`,
    };
  }
  const member = await service.page(bundle, found);
  if (member.kind !== "ok") {
    return { kind: "page", bundle, page: entry.page, result: classPage, note: `The page of ${entry.member.name} could not be loaded.` };
  }
  return { kind: "page", bundle, page: found, result: member, note: undefined };
}
