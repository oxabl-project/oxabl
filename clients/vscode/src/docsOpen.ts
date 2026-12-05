// What the view opens for the answer of the language server: the page of a
// keyword, a handle attribute, a class, or a member of a class. Like
// `docsService.ts`, this module has no `vscode` import, so vitest runs it
// against a stub server.

import { type Action, memberPage } from "./docsHtml";
import { type DocVersion, MEMBER_SUFFIX, bundleOf, nearestVersions, websiteUrl } from "./docsModel";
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
      (typeof member.name === "string" && typeof member.kind === "string" && Object.hasOwn(MEMBER_SUFFIX, member.kind)))
  );
}

/**
 * The hidden command that opens the page of an `oxabl/docEntry` answer. Other commands of the extension run it
 * (go to super method does, for a built-in method), so the name is defined once, here.
 */
export const OPEN_ENTRY_COMMAND = "oxabl.docs.openEntry";

/** The entry that a caller of `OPEN_ENTRY_COMMAND` passed, or `undefined` when the argument is not an entry. */
export function entryOfArgument(value: unknown): ServerEntry | undefined {
  return isServerEntry(value) ? value : undefined;
}

export type Resolved =
  /** The version has no bundle for this kind of page. */
  | { kind: "no-bundle"; entry: ServerEntry; offers: Action[] }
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
    const offers = offerActions({ bundle: version.reference, page: entry.page }, version, entry.bundle);
    return { kind: "no-bundle", entry, offers: offers.filter((action) => action.action !== "external") };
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

/**
 * The offers for a page that a version lacks: the same page of the bundle of
 * `kind` in each other version that has one, nearest first, and the website.
 * The kind is the caller's, not read from `ref`: for a page that the version
 * has no bundle for, `ref.bundle` is not a bundle of that kind.
 */
export function offerActions(ref: { bundle: string; page: string }, version: DocVersion, kind: "reference" | "api-reference"): Action[] {
  const actions: Action[] = [];
  for (const other of nearestVersions(version)) {
    const bundle = bundleOf(other, kind);
    if (bundle) {
      actions.push({ label: `Open in ${other.label}`, action: "open", bundle, page: ref.page });
    }
  }
  actions.push({ label: "Open on the website", action: "external", url: websiteUrl(ref) });
  return actions;
}
