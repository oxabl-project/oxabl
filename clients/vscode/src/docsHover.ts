// The one-line description in a hover, from a page that the documentation
// view already saved on this machine. Hover never asks the site for a page:
// a page that is not in the cache gives the title and the link, as before.
// Like `docsModel.ts`, this module has no `vscode` import.

import type { ProversionCache } from "./docsConfig";
import { type DocVersion, chooseVersion, pageRefOf } from "./docsModel";
import type { DocsService } from "./docsService";

/** The longest description a hover shows, in characters. */
const MAX_LENGTH = 240;

const LINK = /\[Progress documentation\]\(([^)\s]+)\)/;

/** The page that the documentation link of a hover names, or `undefined` when the hover has none. */
export function docPageOf(markdown: string): string | undefined {
  const link = LINK.exec(markdown);
  return link ? pageRefOf(link[1])?.page : undefined;
}

const ENTITIES: Record<string, string> = { amp: "&", lt: "<", gt: ">", quot: '"', apos: "'", nbsp: " " };

function plain(html: string): string {
  return html
    .replace(/<[^>]*>/g, "")
    .replace(/&(?:#(\d{1,6})|#[xX]([0-9a-fA-F]{1,5})|([A-Za-z]{2,6}));/g, (whole, dec, hex, name) => {
      if (dec !== undefined || hex !== undefined) {
        const code = dec !== undefined ? Number(dec) : parseInt(hex, 16);
        return code >= 32 && code <= 0x10ffff ? String.fromCodePoint(code) : " ";
      }
      return ENTITIES[String(name).toLowerCase()] ?? whole;
    })
    .replace(/\s+/g, " ")
    .trim();
}

/**
 * The first sentence of the description in the text of a page, as plain text:
 * the first paragraph after the title that is not in a table or a code block.
 * `undefined` when the page has none that reads as a sentence.
 */
export function descriptionOf(html: string): string | undefined {
  const afterTitle = html.slice(Math.max(0, html.search(/<\/h1\s*>/i)));
  const prose = afterTitle.replace(/<(table|pre|dl)\b[\s\S]*?<\/\1\s*>/gi, "");
  for (const paragraph of prose.matchAll(/<p\b[^>]*>([\s\S]*?)<\/p\s*>/gi)) {
    const text = plain(paragraph[1]);
    if (text.length < 8) {
      continue;
    }
    const end = /[.!?](?=\s|$)/.exec(text);
    const sentence = end ? text.slice(0, end.index + 1) : text;
    return sentence.length > MAX_LENGTH ? `${sentence.slice(0, MAX_LENGTH - 1).replace(/\s+\S*$/, "")}…` : sentence;
  }
  return undefined;
}

/** `text` with the characters that Markdown reads written as plain characters. */
export function escapeMarkdown(text: string): string {
  return text.replace(/[\\`*_{}[\]()#+\-.!|<>~]/g, "\\$&");
}

/**
 * The hover text with `description` under its title: the first paragraph (the
 * bold title) stays first, the description follows, and the rest, with the
 * link, stays as it was. A hover with no description is returned as it is.
 */
export function withDescription(markdown: string, description: string | undefined): string {
  if (description === undefined || description.length === 0) {
    return markdown;
  }
  const split = markdown.indexOf("\n\n");
  if (split < 0) {
    return markdown;
  }
  return `${markdown.slice(0, split)}\n\n${escapeMarkdown(description)}${markdown.slice(split)}`;
}

/**
 * `markdown`, a hover with a link to a page of the documentation, with the
 * first sentence of that page under its title when `service` holds the page
 * for `version`. It reads the cache only: no request goes out, and the hover
 * comes back as it was when the page is not there.
 */
export async function describeFromCache(service: DocsService, version: DocVersion, markdown: string): Promise<string> {
  const page = docPageOf(markdown);
  if (page === undefined) {
    return markdown;
  }
  for (const bundle of [version.reference, version.api]) {
    const html = bundle ? await service.peekPage(bundle, page) : undefined;
    if (html !== undefined) {
      return withDescription(markdown, descriptionOf(html));
    }
  }
  return markdown;
}

/**
 * The version for a hover: the person's choice for the window, else the
 * setting and the `PROVERSION` of the project of the hovered document
 * (`docDir`). The active editor (`fallbackDir`) counts only for a document
 * that has no directory, because a hover can be in a peek, a diff or another
 * group, which belong to another project.
 */
export async function versionForHover(options: {
  override: DocVersion | undefined;
  setting: string;
  docDir: string | undefined;
  fallbackDir: string | undefined;
  proversions: ProversionCache;
}): Promise<DocVersion> {
  if (options.override) {
    return options.override;
  }
  const dir = options.docDir ?? options.fallbackDir;
  const proversion = dir === undefined ? undefined : await options.proversions.get(dir);
  return chooseVersion(proversion, options.setting).version;
}
