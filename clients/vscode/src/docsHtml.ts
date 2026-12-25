// The HTML of the documentation view: a sanitizer for the page text that the
// API gives, and the document of the webview around it.
//
// The page is not trusted. Two things keep it from running code: the
// content security policy of the document lets no script run but the one the
// extension writes (it carries the nonce), and `sanitizePage` writes only
// the tags and the attributes of an allow list, so the text has no script, no
// event handler, no `javascript:` link and no frame to begin with. Like
// `docsModel.ts`, this module has no `vscode` import.

import type { PageImage } from "./docsImages";
import { isBundleName, isPageName, pageRefOf } from "./docsModel";

/** The tags that stay. Any other tag is removed and its text stays. */
const ALLOWED_TAGS = new Set([
  "a", "abbr", "article", "aside", "b", "blockquote", "br", "caption", "cite", "code", "col", "colgroup", "dd", "dfn",
  "div", "dl", "dt", "em", "figcaption", "figure", "footer", "h1", "h2", "h3", "h4", "h5", "h6", "header", "hr", "i",
  "kbd", "li", "main", "mark", "nav", "ol", "p", "pre", "q", "s", "samp", "section", "small", "span", "strong", "sub",
  "sup", "table", "tbody", "td", "tfoot", "th", "thead", "tr", "u", "ul", "var",
]);

/** Tags with no closing tag. */
const VOID_TAGS = new Set(["br", "col", "hr"]);

/** Tags whose content goes with them: it is code, or it is not text. */
const DROPPED_WITH_CONTENT = new Set([
  "script", "style", "iframe", "object", "embed", "noscript", "template", "textarea", "title", "head", "svg", "math",
  "select", "applet", "frameset", "noframes", "xmp", "plaintext", "audio", "video", "canvas", "map",
]);

/** Tags whose content is raw text to a browser: it may hold `<` and code, so a tag with no end hides the rest of the page. */
const RAW_TEXT = new Set(["script", "style", "xmp", "plaintext", "textarea", "title", "noscript"]);

/** The prefix of every `id` of a page, so a page never clobbers the ids of the view. */
export const ANCHOR_PREFIX = "doc-";

const MAX_DEPTH = 200;
/** The most boxes for images in one page. The loader asks for fewer (`docsImages.ts`). */
const MAX_IMAGE_BOXES = 1000;

/** Where a page is, for the links that are relative to it. */
export interface PageContext {
  bundle: string;
  page: string;
  /** The hosts whose `/bundle/<b>/page/<p>` links open in the view. */
  hosts: ReadonlySet<string>;
}

export function escapeHtml(text: string): string {
  return text.replace(/&/g, "&amp;").replace(/</g, "&lt;").replace(/>/g, "&gt;").replace(/"/g, "&quot;").replace(/'/g, "&#39;");
}

const NAMED: Record<string, string> = {
  amp: "&",
  lt: "<",
  gt: ">",
  quot: '"',
  apos: "'",
  colon: ":",
  tab: "\t",
  newline: "\n",
  sol: "/",
  num: "#",
};

/** The text of an attribute value, with the character references of the few kinds an attack uses read. */
function decodeAttribute(value: string): string {
  return value.replace(/&(?:#(\d{1,7})|#[xX]([0-9a-fA-F]{1,6})|([A-Za-z]{2,8}));?/g, (whole, dec, hex, name) => {
    if (dec !== undefined || hex !== undefined) {
      const code = dec !== undefined ? Number(dec) : parseInt(hex, 16);
      return code > 0 && code <= 0x10ffff ? String.fromCodePoint(code) : "";
    }
    return NAMED[String(name).toLowerCase()] ?? whole;
  });
}

interface Attribute {
  name: string;
  value: string;
}

/** The attributes of the text after a tag name. A value is returned as written, with no reference read. */
function attributesOf(text: string): Attribute[] {
  const found: Attribute[] = [];
  const pattern = /([^\s"'<>/=]+)(?:\s*=\s*(?:"([^"]*)"|'([^']*)'|([^\s"'=<>`]+)))?/g;
  for (let m = pattern.exec(text); m !== null; m = pattern.exec(text)) {
    found.push({ name: m[1].toLowerCase(), value: m[2] ?? m[3] ?? m[4] ?? "" });
    if (found.length >= 64) {
      break;
    }
  }
  return found;
}

/** The attributes of a link that the view reads: what it opens, never a URL the browser would follow. */
function linkAttributes(href: string, context: PageContext): string {
  let target: URL;
  try {
    target = new URL(decodeAttribute(href).trim(), `https://docs.progress.com/bundle/${context.bundle}/page/${encodeURIComponent(context.page)}`);
  } catch {
    return "";
  }
  if (target.protocol !== "https:" && target.protocol !== "http:") {
    return "";
  }
  const ref = context.hosts.has(target.host) ? pageRefOf(target.href) : undefined;
  if (ref) {
    const anchor = ref.anchor === undefined ? "" : ` data-anchor="${escapeHtml(ref.anchor)}"`;
    return ` href="#" data-bundle="${escapeHtml(ref.bundle)}" data-page="${escapeHtml(ref.page)}"${anchor}`;
  }
  // A link to a place in this page.
  if (target.hash.length > 1 && target.pathname === `/bundle/${context.bundle}/page/${encodeURIComponent(context.page)}`) {
    const anchor = target.hash.slice(1);
    if (/^[A-Za-z0-9_.:-]{1,200}$/.test(anchor)) {
      return ` href="#" data-anchor="${escapeHtml(anchor)}"`;
    }
  }
  return ` href="#" data-url="${escapeHtml(target.href)}"`;
}

/** The attributes of `tag` that stay, written for the output. */
function keptAttributes(tag: string, attributes: Attribute[], context: PageContext): string {
  let out = "";
  for (const { name, value } of attributes) {
    if (name === "id") {
      const id = decodeAttribute(value);
      if (/^[A-Za-z0-9_.:-]{1,200}$/.test(id)) {
        out += ` id="${ANCHOR_PREFIX}${escapeHtml(id)}"`;
      }
    } else if (name === "class") {
      const classes = decodeAttribute(value);
      if (/^[\w\s-]{1,200}$/.test(classes)) {
        // The classes that start with `ox-` are the view's own: a page must not style itself as its bar.
        const kept = classes.split(/\s+/).filter((name) => name !== "" && !/^ox-/i.test(name));
        if (kept.length > 0) {
          out += ` class="${escapeHtml(kept.join(" "))}"`;
        }
      }
    } else if ((name === "colspan" || name === "rowspan") && (tag === "td" || tag === "th") && /^\d{1,3}$/.test(value)) {
      out += ` ${name}="${value}"`;
    } else if (name === "href" && tag === "a") {
      out += linkAttributes(value, context);
    }
  }
  return out;
}

/**
 * The box of an `<img>`: it has no address. The script of the view gives the
 * image its bytes, or writes why there is none (`docsImages.ts`).
 */
function imageBox(attributes: Attribute[], images: PageImage[], inLink: boolean): string {
  const value = (name: string): string => decodeAttribute(attributes.find((a) => a.name === name)?.value ?? "");
  const alt = value("alt").slice(0, 500);
  let size = "";
  for (const name of ["width", "height"]) {
    if (/^[1-9]\d{0,3}$/.test(value(name))) {
      size += ` ${name}="${value(name)}"`;
    }
  }
  const index = images.push({ src: value("src"), alt }) - 1;
  // With no size from the page there is no box to keep free before the image is there.
  const hidden = size === "" ? " hidden" : "";
  const image = `<img alt="${escapeHtml(alt)}"${size}${hidden}>`;
  const label = alt === "" ? "Enlarge image" : `Enlarge image: ${alt}`;
  const shown = inLink ? image : `<button type="button" class="ox-zoom" aria-label="${escapeHtml(label)}" disabled${hidden}>${image}</button>`;
  const loading = alt === "" ? "Loading image…" : `Loading image: ${alt}`;
  return `<span class="ox-image" data-ox-image="${index}">${shown}<span class="ox-image-note">${escapeHtml(loading)}</span></span>`;
}

/**
 * The text of a page, written with the tags and attributes of the allow list
 * only. Tags that are not on the list go, and their text stays; the content of
 * a script, a style, a frame and the like goes with the tag. Unbalanced tags
 * are closed, so the page never changes the document around it.
 *
 * With `images`, each `<img>` becomes a box with no address, and is added to
 * the list in the order of the boxes. Without it, images are dropped.
 */
export function sanitizePage(html: string, context: PageContext, images?: PageImage[]): string {
  const lower = html.toLowerCase();
  const out: string[] = [];
  const open: string[] = [];
  let at = 0;
  while (at < html.length) {
    const lt = html.indexOf("<", at);
    if (lt < 0) {
      out.push(html.slice(at));
      break;
    }
    out.push(html.slice(at, lt));
    at = lt;
    if (html.startsWith("<!--", at)) {
      const end = html.indexOf("-->", at + 4);
      at = end < 0 ? html.length : end + 3;
      continue;
    }
    if (html[at + 1] === "!" || html[at + 1] === "?") {
      const end = html.indexOf(">", at);
      at = end < 0 ? html.length : end + 1;
      continue;
    }
    const tag = /^<(\/?)([A-Za-z][A-Za-z0-9:-]*)((?:"[^"]*"|'[^']*'|[^>"'])*)>/.exec(html.slice(at, at + 4096));
    if (!tag) {
      out.push("&lt;");
      at += 1;
      continue;
    }
    at += tag[0].length;
    const closing = tag[1] === "/";
    const name = tag[2].toLowerCase();
    if (!closing && DROPPED_WITH_CONTENT.has(name)) {
      if (!tag[3].trimEnd().endsWith("/")) {
        const end = lower.indexOf(`</${name}`, at);
        const close = end < 0 ? -1 : lower.indexOf(">", end);
        if (close >= 0) {
          at = close + 1;
        } else if (RAW_TEXT.has(name)) {
          at = html.length;
        }
      }
      continue;
    }
    if (name === "img" && !closing && images && images.length < MAX_IMAGE_BOXES) {
      out.push(imageBox(attributesOf(tag[3]), images, open.includes("a")));
      continue;
    }
    if (!ALLOWED_TAGS.has(name)) {
      continue;
    }
    if (closing) {
      const index = open.lastIndexOf(name);
      if (index >= 0) {
        while (open.length > index) {
          out.push(`</${open.pop()}>`);
        }
      }
      continue;
    }
    if (open.length >= MAX_DEPTH) {
      continue;
    }
    out.push(`<${name}${keptAttributes(name, attributesOf(tag[3]), context)}>`);
    if (!VOID_TAGS.has(name)) {
      open.push(name);
    }
  }
  while (open.length > 0) {
    out.push(`</${open.pop()}>`);
  }
  return out.join("");
}

/** The links of a page: the text of each `<a>` and its place, for the member lookup. */
export function linksOf(html: string): { text: string; ref: { bundle: string; page: string } }[] {
  const links: { text: string; ref: { bundle: string; page: string } }[] = [];
  const pattern = /<a\s([^>]*?)>([\s\S]*?)<\/a\s*>/gi;
  for (let m = pattern.exec(html); m !== null && links.length < 20_000; m = pattern.exec(html)) {
    const href = attributesOf(m[1]).find((a) => a.name === "href")?.value;
    if (href === undefined) {
      continue;
    }
    const ref = pageRefOf(new URL(decodeAttribute(href).trim(), "https://docs.progress.com/bundle/x/page/x.html").href);
    if (ref && isBundleName(ref.bundle) && isPageName(ref.page)) {
      links.push({ text: decodeAttribute(m[2].replace(/<[^>]*>/g, "")).replace(/\s+/g, " ").trim(), ref });
    }
  }
  return links;
}

/** A button or a link of a status page. */
export interface Action {
  label: string;
  /** What the webview posts: `open`, `search`, `switch`, `external`. */
  action: "open" | "search" | "switch" | "external" | "retry";
  bundle?: string;
  page?: string;
  query?: string;
  url?: string;
}

function actionHtml(action: Action): string {
  const data = [
    ["data-ox-action", action.action],
    ["data-bundle", action.bundle],
    ["data-page", action.page],
    ["data-query", action.query],
    ["data-url", action.url],
  ]
    .filter((pair): pair is [string, string] => pair[1] !== undefined)
    .map(([name, value]) => ` ${name}="${escapeHtml(value)}"`)
    .join("");
  return `<button type="button"${data}>${escapeHtml(action.label)}</button>`;
}

/** The body of a page that says something instead of showing a page. */
export function statusBody(heading: string, text: string, actions: Action[]): string {
  const buttons = actions.length > 0 ? `<p class="ox-actions">${actions.map(actionHtml).join(" ")}</p>` : "";
  return `<section class="ox-status"><h1>${escapeHtml(heading)}</h1><p>${escapeHtml(text)}</p>${buttons}</section>`;
}

export interface PanelDocument {
  nonce: string;
  title: string;
  /** Notes above the page: the version, the cache, the age. */
  notes: string[];
  /** Safe HTML: the output of `sanitizePage` or `statusBody`. */
  body: string;
  canBack: boolean;
  canForward: boolean;
  /** The address of the page on the website, for the link in the bar. */
  website: string | undefined;
  /** The number of this document, which the messages about its images carry. */
  view?: number;
}

/** The content security policy of the view. It allows the one script of the extension and no other. */
export function contentSecurityPolicy(nonce: string): string {
  return [
    "default-src 'none'",
    `style-src 'nonce-${nonce}'`,
    `script-src 'nonce-${nonce}'`,
    "img-src data:",
    "form-action 'none'",
    "base-uri 'none'",
  ].join("; ");
}

const STYLE = `
body { font-family: var(--vscode-font-family); font-size: var(--vscode-font-size); color: var(--vscode-foreground);
  background: var(--vscode-editor-background); padding: 0 1.5em 2em; line-height: 1.5; }
a { color: var(--vscode-textLink-foreground); cursor: pointer; }
a:hover { color: var(--vscode-textLink-activeForeground); }
code, pre, kbd, samp { font-family: var(--vscode-editor-font-family); font-size: var(--vscode-editor-font-size); }
pre { background: var(--vscode-textCodeBlock-background); padding: .6em .8em; overflow-x: auto; }
code { background: var(--vscode-textCodeBlock-background); padding: 0 .2em; }
pre code { background: none; padding: 0; }
table { border-collapse: collapse; margin: 1em 0; }
th, td { border: 1px solid var(--vscode-panel-border); padding: .3em .6em; text-align: left; vertical-align: top; }
th { background: var(--vscode-sideBar-background); }
blockquote { border-left: 3px solid var(--vscode-panel-border); margin-left: 0; padding-left: 1em; }
.ox-bar { position: sticky; top: 0; z-index: 1; display: flex; gap: .5em; align-items: center; padding: .5em 0;
  background: var(--vscode-editor-background); border-bottom: 1px solid var(--vscode-panel-border); }
.ox-bar .ox-title { flex: 1; font-weight: bold; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
button { color: var(--vscode-button-secondaryForeground); background: var(--vscode-button-secondaryBackground);
  border: 1px solid var(--vscode-button-border, transparent); padding: .2em .8em; cursor: pointer; }
button:hover:not(:disabled) { background: var(--vscode-button-secondaryHoverBackground); }
button:disabled { opacity: .5; cursor: default; }
.ox-note { color: var(--vscode-descriptionForeground); font-style: italic; margin: .5em 0; }
.ox-status { margin-top: 2em; }
[hidden] { display: none !important; }
.ox-image { display: inline-block; max-width: 100%; }
/* A transparent pixel of a light drawing must not vanish on a dark theme. */
.ox-image img, #ox-zoomed img { display: block; height: auto; background: #fff; }
.ox-image img { max-width: 100%; }
.ox-zoom { max-width: 100%; padding: 0; background: none; border: 1px solid var(--vscode-contrastBorder, transparent); cursor: zoom-in; }
.ox-zoom:hover:not(:disabled) { background: none; }
.ox-zoom:disabled { opacity: 1; }
.ox-zoom:focus-visible { outline: 2px solid var(--vscode-focusBorder); outline-offset: 2px; }
.ox-image-note { display: block; padding: .3em .6em; color: var(--vscode-descriptionForeground);
  border: 1px dashed var(--vscode-contrastBorder, var(--vscode-panel-border)); }
#ox-zoomed { max-width: 95vw; max-height: 95vh; padding: .5em; color: var(--vscode-foreground);
  background: var(--vscode-editor-background); border: 1px solid var(--vscode-contrastBorder, var(--vscode-panel-border)); }
#ox-zoomed::backdrop { background: rgba(0, 0, 0, .6); }
#ox-zoomed img { margin-top: .5em; cursor: zoom-out; }
`;

const SCRIPT = `
const vscode = acquireVsCodeApi();
const view = Number(document.getElementById('ox-page').dataset.oxView);
const zoomed = document.getElementById('ox-zoomed');
let opener = null;
zoomed.addEventListener('close', () => { if (opener) { opener.focus(); } });
function recode(image, index) {
  const canvas = document.createElement('canvas');
  canvas.width = image.naturalWidth;
  canvas.height = image.naturalHeight;
  const drawing = canvas.getContext('2d');
  if (!drawing) { return; }
  drawing.drawImage(image, 0, 0);
  const url = canvas.toDataURL('image/webp', 1);
  const prefix = 'data:image/webp;base64,';
  if (url.startsWith(prefix) && url.length < image.src.length) {
    vscode.postMessage({ type: 'recoded', view, index, data: url.slice(prefix.length) });
  }
}
function showImage(message) {
  const box = document.querySelector('[data-ox-image="' + Number(message.index) + '"]');
  const image = box && box.querySelector('img');
  if (!image) { return; }
  const button = box.querySelector('.ox-zoom');
  const note = box.querySelector('.ox-image-note');
  const fail = (reason) => {
    (button || image).remove();
    note.hidden = false;
    note.textContent = image.alt ? image.alt + ' (' + reason + ')' : reason;
  };
  if (typeof message.src !== 'string') {
    fail(String(message.note));
    return;
  }
  image.onload = () => {
    image.hidden = false;
    note.hidden = true;
    if (button) { button.hidden = false; button.disabled = false; }
    if (message.recode) { recode(image, message.index); }
  };
  image.onerror = () => fail('This image could not be shown.');
  image.src = message.src;
}
const dataOf = (el) => ({ bundle: el.dataset.bundle, page: el.dataset.page, anchor: el.dataset.anchor, url: el.dataset.url, query: el.dataset.query });
document.addEventListener('click', (event) => {
  if (event.target instanceof Element && event.target.closest('#ox-zoomed')) {
    zoomed.close();
    return;
  }
  const zoom = event.target instanceof Element ? event.target.closest('.ox-zoom') : null;
  if (zoom) {
    const small = zoom.querySelector('img');
    const large = zoomed.querySelector('img');
    large.src = small.src;
    large.alt = small.alt;
    opener = zoom;
    zoomed.showModal();
    return;
  }
  const el = event.target instanceof Element ? event.target.closest('a, button') : null;
  if (!el) { return; }
  const action = el.dataset.oxAction;
  if (action) {
    event.preventDefault();
    vscode.postMessage({ type: action, ...dataOf(el) });
    return;
  }
  if (el.tagName !== 'A') { return; }
  event.preventDefault();
  const data = dataOf(el);
  if (data.page) {
    vscode.postMessage({ type: 'open', ...data });
  } else if (data.url) {
    vscode.postMessage({ type: 'external', url: data.url });
  } else if (data.anchor) {
    const target = document.getElementById('${ANCHOR_PREFIX}' + data.anchor);
    if (target) { target.scrollIntoView(); }
  }
});
window.addEventListener('message', (event) => {
  const message = event.data;
  if (message && message.type === 'image' && message.view === view) {
    showImage(message);
  }
  if (message && message.type === 'scroll' && typeof message.anchor === 'string') {
    const target = document.getElementById('${ANCHOR_PREFIX}' + message.anchor);
    if (target) { target.scrollIntoView(); }
  }
});
if (document.querySelector('[data-ox-image]')) { vscode.postMessage({ type: 'ready', view }); }
`;

/** The whole document of the webview. */
export function panelHtml(doc: PanelDocument): string {
  const notes = doc.notes.map((note) => `<p class="ox-note">${escapeHtml(note)}</p>`).join("");
  const website =
    doc.website === undefined
      ? ""
      : `<button type="button" data-ox-action="external" data-url="${escapeHtml(doc.website)}" title="Open this page on the Progress website">Website</button>`;
  return `<!DOCTYPE html>
<html lang="en">
<head>
<meta charset="UTF-8">
<meta http-equiv="Content-Security-Policy" content="${contentSecurityPolicy(doc.nonce)}">
<title>${escapeHtml(doc.title)}</title>
<style nonce="${doc.nonce}">${STYLE}</style>
</head>
<body>
<div class="ox-bar">
<button type="button" data-ox-action="back"${doc.canBack ? "" : " disabled"} title="Back">&larr;</button>
<button type="button" data-ox-action="forward"${doc.canForward ? "" : " disabled"} title="Forward">&rarr;</button>
<span class="ox-title">${escapeHtml(doc.title)}</span>
<button type="button" data-ox-action="search" title="Search the documentation">Search</button>
<button type="button" data-ox-action="switch" title="Show another OpenEdge version">Version</button>
${website}
</div>
${notes}
<main id="ox-page" data-ox-view="${doc.view ?? 0}">${doc.body}</main>
<dialog id="ox-zoomed" aria-label="Enlarged image"><button type="button" autofocus>Close</button><img alt=""></dialog>
<script nonce="${doc.nonce}">${SCRIPT}</script>
</body>
</html>`;
}

/**
 * The page of a member of a built-in class, from the page of the class: the
 * link whose text is the member's name (`ToString( )` for a method) and whose
 * page is of the kind the member has. `undefined` when the page has none.
 */
export function memberPage(classPage: string, name: string, kind: string): string | undefined {
  const wanted = name.toLowerCase();
  const suffix = `-${kind}`;
  const candidates = linksOf(classPage).filter((link) => {
    const text = link.text.replace(/\s*\(.*$/, "").replace(/\s+(method|property|event)$/i, "").trim().toLowerCase();
    return text === wanted && link.ref.page.includes(suffix);
  });
  return candidates[0]?.ref.page;
}
