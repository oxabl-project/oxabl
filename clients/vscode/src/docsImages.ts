// The images of a documentation page: which addresses are asked, which bytes
// are shown, and the loading of the images of the page that a person opened.
//
// An image of a page is untrusted input. The rules and the limits are in
// `docs/design/documentation-view.md`, "Images". Like `docsModel.ts`, this
// module has no `vscode` import.

import type { DocsCache } from "./docsCache";
import { DOCS_ORIGIN, isBundleName } from "./docsModel";
import { UpdateError, request } from "./net";

export const MAX_IMAGE_BYTES = 2 * 1024 * 1024;
const MAX_IMAGE_SIDE = 8192;
const MAX_IMAGE_PIXELS = 16 * 1024 * 1024;
export const MAX_PAGE_IMAGES = 50;
export const MAX_PAGE_IMAGE_BYTES = 16 * 1024 * 1024;
const MAX_REQUESTS = 4;
const IMAGE_TIMEOUT_MS = 30_000;

export type ImageType = "image/gif" | "image/png" | "image/jpeg" | "image/webp";

/** The types that are shown. SVG is not one of them. */
const TYPES: readonly ImageType[] = ["image/gif", "image/png", "image/jpeg", "image/webp"];
const IMAGE_NAME = /^[^/\\?#\s<>"'\u0000-\u001f%.][^/\\?#\s<>"'\u0000-\u001f]{0,250}\.(gif|png|jpe?g|webp)$/i;

/** An `<img>` of a page, as the sanitizer read it. */
export interface PageImage {
  src: string;
  alt: string;
}

/** An image of the documentation site. The request and the cache are made from these two names. */
export interface ImageRef {
  bundle: string;
  name: string;
}

/**
 * The image that `src` of a page names, or `undefined` when nothing may be
 * asked for it. The address is read against the address of the page, and only
 * `/bundle/<bundle>/page/<name>` of the API host passes.
 */
export function imageRefOf(src: string, page: { bundle: string; page: string }, apiBase: string): ImageRef | undefined {
  if (/(^|[/\\])(\.|%2e){2}([/\\?#]|$)/i.test(src)) {
    return undefined;
  }
  let url: URL;
  let api: URL;
  try {
    url = new URL(src, `${DOCS_ORIGIN}/bundle/${page.bundle}/page/${encodeURIComponent(page.page)}`);
    api = new URL(apiBase);
  } catch {
    return undefined;
  }
  if ((url.origin !== DOCS_ORIGIN && url.origin !== api.origin) || url.username !== "" || url.password !== "") {
    return undefined;
  }
  const m = /^\/bundle\/([^/]+)\/page\/([^/]+)$/.exec(url.pathname);
  if (!m || !isBundleName(m[1])) {
    return undefined;
  }
  let name: string;
  try {
    name = decodeURIComponent(m[2]);
  } catch {
    return undefined;
  }
  return IMAGE_NAME.test(name) ? { bundle: m[1], name } : undefined;
}

export interface ImageInfo {
  type: ImageType;
  width: number;
  height: number;
  animated: boolean;
}

/** The type and the size of an image, from its bytes. `undefined` for anything else and for an image that is cut short. */
export function sniffImage(bytes: Buffer): ImageInfo | undefined {
  try {
    const info = sniffGif(bytes) ?? sniffPng(bytes) ?? sniffJpeg(bytes) ?? sniffWebp(bytes);
    return info && info.width > 0 && info.height > 0 ? info : undefined;
  } catch {
    // A read past the end: the image is cut short.
    return undefined;
  }
}

function sniffGif(b: Buffer): ImageInfo | undefined {
  const magic = b.toString("latin1", 0, 6);
  if (magic !== "GIF87a" && magic !== "GIF89a") {
    return undefined;
  }
  const table = (packed: number): number => (packed & 0x80 ? 3 * 2 ** ((packed & 7) + 1) : 0);
  let width = b.readUInt16LE(6);
  let height = b.readUInt16LE(8);
  let at = 13 + table(b.readUInt8(10));
  const skipBlocks = (): void => {
    for (let size = b.readUInt8(at); size !== 0; size = b.readUInt8(at)) {
      at += size + 1;
    }
    at += 1;
  };
  let frames = 0;
  for (;;) {
    const block = b.readUInt8(at);
    if (block === 0x3b) {
      return frames > 0 ? { type: "image/gif", width, height, animated: frames > 1 } : undefined;
    }
    if (block === 0x21) {
      at += 2;
      skipBlocks();
    } else if (block === 0x2c) {
      frames += 1;
      width = Math.max(width, b.readUInt16LE(at + 5));
      height = Math.max(height, b.readUInt16LE(at + 7));
      at += 10 + table(b.readUInt8(at + 9)) + 1;
      skipBlocks();
    } else {
      return undefined;
    }
  }
}

function sniffPng(b: Buffer): ImageInfo | undefined {
  if (b.toString("latin1", 0, 8) !== "\x89PNG\r\n\x1a\n" || b.toString("latin1", 12, 16) !== "IHDR") {
    return undefined;
  }
  let animated = false;
  for (let at = 8; at < b.length; at += 12 + b.readUInt32BE(at)) {
    const chunk = b.toString("latin1", at + 4, at + 8);
    animated ||= chunk === "acTL";
    if (chunk === "IEND") {
      return { type: "image/png", width: b.readUInt32BE(16), height: b.readUInt32BE(20), animated };
    }
  }
  return undefined;
}

function sniffJpeg(b: Buffer): ImageInfo | undefined {
  if (b.length < 4 || b[0] !== 0xff || b[1] !== 0xd8) {
    return undefined;
  }
  let at = 2;
  while (b.readUInt8(at) === 0xff) {
    const marker = b.readUInt8(at + 1);
    if (marker === 0xff) {
      at += 1;
      continue;
    }
    // The start of a frame: every `C` marker but the three that are tables.
    if (marker >= 0xc0 && marker <= 0xcf && marker !== 0xc4 && marker !== 0xc8 && marker !== 0xcc) {
      return { type: "image/jpeg", width: b.readUInt16BE(at + 7), height: b.readUInt16BE(at + 5), animated: false };
    }
    if (marker === 0xd9 || marker === 0xda) {
      return undefined;
    }
    at += 2 + b.readUInt16BE(at + 2);
  }
  return undefined;
}

function sniffWebp(b: Buffer): ImageInfo | undefined {
  if (b.toString("latin1", 0, 4) !== "RIFF" || b.toString("latin1", 8, 12) !== "WEBP" || b.readUInt32LE(4) + 8 > b.length) {
    return undefined;
  }
  const info = (width: number, height: number, animated = false): ImageInfo => ({ type: "image/webp", width, height, animated });
  switch (b.toString("latin1", 12, 16)) {
    case "VP8 ":
      return info(b.readUInt16LE(26) & 0x3fff, b.readUInt16LE(28) & 0x3fff);
    case "VP8L": {
      const bits = b.readUInt32LE(21);
      return info((bits & 0x3fff) + 1, ((bits >>> 14) & 0x3fff) + 1);
    }
    case "VP8X":
      return info(b.readUIntLE(24, 3) + 1, b.readUIntLE(27, 3) + 1, (b.readUInt8(20) & 2) !== 0);
    default:
      return undefined;
  }
}

function fits(info: ImageInfo): boolean {
  return info.width <= MAX_IMAGE_SIDE && info.height <= MAX_IMAGE_SIDE && info.width * info.height <= MAX_IMAGE_PIXELS;
}

/** Why an image of a page is not shown. */
export type ImageFailure = "off" | "offline" | "failed" | "too-large" | "unsupported" | "refused" | "over-page-limit";

export interface LoadedImage {
  kind: "ok";
  ref: ImageRef;
  type: ImageType;
  bytes: Buffer;
  fetchedAt: number;
  /** The webview may re-encode it, and `recoded` takes the result. */
  recode: boolean;
}

export type ImageOutcome = LoadedImage | { kind: ImageFailure };

const NOTES: Record<ImageFailure, string> = {
  off: "Images are turned off (oxabl.docs.images).",
  offline: "This image is not saved on this machine, and the site cannot be reached.",
  failed: "This image could not be loaded.",
  "too-large": "This image is too large to show.",
  unsupported: "This image has a type that the view does not show.",
  refused: "This image has an address that the view does not load.",
  "over-page-limit": "This page has too many images to show them all.",
};

/** What the webview gets for the image at `index`. */
export type ImageMessage = { index: number; src: string; recode: boolean } | { index: number; note: string };

export function imageMessage(index: number, outcome: ImageOutcome): ImageMessage {
  return outcome.kind === "ok"
    ? { index, src: `data:${outcome.type};base64,${outcome.bytes.toString("base64")}`, recode: outcome.recode }
    : { index, note: NOTES[outcome.kind] };
}

export interface ImageSessionOptions {
  cache: DocsCache;
  /** The API base with no trailing slash. */
  apiBase: string;
  /** Allow `http:`, for a loopback host only. Set for the test hook. */
  allowHttp: boolean;
  extensionVersion: string;
  maxAgeMs: () => number;
  /** The setting `oxabl.docs.images`. */
  enabled: boolean;
  /** The time for one image, from the request to the last byte. */
  timeoutMs?: number;
  onCacheError?: (message: string) => void;
}

/**
 * The images of one page that a person opened. `start` asks for them, a few at
 * once, and hands each to `deliver` as it comes. A second `start` (the webview
 * reloaded) gets the same answers and asks for nothing. `cancel` ends it: no
 * request that waits is sent, the running ones are cut, and nothing more is
 * delivered.
 */
export class ImageSession {
  private readonly controller = new AbortController();
  private readonly outcomes = new Map<number, ImageOutcome>();
  private deliver: (index: number, outcome: ImageOutcome) => void = () => {};
  private running: Promise<void> | undefined;
  private shownBytes = 0;
  /** An image did not fit in the bytes of the page: no more are asked for. */
  private full = false;

  constructor(
    private readonly options: ImageSessionOptions,
    private readonly page: { bundle: string; page: string },
    private readonly images: readonly PageImage[],
  ) {}

  start(deliver: (index: number, outcome: ImageOutcome) => void): Promise<void> {
    if (this.controller.signal.aborted) {
      return Promise.resolve();
    }
    this.deliver = deliver;
    if (this.running) {
      this.outcomes.forEach((outcome, index) => deliver(index, outcome));
    } else {
      this.running = this.run();
    }
    return this.running;
  }

  cancel(): void {
    this.controller.abort();
  }

  private settle(index: number, outcome: ImageOutcome): void {
    if (!this.controller.signal.aborted) {
      this.outcomes.set(index, outcome);
      this.deliver(index, outcome);
    }
  }

  private async run(): Promise<void> {
    // One request for each image, however often the page shows it.
    const jobs = new Map<string, { ref: ImageRef; indexes: number[] }>();
    this.images.forEach((image, index) => {
      if (!this.options.enabled) {
        this.settle(index, { kind: "off" });
        return;
      }
      if (index >= MAX_PAGE_IMAGES) {
        this.settle(index, { kind: "over-page-limit" });
        return;
      }
      const ref = imageRefOf(image.src, this.page, this.options.apiBase);
      if (!ref) {
        this.settle(index, { kind: "refused" });
        return;
      }
      const key = `${ref.bundle}/${ref.name}`;
      const job = jobs.get(key) ?? { ref, indexes: [] };
      job.indexes.push(index);
      jobs.set(key, job);
    });
    const queue = [...jobs.values()];
    let next = 0;
    const worker = async (): Promise<void> => {
      while (next < queue.length && !this.controller.signal.aborted) {
        const { ref, indexes } = queue[next++];
        const outcome: ImageOutcome = this.full ? { kind: "over-page-limit" } : await this.load(ref);
        for (const index of indexes) {
          if (outcome.kind !== "ok") {
            this.settle(index, outcome);
          } else if (this.shownBytes + outcome.bytes.length > MAX_PAGE_IMAGE_BYTES) {
            this.full = true;
            this.settle(index, { kind: "over-page-limit" });
          } else {
            this.shownBytes += outcome.bytes.length;
            this.settle(index, outcome);
          }
        }
      }
    };
    await Promise.all(Array.from({ length: Math.min(MAX_REQUESTS, queue.length) }, worker));
  }

  /** The image from the cache, or from the site when the cache has none that is young enough. */
  private async load(ref: ImageRef): Promise<ImageOutcome> {
    const { cache } = this.options;
    const stored = await cache.getImage(ref.bundle, ref.name);
    const info = stored ? sniffImage(stored.bytes) : undefined;
    const cached: LoadedImage | undefined =
      stored && info && fits(info) ? loaded(ref, info, stored.bytes, stored.fetchedAt) : undefined;
    if (cached && !cache.isStale({ fetchedAt: cached.fetchedAt, body: "" }, this.options.maxAgeMs())) {
      return cached;
    }
    const fetched = await this.fetch(ref);
    if (fetched.kind !== "ok") {
      return cached ?? fetched;
    }
    await this.store(fetched);
    return fetched;
  }

  private async fetch(ref: ImageRef): Promise<ImageOutcome> {
    const { apiBase, allowHttp, extensionVersion, timeoutMs = IMAGE_TIMEOUT_MS } = this.options;
    // The limit of `request` is for a stalled transfer; this one is for the whole image.
    const one = new AbortController();
    const cancel = (): void => one.abort();
    this.controller.signal.addEventListener("abort", cancel);
    const timer = setTimeout(cancel, timeoutMs);
    try {
      if (this.controller.signal.aborted) {
        return { kind: "failed" };
      }
      const origin = new URL(apiBase).origin;
      const response = await request(
        `${apiBase}/bundle/${ref.bundle}/page/${encodeURIComponent(ref.name)}?_LANG=enus`,
        {
          apiBase,
          allowHttp,
          installedVersion: extensionVersion,
          timeoutMs,
          signal: one.signal,
          allowUrl: (url) => url.origin === origin,
        },
        TYPES.join(", "),
        MAX_IMAGE_BYTES,
      );
      const declared = response.contentType?.split(";")[0].trim().toLowerCase();
      const info = sniffImage(response.body);
      if (!info || !TYPES.some((type) => type === declared)) {
        return { kind: "unsupported" };
      }
      return fits(info) ? loaded(ref, info, response.body, this.options.cache.now()) : { kind: "too-large" };
    } catch (error) {
      const failure = error instanceof UpdateError ? error : undefined;
      if (failure?.tooLarge) {
        return { kind: "too-large" };
      }
      if (failure?.refused) {
        return { kind: "refused" };
      }
      return { kind: failure?.network ? "offline" : "failed" };
    } finally {
      clearTimeout(timer);
      this.controller.signal.removeEventListener("abort", cancel);
    }
  }

  /**
   * The webview re-encoded the image at `index` as `base64`. It takes the place
   * of the original when it is a smaller WebP of the same size.
   */
  async recoded(index: number, base64: string): Promise<boolean> {
    const outcome = this.outcomes.get(index);
    if (this.controller.signal.aborted || outcome?.kind !== "ok" || !outcome.recode) {
      return false;
    }
    if (base64.length > Math.ceil(outcome.bytes.length / 3) * 4) {
      return false;
    }
    const bytes = Buffer.from(base64, "base64");
    const info = sniffImage(bytes);
    const original = sniffImage(outcome.bytes);
    if (info?.type !== "image/webp" || info.animated || bytes.length >= outcome.bytes.length) {
      return false;
    }
    if (info.width !== original?.width || info.height !== original.height) {
      return false;
    }
    const smaller: LoadedImage = { ...outcome, type: info.type, bytes, recode: false };
    this.outcomes.set(index, smaller);
    await this.store(smaller);
    return true;
  }

  /** A cache that cannot be written never turns an image that was fetched into a failure. */
  private async store(image: LoadedImage): Promise<void> {
    try {
      await this.options.cache.putImage(image.ref.bundle, image.ref.name, image.type, image.bytes, image.fetchedAt);
    } catch (error) {
      this.options.onCacheError?.(`the documentation cache could not be written: ${error instanceof Error ? error.message : String(error)}`);
    }
  }
}

function loaded(ref: ImageRef, info: ImageInfo, bytes: Buffer, fetchedAt: number): LoadedImage {
  const recode = !info.animated && (info.type === "image/gif" || info.type === "image/png");
  return { kind: "ok", ref, type: info.type, bytes, fetchedAt, recode };
}
