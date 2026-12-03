// The client of the Progress documentation API, with the local cache.
//
// A request goes out only for a page or a table of contents that a person
// opened, as a browser would send it: this module has no prefetch, no crawl
// and no timer. A page is stored on the person's machine alone. Like
// `docsModel.ts`, it has no `vscode` import, so vitest runs it against a
// local stub server.

import { DocsCache } from "./docsCache";
import { DOCS_ORIGIN, DocsError, type TocNode, isBundleName, isPageName, parseToc, validToc } from "./docsModel";
import { UpdateError, isLoopbackHost, request } from "./net";

const MAX_TOC_BYTES = 32 * 1024 * 1024;
const MAX_PAGE_BYTES = 8 * 1024 * 1024;
/** The cache keeps a page or a table of contents this long before a new request. */
export const DEFAULT_MAX_AGE_DAYS = 30;

/** Why a cached answer is shown with no fresh one. */
export type StaleNote = "offline" | "error";

export type TocResult =
  | { kind: "ok"; nodes: TocNode[]; fetchedAt: number; note: StaleNote | undefined }
  | { kind: "offline" }
  | { kind: "error"; message: string };

export type PageResult =
  | { kind: "ok"; html: string; fetchedAt: number; note: StaleNote | undefined }
  /** The bundle has no such page. */
  | { kind: "missing" }
  | { kind: "offline" }
  | { kind: "error"; message: string };

export interface DocsServiceOptions {
  cache: DocsCache;
  /** The API base with no trailing slash. */
  apiBase: string;
  /** Allow `http:`, for a loopback host only. Set for the test hook. */
  allowHttp: boolean;
  /** The version of the extension, for the `User-Agent` header. */
  extensionVersion: string;
  maxAgeMs: () => number;
  timeoutMs?: number;
  /** Told when the cache cannot be written; the fetched answer is still used. */
  onCacheError?: (message: string) => void;
}

/** The API base from the test hook `OXABL_DOCS_API_URL`, honoured only for a loopback host. */
export function docsBaseFrom(
  override: string | undefined,
  warn: (message: string) => void,
): { apiBase: string; allowHttp: boolean } {
  if (override) {
    try {
      if (isLoopbackHost(new URL(override).hostname)) {
        return { apiBase: override.replace(/\/+$/, ""), allowHttp: true };
      }
    } catch {
      // Reported below with the other rejected values.
    }
    warn("ignoring OXABL_DOCS_API_URL: the host is not a loopback address");
  }
  return { apiBase: DOCS_ORIGIN, allowHttp: false };
}

export class DocsService {
  private readonly inflight = new Map<string, Promise<unknown>>();

  constructor(private readonly options: DocsServiceOptions) {}

  get cache(): DocsCache {
    return this.options.cache;
  }

  /** The table of contents in the cache, of any age, and no request. */
  async cachedToc(bundle: string): Promise<TocNode[] | undefined> {
    const entry = await this.options.cache.get(bundle, undefined);
    return entry ? readStoredToc(entry.body) : undefined;
  }

  /** The text of a page in the cache, of any age, and no request. */
  async peekPage(bundle: string, page: string): Promise<string | undefined> {
    return (await this.options.cache.get(bundle, page))?.body;
  }

  /**
   * The table of contents of `bundle`. A cached one that is not older than the
   * age limit is the answer, with no request. Otherwise one request goes out;
   * when it fails, an older cached copy is shown with a note.
   */
  toc(bundle: string): Promise<TocResult> {
    return this.once(`toc:${bundle}`, () => this.loadToc(bundle));
  }

  /** One page, with the same rules as [`toc`](#toc). */
  page(bundle: string, page: string): Promise<PageResult> {
    return this.once(`page:${bundle}/${page}`, () => this.loadPage(bundle, page));
  }

  private once<T>(key: string, load: () => Promise<T>): Promise<T> {
    const running = this.inflight.get(key);
    if (running) {
      return running as Promise<T>;
    }
    const started = load().finally(() => this.inflight.delete(key));
    this.inflight.set(key, started);
    return started;
  }

  private async loadToc(bundle: string): Promise<TocResult> {
    if (!isBundleName(bundle)) {
      return { kind: "error", message: `"${bundle}" is not a bundle name` };
    }
    const cache = this.options.cache;
    const cached = await cache.get(bundle, undefined);
    const stored = cached ? readStoredToc(cached.body) : undefined;
    if (cached && stored && !cache.isStale(cached, this.options.maxAgeMs())) {
      return { kind: "ok", nodes: stored, fetchedAt: cached.fetchedAt, note: undefined };
    }
    try {
      const body = await this.get(`/api/bundle/${bundle}/toc?language=enus`, MAX_TOC_BYTES);
      const nodes = parseToc(JSON.parse(body));
      await this.store(bundle, undefined, JSON.stringify(nodes));
      return { kind: "ok", nodes, fetchedAt: Date.now(), note: undefined };
    } catch (error) {
      if (cached && stored) {
        return { kind: "ok", nodes: stored, fetchedAt: cached.fetchedAt, note: isOffline(error) ? "offline" : "error" };
      }
      return failure(error);
    }
  }

  private async loadPage(bundle: string, page: string): Promise<PageResult> {
    if (!isBundleName(bundle) || !isPageName(page)) {
      return { kind: "error", message: `"${bundle}/${page}" is not a page name` };
    }
    const cache = this.options.cache;
    const cached = await cache.get(bundle, page);
    if (cached && !cache.isStale(cached, this.options.maxAgeMs())) {
      return { kind: "ok", html: cached.body, fetchedAt: cached.fetchedAt, note: undefined };
    }
    try {
      const body = await this.get(`/bundle/${bundle}/page/${encodeURIComponent(page)}`, MAX_PAGE_BYTES);
      const html = readPageHtml(body);
      if (html === undefined) {
        return { kind: "missing" };
      }
      await this.store(bundle, page, html);
      return { kind: "ok", html, fetchedAt: Date.now(), note: undefined };
    } catch (error) {
      if (error instanceof UpdateError && error.status === 404) {
        return { kind: "missing" };
      }
      if (cached) {
        return { kind: "ok", html: cached.body, fetchedAt: cached.fetchedAt, note: isOffline(error) ? "offline" : "error" };
      }
      return failure(error);
    }
  }

  /** A cache that cannot be written never turns an answer that was fetched into an error. */
  private async store(bundle: string, page: string | undefined, body: string): Promise<void> {
    try {
      await this.options.cache.put(bundle, page, body);
    } catch (error) {
      this.options.onCacheError?.(`the documentation cache could not be written: ${error instanceof Error ? error.message : String(error)}`);
    }
  }

  private async get(path: string, maxBytes: number): Promise<string> {
    const { apiBase, allowHttp, extensionVersion, timeoutMs } = this.options;
    const response = await request(
      `${apiBase}${path}`,
      { apiBase, allowHttp, installedVersion: extensionVersion, timeoutMs },
      "application/json",
      maxBytes,
    );
    return response.body.toString("utf8");
  }
}

/** The text of the page in an answer of the API, or `undefined` when the answer says there is no page. */
export function readPageHtml(body: string): string | undefined {
  let json: unknown;
  try {
    json = JSON.parse(body);
  } catch {
    throw new DocsError("the page answer is not JSON");
  }
  const { html, error_code: errorCode } = (json ?? {}) as { html?: unknown; error_code?: unknown };
  if (typeof html === "string") {
    return html;
  }
  if (errorCode === 404) {
    return undefined;
  }
  throw new DocsError("the page answer has no html");
}

function readStoredToc(body: string): TocNode[] | undefined {
  try {
    return validToc(JSON.parse(body));
  } catch {
    return undefined;
  }
}

/** Whether the request did not reach a server: the person is offline or the host is down. */
function isOffline(error: unknown): boolean {
  return error instanceof UpdateError && error.network === true;
}

function failure(error: unknown): { kind: "offline" } | { kind: "error"; message: string } {
  if (isOffline(error)) {
    return { kind: "offline" };
  }
  return { kind: "error", message: error instanceof Error ? error.message : String(error) };
}
