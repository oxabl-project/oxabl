// HTTP access to GitHub for the CLI install, and to the documentation site.
//
// `http` and `https` carry no `node:` prefix: VS Code's proxy support
// intercepts the plain names in every version.
//
// Like `server.ts`, this module is free of any `vscode` import so the flows
// that use it run under vitest against a local HTTP server. Every failure
// throws an `UpdateError` with a short reason.

import * as http from "http";
import * as https from "https";

export const DEFAULT_API_BASE = "https://api.github.com";
export const REPO_PATH = "/repos/oxabl-project/oxabl";
const MAX_REDIRECTS = 5;
const TIMEOUT_MS = 30_000;
const MAX_JSON_BYTES = 5 * 1024 * 1024;
const MAX_PAGES = 10;

export class UpdateError extends Error {
  /** The HTTP status of the answer, when there was one. */
  status?: number;
  /** The request did not reach a server, or the server stopped answering: the person is offline or the host is down. */
  network?: boolean;
  /** The answer has more bytes than the caller takes. */
  tooLarge?: boolean;
  /** The address is one that the caller does not ask. */
  refused?: boolean;
}

/** Where and how to talk to the release API. */
export interface UpdateEnv {
  /** API base URL without a trailing slash. */
  apiBase: string;
  /** Allow `http:` URLs, and then only for a loopback host. Set only for the test hook. */
  allowHttp: boolean;
  /** Installed extension version, for the `User-Agent` header. */
  installedVersion: string;
  timeoutMs?: number;
  /** Aborting it cuts the request. */
  signal?: AbortSignal;
  /** Which addresses are asked, the first one and every redirect. All, when not set. */
  allowUrl?: (url: URL) => boolean;
}

/** Hosts that may use `http:` and may carry the API test hook. */
export function isLoopbackHost(hostname: string): boolean {
  return hostname === "127.0.0.1" || hostname === "localhost" || hostname === "[::1]";
}

export type Version = [number, number, number];

/** Parse `X.Y.Z` (numbers only); anything else, a pre-release included, is `undefined`. */
export function parseVersion(text: string): Version | undefined {
  const m = /^(\d+)\.(\d+)\.(\d+)$/.exec(text);
  return m ? [Number(m[1]), Number(m[2]), Number(m[3])] : undefined;
}

export function compareVersions(a: Version, b: Version): number {
  for (let i = 0; i < 3; i++) {
    if (a[i] !== b[i]) {
      return a[i] < b[i] ? -1 : 1;
    }
  }
  return 0;
}

export interface Response {
  body: Buffer;
  link: string | undefined;
  contentType: string | undefined;
}

export function request(
  url: string,
  env: UpdateEnv,
  accept: string | undefined,
  maxBytes: number,
  redirects = MAX_REDIRECTS,
): Promise<Response> {
  return new Promise((resolve, reject) => {
    let parsed: URL;
    try {
      parsed = new URL(url);
    } catch {
      reject(new UpdateError(`invalid URL ${url}`));
      return;
    }
    const secure = parsed.protocol === "https:";
    const loopbackHttp = parsed.protocol === "http:" && env.allowHttp && isLoopbackHost(parsed.hostname);
    if ((!secure && !loopbackHttp) || env.allowUrl?.(parsed) === false) {
      const error = new UpdateError(`refusing ${parsed.protocol} URL from ${parsed.hostname}`);
      error.refused = true;
      reject(error);
      return;
    }
    if (env.signal?.aborted) {
      reject(new UpdateError("cancelled"));
      return;
    }

    const headers: Record<string, string> = {
      "User-Agent": `oxabl-vscode/${env.installedVersion}`,
    };
    if (accept) {
      headers.Accept = accept;
    }

    const timeoutMs = env.timeoutMs ?? TIMEOUT_MS;
    let timer: NodeJS.Timeout | undefined;
    /** Why this side cut the request; the error of the socket says less. */
    let cut: UpdateError | undefined;
    const abort = (reason: UpdateError): void => {
      cut ??= reason;
      req.destroy(cut);
    };
    const cancel = (): void => abort(new UpdateError("cancelled"));
    env.signal?.addEventListener("abort", cancel);
    const settled = (): void => {
      clearTimeout(timer);
      env.signal?.removeEventListener("abort", cancel);
    };
    const req = (secure ? https : http).get(parsed, { headers }, (res) => {
      const status = res.statusCode ?? 0;

      if ([301, 302, 303, 307, 308].includes(status) && res.headers.location) {
        res.resume();
        settled();
        if (redirects <= 0) {
          reject(new UpdateError(`too many redirects from ${parsed.hostname}`));
          return;
        }
        const next = new URL(res.headers.location, parsed).toString();
        request(next, env, accept, maxBytes, redirects - 1).then(resolve, reject);
        return;
      }
      if (status !== 200) {
        res.resume();
        settled();
        const error = new UpdateError(`HTTP ${status} from ${parsed.hostname}`);
        error.status = status;
        reject(error);
        return;
      }

      const chunks: Buffer[] = [];
      let size = 0;
      res.on("data", (chunk: Buffer) => {
        // The timeout is for a stalled transfer, not for a slow one.
        timer?.refresh();
        size += chunk.length;
        if (size > maxBytes) {
          const error = new UpdateError(`response from ${parsed.hostname} is too large`);
          error.tooLarge = true;
          abort(error);
          return;
        }
        chunks.push(chunk);
      });
      res.on("end", () => {
        settled();
        resolve({
          body: Buffer.concat(chunks),
          link: [res.headers.link ?? []].flat().join(", ") || undefined,
          contentType: res.headers["content-type"],
        });
      });
      res.on("error", (err) => {
        settled();
        reject(cut ?? err);
      });
    });
    timer = setTimeout(() => {
      const error = new UpdateError(`timeout talking to ${parsed.hostname}`);
      error.network = true;
      abort(error);
    }, timeoutMs);
    req.on("error", (err) => {
      settled();
      if (cut ?? err instanceof UpdateError) {
        reject(cut ?? err);
        return;
      }
      const failure = new UpdateError(`${(err as NodeJS.ErrnoException).code ?? err.message} from ${parsed.hostname}`);
      failure.network = true;
      reject(failure);
    });
  });
}

export const JSON_ACCEPT = "application/vnd.github+json";

export async function getJson(url: string, env: UpdateEnv): Promise<{ json: unknown; next?: string }> {
  const res = await request(url, env, JSON_ACCEPT, MAX_JSON_BYTES);
  let json: unknown;
  try {
    json = JSON.parse(res.body.toString("utf8"));
  } catch {
    throw new UpdateError(`invalid JSON from ${new URL(url).hostname}`);
  }
  const next = res.link ? /<([^>]+)>\s*;\s*rel="next"/.exec(res.link)?.[1] : undefined;
  return { json, next };
}


/** Every Git ref under `refs/tags/<prefix>`, all pages. A list cut at the page limit throws. */
export async function listTags(prefix: string, env: UpdateEnv): Promise<unknown[]> {
  let refs: unknown[] = [];
  let url: string | undefined = `${env.apiBase}${REPO_PATH}/git/matching-refs/tags/${prefix}`;
  for (let page = 0; url && page < MAX_PAGES; page++) {
    const { json, next } = await getJson(url, env);
    if (!Array.isArray(json)) {
      throw new UpdateError("unexpected tag list from the release API");
    }
    refs = refs.concat(json);
    url = next;
  }
  if (url) {
    throw new UpdateError("tag list truncated");
  }
  return refs;
}

/**
 * The API base from the test hook `OXABL_UPDATE_API_URL`, honoured only for a
 * loopback host. `warn` gets the reason for a rejected value.
 */
export function apiBaseFrom(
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
    warn("ignoring OXABL_UPDATE_API_URL: the host is not a loopback address");
  }
  return { apiBase: DEFAULT_API_BASE, allowHttp: false };
}
