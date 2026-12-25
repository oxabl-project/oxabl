// The cache of the documentation view: one file for each table of contents,
// each page and each image, below one directory on the person's machine (the extension's
// global storage). It holds what the person opened and nothing else, with an
// age limit and a size limit. Like `docsModel.ts`, this module has no
// `vscode` import.

import { createHash } from "node:crypto";
import { promises as fs } from "node:fs";
import * as path from "node:path";

import { isBundleName, isPageName } from "./docsModel";

/** The most bytes the cache keeps; the oldest entries go first. */
export const DEFAULT_MAX_BYTES = 64 * 1024 * 1024;
/** The most files the cache keeps. */
export const MAX_FILES = 4000;

export interface CacheEntry {
  /** When the entry was fetched, in milliseconds since the epoch. */
  fetchedAt: number;
  /** The text of the answer. */
  body: string;
}

/** An image in the cache: the time of the fetch, the type and the bytes. */
export interface CachedImage {
  fetchedAt: number;
  type: string;
  bytes: Buffer;
}

export interface CacheOptions {
  maxBytes?: number;
  now?: () => number;
}

/** The longest file name stem that the cache writes; file systems allow 255 bytes, and `.json` and `.tmp` names come after it. */
const MAX_STEM = 120;

/**
 * A name that is safe in a file name on every system. Each other character
 * is written as `%xx` and takes up to three times its length, so a long name
 * is cut and given the hash of the whole name.
 */
export function fileSafe(name: string): string {
  const safe = name.replace(/[^A-Za-z0-9._-]/g, (c) => `%${c.charCodeAt(0).toString(16).padStart(2, "0")}`);
  if (safe.length <= MAX_STEM) {
    return safe;
  }
  const hash = sha256(name).slice(0, 24);
  return `${safe.slice(0, MAX_STEM - hash.length - 1).replace(/%[0-9a-f]?$/, "")}-${hash}`;
}

function sha256(data: string | Buffer): string {
  return createHash("sha256").update(data).digest("hex");
}

export class DocsCache {
  private readonly maxBytes: number;
  readonly now: () => number;

  constructor(
    readonly root: string,
    options: CacheOptions = {},
  ) {
    this.maxBytes = options.maxBytes ?? DEFAULT_MAX_BYTES;
    this.now = options.now ?? Date.now;
  }

  private file(bundle: string, page: string | undefined): string | undefined {
    if (!isBundleName(bundle) || (page !== undefined && !isPageName(page))) {
      return undefined;
    }
    return page === undefined
      ? path.join(this.root, bundle, "toc.json")
      : path.join(this.root, bundle, "pages", `${fileSafe(page)}.json`);
  }

  /** The entry for a page, or for the table of contents when `page` is `undefined`. */
  async get(bundle: string, page: string | undefined): Promise<CacheEntry | undefined> {
    const file = this.file(bundle, page);
    if (!file) {
      return undefined;
    }
    try {
      const parsed: unknown = JSON.parse(await fs.readFile(file, "utf8"));
      const { fetchedAt, body } = parsed as { fetchedAt?: unknown; body?: unknown };
      if (typeof fetchedAt !== "number" || typeof body !== "string") {
        return undefined;
      }
      return { fetchedAt, body };
    } catch {
      // A missing or damaged file is a miss.
      return undefined;
    }
  }

  async put(bundle: string, page: string | undefined, body: string): Promise<void> {
    const file = this.file(bundle, page);
    if (file) {
      await this.write(file, JSON.stringify({ fetchedAt: this.now(), body }));
    }
  }

  /** The file of an image. Its name is a hash, so no text of a page is a path. */
  private imageFile(bundle: string, name: string): string | undefined {
    if (!isBundleName(bundle)) {
      return undefined;
    }
    return path.join(this.root, bundle, "images", `${sha256(`${bundle}/${name}`)}.img`);
  }

  /** The image in the cache, of any age. A file that is damaged or cut short is a miss. */
  async getImage(bundle: string, name: string): Promise<CachedImage | undefined> {
    const file = this.imageFile(bundle, name);
    if (!file) {
      return undefined;
    }
    try {
      // One line of JSON about the bytes, then the bytes.
      const data = await fs.readFile(file);
      const end = data.indexOf("\n");
      const header: unknown = JSON.parse(data.subarray(0, Math.max(end, 0)).toString("utf8"));
      const { fetchedAt, type, length, hash } = header as Record<string, unknown>;
      const bytes = data.subarray(end + 1);
      if (typeof fetchedAt !== "number" || typeof type !== "string" || bytes.length !== length || sha256(bytes) !== hash) {
        return undefined;
      }
      return { fetchedAt, type, bytes };
    } catch {
      return undefined;
    }
  }

  /** Store an image. `fetchedAt` is the time of the request, which a new encoding keeps. */
  async putImage(bundle: string, name: string, type: string, bytes: Buffer, fetchedAt = this.now()): Promise<void> {
    const file = this.imageFile(bundle, name);
    if (!file) {
      return;
    }
    const header = JSON.stringify({ fetchedAt, type, length: bytes.length, hash: sha256(bytes) });
    await this.write(file, Buffer.concat([Buffer.from(`${header}\n`), bytes]));
  }

  private async write(file: string, data: string | Buffer): Promise<void> {
    await fs.mkdir(path.dirname(file), { recursive: true });
    // A rename keeps a reader from seeing half a file.
    const temporary = `${file}.${process.pid}.${Math.random().toString(36).slice(2)}.tmp`;
    await fs.writeFile(temporary, data);
    await fs.rename(temporary, file);
    await this.trim();
  }

  /** Whether the entry is older than `maxAgeMs`. */
  isStale(entry: CacheEntry, maxAgeMs: number): boolean {
    return this.now() - entry.fetchedAt > maxAgeMs;
  }

  /** Remove everything the cache holds. */
  async clear(): Promise<void> {
    await fs.rm(this.root, { recursive: true, force: true });
  }

  /** The files of the cache, with their sizes and times. */
  private async files(): Promise<{ file: string; size: number; mtimeMs: number }[]> {
    const found: { file: string; size: number; mtimeMs: number }[] = [];
    const walk = async (dir: string, depth: number): Promise<void> => {
      let names: string[];
      try {
        names = await fs.readdir(dir);
      } catch {
        return;
      }
      for (const name of names) {
        const full = path.join(dir, name);
        try {
          const stat = await fs.stat(full);
          if (stat.isDirectory()) {
            if (depth < 3) {
              await walk(full, depth + 1);
            }
          } else if (stat.isFile()) {
            found.push({ file: full, size: stat.size, mtimeMs: stat.mtimeMs });
          }
        } catch {
          // A file that went away while we read the directory.
        }
      }
    };
    await walk(this.root, 0);
    return found;
  }

  /** Keep the cache inside its limits by removing the oldest files. */
  private async trim(): Promise<void> {
    const files = await this.files();
    let total = files.reduce((sum, f) => sum + f.size, 0);
    if (total <= this.maxBytes && files.length <= MAX_FILES) {
      return;
    }
    files.sort((a, b) => a.mtimeMs - b.mtimeMs);
    let count = files.length;
    for (const f of files) {
      if (total <= this.maxBytes && count <= MAX_FILES) {
        break;
      }
      await fs.rm(f.file, { force: true });
      total -= f.size;
      count -= 1;
    }
  }

  /** The number of bytes the cache holds. */
  async size(): Promise<number> {
    return (await this.files()).reduce((sum, f) => sum + f.size, 0);
  }
}
