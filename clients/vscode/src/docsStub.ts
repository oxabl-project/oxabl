// A stand-in for the Progress documentation API, for tests. The pages are
// synthetic: no test holds a line of the real documentation.

import * as http from "node:http";

/** How the stub answers the request of one image. */
export interface StubImage {
  body?: Buffer;
  /** The `Content-Type`; `image/png` when not set. */
  type?: string;
  status?: number;
  /** Send no `Content-Length`. */
  chunked?: boolean;
  /** Answer with a redirect to this address. */
  location?: string;
  /** Send the answer only when this settles. */
  hold?: Promise<void>;
  /** Send one byte of the body again and again, and never end. */
  drip?: boolean;
}

export interface StubRequest {
  url: string;
  accept: string | undefined;
  userAgent: string | undefined;
}

export class DocsStub {
  readonly requests: StubRequest[] = [];
  /** The JSON of each bundle's table of contents. */
  readonly tocs = new Map<string, unknown>();
  /** The `html` of a page, by `<bundle>/<page>`. */
  readonly pages = new Map<string, string>();
  /** The images, by `<bundle>/<name>`. */
  readonly images = new Map<string, StubImage>();
  /** The most image requests that were open at one time. */
  maxOpenImages = 0;
  private openImages = 0;
  /** Answer every request with this status, when set. */
  status: number | undefined;
  /** The body to send for a page instead of `{ html }`. */
  rawPage: string | undefined;
  private readonly server: http.Server;
  base = "";

  private constructor() {
    this.server = http.createServer((req, res) => {
      const url = req.url ?? "";
      this.requests.push({ url, accept: req.headers.accept, userAgent: req.headers["user-agent"] });
      if (this.status !== undefined) {
        res.writeHead(this.status).end("{}");
        return;
      }
      const image = /^\/bundle\/([^/]+)\/page\/([^/?]+\.(?:gif|png|jpe?g|webp|svg))(\?.*)?$/i.exec(url);
      if (image) {
        this.serveImage(res, this.images.get(`${image[1]}/${decodeURIComponent(image[2])}`));
        return;
      }
      const toc = /^\/api\/bundle\/([^/]+)\/toc\?language=enus$/.exec(url);
      if (toc) {
        const body = this.tocs.get(toc[1]);
        if (body === undefined) {
          res.writeHead(404).end('{"error_code":404}');
        } else {
          res.writeHead(200, { "content-type": "application/json" }).end(JSON.stringify(body));
        }
        return;
      }
      const page = /^\/bundle\/([^/]+)\/page\/([^/]+)$/.exec(url);
      if (page) {
        const html = this.pages.get(`${page[1]}/${decodeURIComponent(page[2])}`);
        if (html === undefined) {
          res.writeHead(404).end('{"error_code":404}');
        } else {
          res.writeHead(200, { "content-type": "application/json" }).end(this.rawPage ?? JSON.stringify({ html }));
        }
        return;
      }
      res.writeHead(404).end();
    });
  }

  private serveImage(res: http.ServerResponse, image: StubImage | undefined): void {
    this.openImages += 1;
    this.maxOpenImages = Math.max(this.maxOpenImages, this.openImages);
    res.on("close", () => (this.openImages -= 1));
    void Promise.resolve(image?.hold).then(() => {
      if (!image) {
        res.writeHead(404).end('{"error_code":404}');
        return;
      }
      if (image.location !== undefined) {
        res.writeHead(302, { location: image.location }).end();
        return;
      }
      const body = image.body ?? Buffer.alloc(0);
      const headers: Record<string, string> = { "content-type": image.type ?? "image/png" };
      if (!image.chunked && !image.drip) {
        headers["content-length"] = String(body.length);
      }
      res.writeHead(image.status ?? 200, headers);
      if (image.drip) {
        const timer = setInterval(() => res.write(body.subarray(0, 1)), 10);
        res.on("close", () => clearInterval(timer));
        return;
      }
      if (image.chunked) {
        res.write(body);
        res.end();
        return;
      }
      res.end(body);
    });
  }

  static async start(): Promise<DocsStub> {
    const stub = new DocsStub();
    await new Promise<void>((resolve) => stub.server.listen(0, "127.0.0.1", resolve));
    const address = stub.server.address();
    stub.base = `http://127.0.0.1:${typeof address === "object" && address ? address.port : 0}`;
    return stub;
  }

  /** The requests for pages and tables of contents, as the URLs. */
  get urls(): string[] {
    return this.requests.map((r) => r.url);
  }

  async stop(): Promise<void> {
    this.server.closeAllConnections();
    await new Promise<void>((resolve) => this.server.close(() => resolve()));
  }
}

/** One entry of a table of contents, in the shape the API gives. */
export function tocEntry(bundle: string, title: string, page: string | null, children: unknown[] = []): unknown {
  return {
    bundle_id: bundle,
    childEntries: children,
    id: null,
    nav_path: page ?? "",
    outputclasses: [],
    title,
    url: page === null ? "" : `https://docs-be.progress.com/bundle/${bundle}/page/${page}`,
  };
}

// Synthetic images: a header of each format with the size a test asks for, and no real picture.

function be32(value: number): Buffer {
  const out = Buffer.alloc(4);
  out.writeUInt32BE(value);
  return out;
}

function pngChunk(type: string, data: Buffer): Buffer {
  return Buffer.concat([be32(data.length), Buffer.from(type, "latin1"), data, be32(0)]);
}

/** A PNG of `width` by `height`, `padding` bytes larger, with `acTL` when it is `animated`. */
export function pngImage(width = 2, height = 3, options: { padding?: number; animated?: boolean } = {}): Buffer {
  const header = Buffer.concat([be32(width), be32(height), Buffer.from([8, 2, 0, 0, 0])]);
  return Buffer.concat([
    Buffer.from([0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a]),
    pngChunk("IHDR", header),
    ...(options.animated ? [pngChunk("acTL", Buffer.alloc(8))] : []),
    pngChunk("IDAT", Buffer.alloc(options.padding ?? 8)),
    pngChunk("IEND", Buffer.alloc(0)),
  ]);
}

/** A GIF of `width` by `height` with `frames` frames. */
export function gifImage(width = 2, height = 3, frames = 1): Buffer {
  const screen = Buffer.alloc(7);
  screen.writeUInt16LE(width, 0);
  screen.writeUInt16LE(height, 2);
  const frame = Buffer.from([0x2c, 0, 0, 0, 0, 1, 0, 1, 0, 0, 2, 2, 0x4c, 0x01, 0]);
  return Buffer.concat([
    Buffer.from("GIF89a", "latin1"),
    screen,
    ...Array.from({ length: frames }, () => frame),
    Buffer.from([0x3b]),
  ]);
}

/** A JPEG header of `width` by `height`. */
export function jpegImage(width = 2, height = 3): Buffer {
  const frame = Buffer.from([0xff, 0xc0, 0, 11, 8, 0, 0, 0, 0, 1, 1, 0x11, 0]);
  frame.writeUInt16BE(height, 5);
  frame.writeUInt16BE(width, 7);
  return Buffer.concat([Buffer.from([0xff, 0xd8]), frame, Buffer.from([0xff, 0xd9])]);
}

/** A lossless WebP header of `width` by `height`. */
export function webpImage(width = 2, height = 3, padding = 0): Buffer {
  const data = Buffer.alloc(5 + padding + (padding % 2 === 0 ? 1 : 0));
  data[0] = 0x2f;
  data.writeUInt32LE((width - 1) | ((height - 1) << 14), 1);
  const size = Buffer.alloc(4);
  size.writeUInt32LE(data.length);
  const chunk = Buffer.concat([Buffer.from("VP8L", "latin1"), size, data]);
  const riff = Buffer.alloc(4);
  riff.writeUInt32LE(4 + chunk.length);
  return Buffer.concat([Buffer.from("RIFF", "latin1"), riff, Buffer.from("WEBP", "latin1"), chunk]);
}
