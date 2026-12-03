// A stand-in for the Progress documentation API, for tests. The pages are
// synthetic: no test holds a line of the real documentation.

import * as http from "node:http";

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
