import http from "node:http";
import zlib from "node:zlib";

/**
 * A local imitation of the Progress documentation API the documentation view reads. The pages are
 * synthetic: no scenario holds a line of the real documentation.
 *
 * `pages` maps `<bundle>/<page file>` to a heading; the page text is made from it.
 * `tocs` maps a bundle to the titles of its table of contents as [title, page] pairs.
 * `images` maps `<bundle>/<image file>` to the bytes of a PNG, or to `{ location }` for a redirect.
 * `requests` holds every request seen, as the URL path with the query.
 */
export async function startFakeDocs({ pages, tocs, images = {} }) {
  const requests = [];
  const server = http.createServer((req, res) => {
    const url = req.url ?? "";
    requests.push(url);
    const toc = /^\/api\/bundle\/([^/]+)\/toc\?language=enus$/.exec(url);
    if (toc && tocs[toc[1]]) {
      const entries = tocs[toc[1]].map(([title, page]) => ({
        bundle_id: toc[1],
        childEntries: [],
        id: null,
        nav_path: page,
        outputclasses: [],
        title,
        url: `https://docs-be.progress.com/bundle/${toc[1]}/page/${page}`,
      }));
      res.writeHead(200, { "content-type": "application/json" }).end(JSON.stringify(entries));
      return;
    }
    const image = /^\/bundle\/([^/]+)\/page\/([^/?]+\.png)(\?.*)?$/.exec(url);
    if (image) {
      const entry = images[`${image[1]}/${decodeURIComponent(image[2])}`];
      if (entry === undefined) {
        res.writeHead(404).end();
      } else if (Buffer.isBuffer(entry)) {
        res.writeHead(200, { "content-type": "image/png" }).end(entry);
      } else {
        res.writeHead(302, { location: entry.location }).end();
      }
      return;
    }
    const page = /^\/bundle\/([^/]+)\/page\/([^/]+)$/.exec(url);
    if (page) {
      const key = `${page[1]}/${decodeURIComponent(page[2])}`;
      const entry = pages[key];
      if (entry === undefined) {
        res.writeHead(404).end('{"error_code":404}');
        return;
      }
      const body = typeof entry === "string" ? `<h1>${entry}</h1><p>Synthetic text for ${entry}.</p>` : entry.html;
      res.writeHead(200, { "content-type": "application/json" }).end(JSON.stringify({ html: body }));
      return;
    }
    res.writeHead(404).end();
  });
  await new Promise((resolve) => server.listen(0, "127.0.0.1", resolve));
  const url = `http://127.0.0.1:${server.address().port}`;
  return {
    url,
    requests,
    close: () => new Promise((resolve) => (server.closeAllConnections(), server.close(resolve))),
  };
}

function crc32(data) {
  let crc = 0xffffffff;
  for (const byte of data) {
    crc ^= byte;
    for (let bit = 0; bit < 8; bit++) {
      crc = crc & 1 ? (crc >>> 1) ^ 0xedb88320 : crc >>> 1;
    }
  }
  return (crc ^ 0xffffffff) >>> 0;
}

function chunk(type, data) {
  const body = Buffer.concat([Buffer.from(type, "latin1"), data]);
  const out = Buffer.alloc(body.length + 8);
  out.writeUInt32BE(data.length, 0);
  body.copy(out, 4);
  out.writeUInt32BE(crc32(body), body.length + 4);
  return out;
}

/** A synthetic PNG of `width` by `height` with dark stripes, stored with no compression. */
export function stripedPng(width, height) {
  const header = Buffer.alloc(13);
  header.writeUInt32BE(width, 0);
  header.writeUInt32BE(height, 4);
  header.set([8, 2, 0, 0, 0], 8);
  const rows = Buffer.alloc((width * 3 + 1) * height, 0xe0);
  for (let y = 0; y < height; y++) {
    rows.fill(y % 8 < 4 ? 0x20 : 0xe0, y * (width * 3 + 1) + 1, (y + 1) * (width * 3 + 1));
    rows[y * (width * 3 + 1)] = 0;
  }
  return Buffer.concat([
    Buffer.from([0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a]),
    chunk("IHDR", header),
    chunk("IDAT", zlib.deflateSync(rows, { level: 0 })),
    chunk("IEND", Buffer.alloc(0)),
  ]);
}
