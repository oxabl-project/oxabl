import http from "node:http";

/**
 * A local imitation of the Progress documentation API the documentation view reads. The pages are
 * synthetic: no scenario holds a line of the real documentation.
 *
 * `pages` maps `<bundle>/<page file>` to a heading; the page text is made from it.
 * `tocs` maps a bundle to the titles of its table of contents as [title, page] pairs.
 * `requests` holds every request seen, as the URL path with the query.
 */
export async function startFakeDocs({ pages, tocs }) {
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
