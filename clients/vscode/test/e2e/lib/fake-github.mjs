import crypto from "node:crypto";
import http from "node:http";

const REPO = "/repos/oxabl-project/oxabl";
const CLI_ASSET = "oxabl-x86_64-unknown-linux-musl";

/**
 * A local imitation of the GitHub API that the CLI install reads. Every launch points
 * `OXABL_UPDATE_API_URL` at one, so no scenario reaches api.github.com.
 *
 * opts.cli   { version, binary, digest } the oxabl CLI release: `binary` is the asset (a
 *            Buffer), `digest` "good" | "bad" the digest in its .sha256 file. Without it,
 *            every request gets 404.
 *
 * `requests` holds every request seen: { method, path, headers }.
 */
export async function startFakeGitHub(opts = {}) {
  const requests = [];
  let base = "";
  const cli = opts.cli;
  const cliDigest = cli
    ? cli.digest === "bad"
      ? "0".repeat(64)
      : crypto.createHash("sha256").update(cli.binary).digest("hex")
    : "";

  const json = (res, status, body) => {
    res.writeHead(status, { "content-type": "application/json" });
    res.end(JSON.stringify(body));
  };

  const server = http.createServer((req, res) => {
    const url = new URL(req.url, "http://127.0.0.1");
    requests.push({ method: req.method, path: url.pathname, headers: req.headers });

    if (cli && url.pathname === `${REPO}/git/matching-refs/tags/oxabl-v`) {
      return json(res, 200, [{ ref: `refs/tags/oxabl-v0.0.1` }, { ref: `refs/tags/oxabl-v${cli.version}` }]);
    }
    if (cli && url.pathname === `${REPO}/releases/tags/oxabl-v${cli.version}`) {
      const asset = (name) => ({ name, browser_download_url: `${base}/cli/${name}` });
      return json(res, 200, {
        tag_name: `oxabl-v${cli.version}`,
        draft: false,
        prerelease: false,
        assets: [asset(CLI_ASSET), asset(`${CLI_ASSET}.sha256`)],
      });
    }
    if (cli && url.pathname === `/cli/${CLI_ASSET}`) {
      res.writeHead(200, { "content-type": "application/octet-stream", "content-length": cli.binary.length });
      return res.end(cli.binary);
    }
    if (cli && url.pathname === `/cli/${CLI_ASSET}.sha256`) {
      res.writeHead(200, { "content-type": "text/plain" });
      return res.end(`${cliDigest}  ${CLI_ASSET}\n`);
    }
    json(res, 404, { message: "Not Found" });
  });

  await new Promise((r) => server.listen(0, "127.0.0.1", r));
  base = `http://127.0.0.1:${server.address().port}`;

  return {
    url: base,
    requests,
    close: () => new Promise((r) => (server.closeAllConnections?.(), server.close(r))),
  };
}
