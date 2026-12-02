import fs from "node:fs";
import path from "node:path";
import { neverShows, screenshot, waitForText } from "../lib/editor.mjs";
import { check, waitFor } from "../lib/report.mjs";
import { hostTarget, serverBinaryName } from "../lib/vsix.mjs";
import { outputLog } from "../lib/vscode.mjs";
import { session } from "./update.mjs";

// The move to a platform VSIX that carries the oxabl binary (src/update.ts `findUpdate`,
// `TargetRule`). A fake GitHub serves a newest release whose VSIX pairs the scenario chooses.
// VS Code installs a VSIX file into the folder `oxabl-project.oxabl-<version>` with no target
// suffix, so a scenario tells a platform VSIX from a universal one by `server/` in that folder.

const NEW = "99.0.0";
const ID = "oxabl-project.oxabl";
const NO_MESSAGE = ["could not check for updates", "update check failed"];

/** The folders of version NEW in the extensions folder, with whether each holds the server binary. */
function installedNew(profile) {
  return fs
    .readdirSync(profile.extensions)
    .filter((n) => n === `${ID}-${NEW}` || n.startsWith(`${ID}-${NEW}-`))
    .map((n) => ({ folder: n, server: fs.existsSync(path.join(profile.extensions, n, "server", serverBinaryName())), serverDir: fs.existsSync(path.join(profile.extensions, n, "server")) }));
}

const universalName = `oxabl-vscode-${NEW}.vsix`;

export async function updatePlatform(ctx) {
  if (!process.env.OXABL_E2E_OXABL) throw new Error("OXABL_E2E_OXABL must name the oxabl binary");
  const target = hostTarget();
  const platformName = `oxabl-vscode-${NEW}-${target}.vsix`;
  const both = [{ target, vsix: ctx.newerPlatformVsix }, { vsix: ctx.newerVsix }];

  // 1. A universal install and a release with both pairs: the update is the platform VSIX.
  {
    const name = "update-platform-moves";
    const { server, versions, profile } = await session(ctx, name, { mode: "auto", server: { vsixes: both } }, async ({ page }) => {
      await waitForText(page, `oxabl extension updated to v${NEW}`);
      check(`${name}: the "updated to v${NEW}" message appears`, true);
      await screenshot(page, name);
    });
    const now = versions();
    check(`${name}: ${ID}@${NEW} is installed`, now.includes(`${ID}@${NEW}`), now.join(", "));
    check(`${name}: the fake server logged the download of ${platformName}`, server.downloads(platformName) === 1, `${server.downloads(platformName)} downloads`);
    check(`${name}: and of its checksum file`, server.downloads(`${platformName}.sha256`) === 1);
    check(`${name}: the universal VSIX was not downloaded`, server.downloads(universalName) === 0, `${server.downloads(universalName)} downloads`);
    const folders = installedNew(profile);
    check(`${name}: the installed folder of ${NEW} holds server/${serverBinaryName()}`, folders.length >= 1 && folders.every((f) => f.server), JSON.stringify(folders));
  }

  // 2. A universal install and a release with only the universal pair: the update is the universal VSIX.
  {
    const name = "update-platform-universal-only";
    const { server, versions, profile } = await session(ctx, name, { mode: "auto", server: { vsixes: [{ vsix: ctx.newerVsix }] } }, async ({ page }) => {
      await waitForText(page, `oxabl extension updated to v${NEW}`);
      check(`${name}: the "updated to v${NEW}" message appears`, true);
    });
    const now = versions();
    check(`${name}: ${ID}@${NEW} is installed`, now.includes(`${ID}@${NEW}`), now.join(", "));
    check(`${name}: the fake server logged the download of ${universalName}`, server.downloads(universalName) === 1, `${server.downloads(universalName)} downloads`);
    check(`${name}: no platform VSIX was downloaded`, server.downloads(platformName) === 0, `${server.downloads(platformName)} downloads`);
    const folders = installedNew(profile);
    check(`${name}: the installed folder of ${NEW} has no server/ directory`, folders.length >= 1 && folders.every((f) => !f.serverDir), JSON.stringify(folders));
  }

  // 3. A platform install keeps its binary: with both pairs it takes the platform VSIX.
  {
    const name = "update-platform-keeps-binary";
    const { server, versions, profile } = await session(
      ctx,
      name,
      { mode: "auto", vsix: ctx.platformVsix, settings: { "oxabl.enable": false }, server: { vsixes: both } },
      async ({ page }) => {
        await waitForText(page, `oxabl extension updated to v${NEW}`);
        check(`${name}: the "updated to v${NEW}" message appears`, true);
      },
    );
    const now = versions();
    check(`${name}: ${ID}@${NEW} is installed`, now.includes(`${ID}@${NEW}`), now.join(", "));
    check(`${name}: the fake server logged the download of ${platformName}`, server.downloads(platformName) === 1, `${server.downloads(platformName)} downloads`);
    check(`${name}: the universal VSIX was not downloaded`, server.downloads(universalName) === 0, `${server.downloads(universalName)} downloads`);
    const folders = installedNew(profile);
    check(`${name}: the installed folder of ${NEW} holds server/${serverBinaryName()}`, folders.length >= 1 && folders.every((f) => f.server), JSON.stringify(folders));
  }

  // 4. A platform install and a release with only the universal pair: the release is not complete for it.
  {
    const name = "update-platform-needs-its-target";
    const { server, versions, profile } = await session(
      ctx,
      name,
      { mode: "auto", vsix: ctx.platformVsix, settings: { "oxabl.enable": false }, server: { vsixes: [{ vsix: ctx.newerVsix }] } },
      async ({ page, server, profile }) => {
        await waitFor("the release of the newest version at the fake GitHub", () => server.requests.some((r) => r.path.includes(`/releases/tags/oxabl_vscode-v${NEW}`)), { timeout: 60_000, interval: 200 });
        await waitFor("the extension to log the verdict", () => outputLog(profile).includes("is not complete yet"), { timeout: 30_000, interval: 300 }).catch(() => {});
        const hit = await neverShows(page, ["oxabl extension updated", ...NO_MESSAGE], 6_000);
        check(`${name}: no message is shown (no update, no error)`, hit === null, `saw "${hit}"`);
        await screenshot(page, name);
      },
    );
    const log = outputLog(profile);
    check(`${name}: the output channel says the release is not complete`, log.includes(`release oxabl_vscode-v${NEW} has no complete assets yet`) && log.includes(`release v${NEW} is not complete yet`), log.split("\n").filter((l) => l.includes("release")).join(" | "));
    const now = versions();
    check(`${name}: the installed version is unchanged`, now.includes(`${ID}@${ctx.installed}`) && !now.includes(`${ID}@${NEW}`), now.join(", "));
    check(`${name}: no VSIX was downloaded`, server.downloads(universalName) === 0 && server.downloads(platformName) === 0);
    check(`${name}: no folder of ${NEW} exists`, installedNew(profile).length === 0, JSON.stringify(installedNew(profile)));
  }
}
