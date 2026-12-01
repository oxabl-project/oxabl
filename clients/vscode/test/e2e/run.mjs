// End-to-end test of the packaged extension in a real VS Code.
//   xvfb-run -a pnpm run test:e2e
// OXABL_E2E_SCENARIOS=highlight,markdown runs a subset (name prefixes);
// OXABL_E2E_VSIX=<file> tests that VSIX instead of packaging the tree.
import { SHOTS_DIR, WORK_DIR } from "./lib/paths.mjs";
import fs from "node:fs";
import { check, failures, total } from "./lib/report.mjs";
import { manifestVersion, newerVsix, packagedVsix } from "./lib/vsix.mjs";
import { VSCODE_VERSION, downloadVSCode, leakedProcesses, takeProfiles } from "./lib/vscode.mjs";
import {
  buildBesideSource,
  buildBinaryChanged,
  buildBurstDisk,
  buildBurstSave,
  buildConfigRefused,
  buildDiagnostic,
  buildExternalPreemption,
  buildInstall,
  buildInstallBadChecksum,
  installNoProject,
  quietNoProject,
  buildOpen,
  buildTooOld,
  buildUnkeyed,
  buildTooOldManaged,
  buildSaveKeepsItsBuild,
  buildUntrusted,
  cliUpdateAuto,
  cliUpdateCheckFails,
  cliUpdateManualCurrent,
  cliUpdateNotify,
  cliUpdateUnmanaged,
} from "./scenarios/build.mjs";
import { highlightCls, highlightP, markdown } from "./scenarios/highlight.mjs";
import { multiRoot } from "./scenarios/multi-root.mjs";
import { definition } from "./scenarios/definition.mjs";
import { references } from "./scenarios/references.mjs";
import { hierarchy } from "./scenarios/hierarchy.mjs";
import { referenceLenses } from "./scenarios/reference-lenses.mjs";
import { documentHighlight } from "./scenarios/document-highlight.mjs";
import { folding } from "./scenarios/folding.mjs";
import { compileViews } from "./scenarios/compile-views.mjs";
import { runProgram, runUntrusted } from "./scenarios/run.mjs";
import { debugProgram, debugUntrusted } from "./scenarios/debug.mjs";
import { expandedUnit } from "./scenarios/expanded-unit.mjs";
import { includeContext } from "./scenarios/include-context.mjs";
import { lmTools } from "./scenarios/lm-tools.mjs";
import { inlayHints } from "./scenarios/inlay-hints.mjs";
import { semanticTokens } from "./scenarios/semantic-tokens.mjs";
import { diffView, diffViewOldServer } from "./scenarios/diff-view.mjs";
import { inactiveRegions } from "./scenarios/inactive-regions.mjs";
import { outline } from "./scenarios/outline.mjs";
import { schema, schemaConfigAbove } from "./scenarios/schema.mjs";
import { snippets } from "./scenarios/snippets.mjs";
import { completion } from "./scenarios/completion.mjs";
import { callFill } from "./scenarios/call-fill.mjs";
import { docsView } from "./scenarios/docs-view.mjs";
import { serverCrashLoop, serverSoak } from "./scenarios/server.mjs";
import {
  updateAuto,
  updateAutoUpdateOff,
  updateChecksum,
  updateInstalledReload,
  updateManualNoTags,
  updateNotify,
  updateSkip,
  updateNothingNewer,
  updateServerError,
  updateThrottle,
  updateTwoProfiles,
} from "./scenarios/update.mjs";

const SCENARIOS = [
  ["highlight-p", highlightP],
  ["highlight-cls", highlightCls],
  ["markdown", markdown],
  ["outline", outline],
  ["include-context", includeContext],
  ["expanded-unit", expandedUnit],
  ["compile-views", compileViews],
  ["run", runProgram],
  ["run-untrusted", runUntrusted],
  ["debug", debugProgram],
  ["debug-untrusted", debugUntrusted],
  ["inactive-regions", inactiveRegions],
  ["definition", definition],
  ["multi-root", multiRoot],
  ["references", references],
  ["hierarchy", hierarchy],
  ["reference-lenses", referenceLenses],
  ["inlay-hints", inlayHints],
  ["semantic-tokens", semanticTokens],
  ["diff-view", diffView],
  ["diff-view-old-server", diffViewOldServer],
  ["schema", schema],
  ["schema-config-above", schemaConfigAbove],
  ["document-highlight", documentHighlight],
  ["folding", folding],
  ["snippets", snippets],
  ["completion", completion],
  ["call-fill", callFill],
  ["docs-view", docsView],
  ["lm-tools", lmTools],
  ["update-auto", updateAuto],
  ["update-checksum", updateChecksum],
  ["update-notify", updateNotify],
  ["update-skip", updateSkip],
  ["update-none", updateNothingNewer],
  ["update-error", updateServerError],
  ["update-autoupdate-off", updateAutoUpdateOff],
  ["update-throttle", updateThrottle],
  ["update-installed-reload", updateInstalledReload],
  ["update-manual-no-tags", updateManualNoTags],
  ["update-two-profiles", updateTwoProfiles],
  ["build-open", buildOpen],
  ["build-save-keeps-its-build", buildSaveKeepsItsBuild],
  ["build-burst-save", buildBurstSave],
  ["build-burst-disk", buildBurstDisk],
  ["build-beside-source", buildBesideSource],
  ["build-config-refused", buildConfigRefused],
  ["build-diagnostic", buildDiagnostic],
  ["build-untrusted", buildUntrusted],
  ["build-external-preemption", buildExternalPreemption],
  ["build-unkeyed", buildUnkeyed],
  ["build-too-old", buildTooOld],
  ["build-too-old-managed", buildTooOldManaged],
  ["build-binary-changed", buildBinaryChanged],
  ["build-install", buildInstall],
  ["build-install-bad-checksum", buildInstallBadChecksum],
  ["install-no-project", installNoProject],
  ["quiet-no-project", quietNoProject],
  ["cli-update-auto", cliUpdateAuto],
  ["cli-update-notify", cliUpdateNotify],
  ["cli-update-unmanaged", cliUpdateUnmanaged],
  ["cli-update-check-fails", cliUpdateCheckFails],
  ["cli-update-manual-current", cliUpdateManualCurrent],
];

// Measurements, not checks of the product's output: they run only when named in
// OXABL_E2E_SCENARIOS (see scenarios/server.mjs for their settings).
const OPT_IN = [
  ["server-crash-loop", serverCrashLoop],
  ["server-soak", serverSoak],
];

if (!process.env.DISPLAY) {
  console.error("test:e2e needs a display. Run it as: xvfb-run -a pnpm run test:e2e");
  process.exit(2);
}

const wanted = (process.env.OXABL_E2E_SCENARIOS ?? "").split(",").map((s) => s.trim()).filter(Boolean);
const selected = [...SCENARIOS, ...(wanted.length ? OPT_IN : [])].filter(
  ([n]) => wanted.length === 0 || wanted.some((w) => n.startsWith(w)),
);
if (selected.length === 0) {
  console.error(`no scenario matches OXABL_E2E_SCENARIOS=${process.env.OXABL_E2E_SCENARIOS}`);
  process.exit(2);
}

const started = Date.now();
fs.rmSync(SHOTS_DIR, { recursive: true, force: true });
fs.rmSync(`${WORK_DIR}/profiles`, { recursive: true, force: true });

console.log(`VS Code ${VSCODE_VERSION}`);
const exe = await downloadVSCode();
const vsix = packagedVsix();
const installed = manifestVersion(vsix);
console.log(`VSIX under test: ${vsix} (v${installed})`);
const ctx = { exe, vsix, installed };
if (selected.some(([n]) => n.startsWith("update"))) ctx.newerVsix = newerVsix("99.0.0");

for (const [name, fn] of selected) {
  const t = Date.now();
  console.log(`\n== ${name}`);
  try {
    await fn(ctx);
  } catch (err) {
    check(`${name}: scenario ran to the end`, false, err instanceof Error ? err.message : String(err));
  }
  const leaked = await leakedProcesses(takeProfiles());
  check(
    `${name}: no process of the scenario is left running`,
    leaked.length === 0,
    `killed ${leaked.map((l) => `${l.pid} ${l.cmd.slice(0, 120)}`).join("; ")}`,
  );
  console.log(`   (${((Date.now() - t) / 1000).toFixed(1)}s)`);
}

const failed = failures();
console.log(`\n${total() - failed.length}/${total()} checks passed in ${((Date.now() - started) / 1000).toFixed(0)}s`);
console.log(`screenshots: ${SHOTS_DIR}`);
if (failed.length) {
  console.log(`failed:\n${failed.map((f) => `  - ${f.name}`).join("\n")}`);
}
process.exit(failed.length ? 1 : 0);
