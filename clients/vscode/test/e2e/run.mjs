// End-to-end test of the packaged extension in a real VS Code.
//   xvfb-run -a pnpm run test:e2e     (Linux; macOS and Windows need no display server)
// OXABL_E2E_SCENARIOS=highlight,markdown runs a subset (name prefixes);
// OXABL_E2E_SHARD=1/4 runs shard 1 of 4 (balanced by scenario weight);
// OXABL_E2E_JOBS=4 runs 4 parallel workers locally (each with its own xvfb-run);
// OXABL_E2E_VSIX=<file> tests that VSIX instead of packaging the tree.
import { SHOTS_DIR, WORK_DIR } from "./lib/paths.mjs";
import cp from "node:child_process";
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";
import { check, failures, total } from "./lib/report.mjs";
import { parseShardSpec, selectShard } from "./lib/shard.mjs";
import { manifestVersion, newerPlatformVsix, newerVsix, packagedVsix, platformVsix } from "./lib/vsix.mjs";
import { VSCODE_VERSION, downloadVSCode, leakedProcesses, prepareVsixTemplate, takeProfiles } from "./lib/vscode.mjs";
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
import { bundled } from "./scenarios/bundled.mjs";
import { highlightCls, highlightP, markdown } from "./scenarios/highlight.mjs";
import {
  multiRootFailures,
  multiRootOrderRestart,
  multiRootRemoval,
  multiRootRouting,
} from "./scenarios/multi-root.mjs";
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
import { updatePlatform } from "./scenarios/update-platform.mjs";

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
  ["multi-root-routing", multiRootRouting],
  ["multi-root-removal", multiRootRemoval],
  ["multi-root-order-restart", multiRootOrderRestart],
  ["multi-root-failures", multiRootFailures],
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
  ["update-platform", updatePlatform],
  ["bundled", bundled],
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

const shardSpec = parseShardSpec(process.env.OXABL_E2E_SHARD);
const rawJobs = Number(process.env.OXABL_E2E_JOBS ?? "1");
if (!Number.isInteger(rawJobs) || rawJobs < 1) {
  console.error(`invalid OXABL_E2E_JOBS=${process.env.OXABL_E2E_JOBS} (expected a positive integer)`);
  process.exit(2);
}

const wanted = (process.env.OXABL_E2E_SCENARIOS ?? "").split(",").map((s) => s.trim()).filter(Boolean);
const filtered = [...SCENARIOS, ...(wanted.length ? OPT_IN : [])].filter(
  ([n]) => wanted.length === 0 || wanted.some((w) => n.startsWith(w)),
);
if (filtered.length === 0) {
  console.error(`no scenario matches OXABL_E2E_SCENARIOS=${process.env.OXABL_E2E_SCENARIOS}`);
  process.exit(2);
}

if (rawJobs > 1 && !shardSpec) {
  const started = Date.now();
  fs.rmSync(SHOTS_DIR, { recursive: true, force: true });
  fs.mkdirSync(SHOTS_DIR, { recursive: true });
  fs.rmSync(`${WORK_DIR}/profiles`, { recursive: true, force: true });

  console.log(`VS Code ${VSCODE_VERSION}`);
  const exe = await downloadVSCode();
  const vsix = packagedVsix();
  const installed = manifestVersion(vsix);
  console.log(`VSIX under test: ${vsix} (v${installed})`);
  const templateDir = prepareVsixTemplate(exe, vsix);
  const newer = filtered.some(([n]) => n.startsWith("update")) ? newerVsix("99.0.0") : null;
  // One build for all workers: `package-vsix.sh --target` stages the binary in one folder of the tree.
  const needsPlatform = filtered.some(([n]) => n === "bundled" || n === "update-platform");
  if (needsPlatform && !process.env.OXABL_E2E_OXABL) {
    console.error("the scenarios bundled and update-platform need OXABL_E2E_OXABL");
    process.exit(2);
  }
  const platform = needsPlatform ? platformVsix(process.env.OXABL_E2E_OXABL) : null;
  const newerPlatform = filtered.some(([n]) => n === "update-platform") ? newerPlatformVsix("99.0.0") : null;

  const workers = Math.min(rawJobs, filtered.length);
  const hasXvfb = cp.spawnSync("which", ["xvfb-run"], { stdio: "ignore" }).status === 0;
  // Only an X11 or Wayland host needs a display server.
  if (process.platform === "linux" && !hasXvfb && !process.env.DISPLAY) {
    console.error("test:e2e needs xvfb-run or DISPLAY. Run it as: xvfb-run -a pnpm run test:e2e");
    process.exit(2);
  }
  const script = fileURLToPath(import.meta.url);
  const baseRuntime = process.env.OXABL_E2E_RUNTIME ? path.resolve(process.env.OXABL_E2E_RUNTIME) : null;
  console.log(`running ${filtered.length} scenarios across ${workers} parallel workers`);

  const runs = Array.from({ length: workers }, (_, i) => {
    const id = i + 1;
    const workerEnv = {
      ...process.env,
      OXABL_E2E_SHARD: `${id}/${workers}`,
      OXABL_E2E_JOBS: "1",
      OXABL_E2E_VSIX: vsix,
      OXABL_E2E_EXT_TEMPLATE: templateDir,
      OXABL_E2E_EXT_TEMPLATE_VSIX: vsix,
      OXABL_E2E_WORK_DIR: path.join(WORK_DIR, `worker-${id}`),
      OXABL_E2E_SHOTS_DIR: SHOTS_DIR,
      OXABL_E2E_KEEP_SHOTS: "1",
    };
    if (newer) workerEnv.OXABL_E2E_NEWER_VSIX = newer;
    if (platform) workerEnv.OXABL_E2E_PLATFORM_VSIX = platform;
    if (newerPlatform) workerEnv.OXABL_E2E_NEWER_PLATFORM_VSIX = newerPlatform;
    if (baseRuntime) {
      const rt = path.join(baseRuntime, `w${id}`);
      fs.mkdirSync(rt, { recursive: true, mode: 0o700 });
      workerEnv.OXABL_E2E_RUNTIME = rt;
    }
    const [cmd, args] = hasXvfb
      ? // Workers that start together with a plain `-a` can take one display, and the first to end stops it.
        ["xvfb-run", ["-a", "-n", String(100 + id * 10), process.execPath, script]]
      : [process.execPath, [script]];
    return new Promise((resolve) => {
      const child = cp.spawn(cmd, args, { env: workerEnv, stdio: ["ignore", "pipe", "pipe"] });
      const chunks = [];
      child.stdout.on("data", (d) => chunks.push(d));
      child.stderr.on("data", (d) => chunks.push(d));
      child.on("close", (code) => resolve({ id, code: code ?? 1, output: Buffer.concat(chunks).toString("utf8") }));
    });
  });

  const results = await Promise.all(runs);
  let failedWorkers = 0;
  for (const r of results) {
    console.log(`\n===== worker ${r.id}/${workers} (exit ${r.code}) =====`);
    process.stdout.write(r.output);
    if (r.code !== 0) failedWorkers++;
  }
  console.log(`\n${workers - failedWorkers}/${workers} workers passed in ${((Date.now() - started) / 1000).toFixed(0)}s`);
  console.log(`screenshots: ${SHOTS_DIR}`);
  process.exit(failedWorkers ? 1 : 0);
}

// Only an X11 or Wayland host needs a display server; Windows and macOS have their own windowing.
if (process.platform === "linux" && !process.env.DISPLAY) {
  console.error("test:e2e needs a display. Run it as: xvfb-run -a pnpm run test:e2e");
  process.exit(2);
}

const selected = shardSpec ? selectShard(filtered, shardSpec.index, shardSpec.total) : filtered;
if (selected.length === 0) {
  console.log(`shard ${shardSpec.index}/${shardSpec.total} has no scenarios to run`);
  process.exit(0);
}

const started = Date.now();
if (process.env.OXABL_E2E_KEEP_SHOTS !== "1") {
  fs.rmSync(SHOTS_DIR, { recursive: true, force: true });
}
fs.rmSync(`${WORK_DIR}/profiles`, { recursive: true, force: true });

console.log(`VS Code ${VSCODE_VERSION}`);
if (shardSpec) {
  console.log(`shard ${shardSpec.index}/${shardSpec.total}: ${selected.length}/${filtered.length} scenarios (${selected.map(([n]) => n).join(", ")})`);
}
const exe = await downloadVSCode();
const vsix = packagedVsix();
const installed = manifestVersion(vsix);
console.log(`VSIX under test: ${vsix} (v${installed})`);
prepareVsixTemplate(exe, vsix);
const ctx = { exe, vsix, installed };
if (selected.some(([n]) => n.startsWith("update"))) ctx.newerVsix = newerVsix("99.0.0");
// The scenarios of a platform VSIX package the real binary (OXABL_E2E_OXABL) as the release pipeline does.
if (selected.some(([n]) => n === "bundled" || n === "update-platform")) {
  if (!process.env.OXABL_E2E_OXABL) {
    console.error("the scenarios bundled and update-platform need OXABL_E2E_OXABL");
    process.exit(2);
  }
  ctx.platformVsix = platformVsix(process.env.OXABL_E2E_OXABL);
  console.log(`platform VSIX: ${ctx.platformVsix}`);
  if (selected.some(([n]) => n === "update-platform")) ctx.newerPlatformVsix = newerPlatformVsix("99.0.0");
}

for (const [name, fn] of selected) {
  const t = Date.now();
  console.log(`\n== ${name}`);
  try {
    await fn(ctx);
  } catch (err) {
    check(`${name}: scenario ran to the end`, false, err instanceof Error ? err.message : String(err));
  }
  // A scan that cannot list the processes has not shown that none is left: the check fails.
  let leaked = [];
  let scanError = null;
  try {
    leaked = await leakedProcesses(takeProfiles());
  } catch (err) {
    scanError = err instanceof Error ? err.message : String(err);
  }
  check(
    `${name}: no process of the scenario is left running`,
    scanError === null && leaked.length === 0,
    scanError === null
      ? `killed ${leaked.map((l) => `${l.pid} ${l.cmd.slice(0, 120)}`).join("; ")}`
      : `not established, the processes cannot be listed: ${scanError}`,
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
