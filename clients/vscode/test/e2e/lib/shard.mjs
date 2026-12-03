// Weighted shard partitioning for E2E scenarios (longest-processing-time-first).
// Weights are approximate seconds on a 4-core Linux CI runner so shards finish
// close together instead of bunching heavy scenarios on one runner.

export const SCENARIO_WEIGHTS = {
  "multi-root-removal": 75,
  "lm-tools": 50,
  "docs-view": 40,
  "multi-root-routing": 22,
  "multi-root-failures": 24,
  "multi-root-order-restart": 13,
  outline: 25,
  "build-open": 18,
  "update-skip": 17,
  debug: 17,
  "diff-view": 16,
  "update-throttle": 15,
  "highlight-p": 15,
  "compile-views": 15,
  folding: 15,
  run: 15,
  schema: 14,
  // Seconds on the Windows VM (the two ran once, there): no Linux run was timed.
  bundled: 32,
  "update-platform": 28,
};

const DEFAULT_WEIGHT = 10;

/** Parses `OXABL_E2E_SHARD` (`"<index>/<total>"`, 1-based). Returns null when unset. */
export function parseShardSpec(raw) {
  if (!raw || !raw.trim()) return null;
  const m = /^(\d+)\/(\d+)$/.exec(raw.trim());
  if (!m) throw new Error(`invalid OXABL_E2E_SHARD=${raw} (expected "<index>/<total>", e.g. "1/4")`);
  const index = Number(m[1]);
  const total = Number(m[2]);
  if (total < 1 || index < 1 || index > total) {
    throw new Error(`invalid OXABL_E2E_SHARD=${raw} (index must be between 1 and total)`);
  }
  return { index, total };
}

/**
 * Assigns `scenarios` (`[name, fn]` pairs) into `total` balanced shards using greedy
 * longest-processing-time-first packing, returning the slice for 1-based `index`
 * while preserving the original declaration order within each shard.
 */
export function selectShard(scenarios, index, total, weights = SCENARIO_WEIGHTS) {
  if (total < 1 || index < 1 || index > total) {
    throw new Error(`invalid shard ${index}/${total}`);
  }
  if (total === 1) return [...scenarios];

  const order = scenarios.map((item, pos) => ({
    item,
    pos,
    weight: weights[item[0]] ?? DEFAULT_WEIGHT,
  }));
  order.sort((a, b) => b.weight - a.weight || a.pos - b.pos);

  const loads = Array(total).fill(0);
  const buckets = Array.from({ length: total }, () => []);
  for (const entry of order) {
    let best = 0;
    for (let i = 1; i < total; i++) {
      if (loads[i] < loads[best]) best = i;
    }
    loads[best] += entry.weight;
    buckets[best].push(entry);
  }

  return buckets[index - 1].sort((a, b) => a.pos - b.pos).map((e) => e.item);
}
