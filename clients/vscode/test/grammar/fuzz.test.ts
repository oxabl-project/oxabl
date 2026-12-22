import { mkdirSync, readFileSync, writeFileSync } from "node:fs";
import { createRequire } from "node:module";
import { dirname, join, relative, resolve, sep } from "node:path";
import { fileURLToPath } from "node:url";
import { beforeAll, describe, expect, it } from "vitest";
import * as vsctm from "vscode-textmate";
import * as onig from "vscode-oniguruma";
import { corpusFiles, repoRoot, shapes } from "./inputs";

// Fuzzes the TextMate grammar for a rule stack that grows without bound, and for input that it
// cannot tokenize. It checks no time: `grammar.bench.ts` measures the speed.
//
//   OXABL_FUZZ_SEED     seed of the random generators (default 1); a failure prints it
//   OXABL_FUZZ_SECONDS  time box of each random phase (default 2)
//   OXABL_FUZZ_SCALE    largest size of the pathological shapes (default 10000)
//   OXABL_FUZZ_OUT      directory that receives the worst inputs as files
//   OXABL_FUZZ_LINE_CAP longest line fed to the grammar (default 20000, the editor's
//                       `editor.maxTokenizationLineLength`); 0 feeds every line whole
//
// Replay a failure with `OXABL_FUZZ_SEED=<seed> pnpm vitest run test/grammar/fuzz.test.ts`.

const here = dirname(fileURLToPath(import.meta.url));
const grammarPath = process.env.OXABL_GRAMMAR ?? resolve(here, "../../syntaxes/abl.tmLanguage.json");

const SEED = Number(process.env.OXABL_FUZZ_SEED ?? 1);
const SECONDS = Number(process.env.OXABL_FUZZ_SECONDS ?? 2);
const SCALE = Number(process.env.OXABL_FUZZ_SCALE ?? 10000);
const OUT = process.env.OXABL_FUZZ_OUT;
const LINE_CAP = Number(process.env.OXABL_FUZZ_LINE_CAP ?? 20000);

// Deepest rule stack any input may leave behind. The grammar counts at most 50 nested
// comments or include references (`x-nesting-limit` in the template); a few outer rules
// (a `&GLOBAL-DEFINE`, a string) may sit around them. Real files stay below 10.
const DEPTH_BUDGET = 64;

// Small, fast, seedable generator.
function rng(seed: number) {
  let a = seed >>> 0;
  const next = () => {
    a = (a + 0x6d2b79f5) >>> 0;
    let t = a;
    t = Math.imul(t ^ (t >>> 15), t | 1);
    t ^= t + Math.imul(t ^ (t >>> 7), t | 61);
    return ((t ^ (t >>> 14)) >>> 0) / 4294967296;
  };
  return {
    next,
    int: (n: number) => Math.floor(next() * n),
    pick: <T>(items: readonly T[]): T => items[Math.floor(next() * items.length)],
  };
}
type Rng = ReturnType<typeof rng>;

let grammar: vsctm.IGrammar;
beforeAll(async () => {
  const wasm = readFileSync(createRequire(import.meta.url).resolve("vscode-oniguruma/release/onig.wasm"));
  await onig.loadWASM(wasm.buffer.slice(wasm.byteOffset, wasm.byteOffset + wasm.byteLength));
  const registry = new vsctm.Registry({
    onigLib: Promise.resolve({
      createOnigScanner: (sources: string[]) => new onig.OnigScanner(sources),
      createOnigString: (s: string) => new onig.OnigString(s),
    }),
    loadGrammar: async (scope) =>
      scope === "source.abl" ? vsctm.parseRawGrammar(readFileSync(grammarPath, "utf8"), grammarPath) : null,
  });
  const loaded = await registry.loadGrammar("source.abl");
  if (!loaded) throw new Error(`cannot load ${grammarPath}`);
  grammar = loaded;
});

interface Run {
  maxDepth: number;
  lines: number;
}

function tokenize(text: string): Run {
  const lines = text.split(/\r?\n/);
  let stack = vsctm.INITIAL;
  const run: Run = { maxDepth: 0, lines: lines.length };
  for (const whole of lines) {
    const line = LINE_CAP > 0 ? whole.slice(0, LINE_CAP) : whole;
    stack = grammar.tokenizeLine(line, stack).ruleStack;
    run.maxDepth = Math.max(run.maxDepth, stack.depth);
  }
  return run;
}

interface Finding {
  name: string;
  run: Run;
  input: string;
}
const findings: Finding[] = [];
let deepest: Finding | undefined;
let inputsRun = 0;

// Runs one input, records it, and returns the failures it causes.
function check(name: string, input: string, runs?: Run[]): string[] {
  const run = tokenize(input);
  inputsRun++;
  runs?.push(run);
  const finding = { name, run, input };
  if (!deepest || run.maxDepth > deepest.run.maxDepth) deepest = finding;
  const failures: string[] = [];
  if (run.maxDepth > DEPTH_BUDGET) failures.push(`${name}: rule stack reached depth ${run.maxDepth}, budget ${DEPTH_BUDGET}`);
  if (failures.length) findings.push(finding);
  return failures;
}

function save(label: string, f: Finding | undefined) {
  if (!OUT || !f) return;
  mkdirSync(OUT, { recursive: true });
  writeFileSync(join(OUT, `${label}.txt`), f.input);
}

function summary(label: string) {
  const d = deepest;
  console.log(`${label}: seed ${SEED}, ${inputsRun} inputs; deepest stack ${d?.run.maxDepth} in ${d?.name}`);
  save(`${label}-deepest`, d);
  findings.forEach((f, i) => save(`${label}-finding-${i}`, f));
  deepest = undefined;
  inputsRun = 0;
  findings.length = 0;
}

// Sizes in steps of ten up to the scale, to expose super-linear growth.
function sizes(): number[] {
  const out: number[] = [];
  for (let n = 100; n < SCALE; n *= 10) out.push(n);
  out.push(SCALE);
  return out;
}

describe("pathological shapes", () => {
  it("stay inside the depth budget", () => {
    const failures: string[] = [];
    const depths: string[] = [];
    for (const [name, make] of Object.entries(shapes)) {
      const runs: Run[] = [];
      for (const n of sizes()) failures.push(...check(`${name} x${n}`, make(n), runs));
      depths.push(`${name}: depth ${runs[runs.length - 1].maxDepth}`);
    }
    console.log(`shapes:\n  ${depths.join("\n  ")}`);
    summary("shapes");
    expect(failures, failures.join("\n")).toEqual([]);
  }, 600_000);
});

const WORDS = [
  "DEFINE", "VARIABLE", "AS", "INTEGER", "CHARACTER", "NO-UNDO", "FOR", "EACH", "FIND", "FIRST", "WHERE", "NO-LOCK",
  "IF", "THEN", "ELSE", "DO", ":", "END", ".", "PROCEDURE", "FUNCTION", "RETURNS", "METHOD", "CLASS", "INTERFACE",
  "USING", "RETURN", "MESSAGE", "VIEW-AS", "ALERT-BOX", "TEMP-TABLE", "FIELD", "INDEX", "&IF", "&THEN", "&ELSE",
  "&ENDIF", "&SCOPED-DEFINE", "&GLOBAL-DEFINE", "{&x}", "{inc.i", "}", "/*", "*/", "//", "~", "~\"", "\"", "'", '":U',
  "(", ")", "[", "]", ",", "=", "<>", "+", "-", "*", "/", "@", "#", "$", "%", "\\", "|", "?", "!", "0x1F", "1.5e3",
  "a.b", "a:b", "a-b", "NEW", "VOID", "PUBLIC", "STATIC", "DATASET", "BUFFER", "HANDLE", "LIKE", "EXTENT", "INITIAL",
  "ON", "ERROR", "UNDO", "RETRY", "CATCH", "FINALLY", "THROW", "REPEAT", "WHILE", "CASE", "WHEN", "OTHERWISE",
  "{1}", "{*}", "{&*}", "&ANALYZE-SUSPEND", "&ANALYZE-RESUME", "&UNDEFINE", "&MESSAGE",
];

function corpusTokens(files: string[]): string[] {
  const tokens = new Set<string>(WORDS);
  for (const file of files) {
    for (const t of readFileSync(file, "latin1").match(/[A-Za-z0-9_&{}-]+|\S/g) ?? []) {
      if (t.length <= 40) tokens.add(t);
    }
  }
  return [...tokens];
}

const SEPARATORS = [" ", " ", " ", "\n", "\n", "", "\t", ". ", ".\n", ": ", ":\n"];

function randomTokens(r: Rng, tokens: string[]): string {
  const count = 1 + r.int(400);
  let out = "";
  for (let i = 0; i < count; i++) out += r.pick(tokens) + r.pick(SEPARATORS);
  return out;
}

const NOISE = ["/*", "*/", "~", '"', "'", "{", "}", "{&", "&IF", "-", ":", ".", "\n", " ", "\t", "(", ")", "\u0000", "é"];

function mutate(r: Rng, text: string): string {
  const rounds = 1 + r.int(20);
  let t = text;
  for (let i = 0; i < rounds && t.length > 0; i++) {
    const at = r.int(t.length);
    switch (r.int(7)) {
      case 0:
        t = t.slice(0, at) + r.pick(NOISE) + t.slice(at);
        break;
      case 1:
        t = t.slice(0, at) + t.slice(at + 1 + r.int(20));
        break;
      case 2: {
        const len = 1 + r.int(200);
        t = t.slice(0, at) + t.slice(at, at + len).repeat(2 + r.int(10)) + t.slice(at + len);
        break;
      }
      case 3:
        t = t.slice(0, at) + r.pick(NOISE).repeat(1 + r.int(20)) + t.slice(at);
        break;
      case 4: {
        const other = r.int(t.length);
        const len = 1 + r.int(300);
        t = t.slice(0, at) + t.slice(other, other + len) + t.slice(at);
        break;
      }
      case 5:
        // Join lines, so a long line carries the constructs of many.
        t = t.replace(/\n/g, r.pick([" ", "", "\t"]));
        break;
      default:
        t = t.slice(0, at) + r.pick(NOISE) + t.slice(at + 1);
    }
  }
  return t;
}

function timeBox(seconds: number, body: () => void) {
  const end = performance.now() + seconds * 1000;
  while (performance.now() < end) body();
}

describe("random inputs", () => {
  const files = corpusFiles();
  const tokens = corpusTokens(files);
  const texts = files.map((f) => readFileSync(f, "latin1")).filter((t) => t.length > 0);

  it("random corpus tokens stay inside the depth budget", () => {
    const r = rng(SEED);
    const failures: string[] = [];
    let i = 0;
    timeBox(SECONDS, () => failures.push(...check(`tokens #${i++} (seed ${SEED})`, randomTokens(r, tokens))));
    summary("tokens");
    expect(failures.slice(0, 20), failures.slice(0, 20).join("\n")).toEqual([]);
  }, 3_600_000);

  it("mutated corpus files stay inside the depth budget", () => {
    const r = rng(SEED + 1);
    const failures: string[] = [];
    let i = 0;
    timeBox(SECONDS, () => {
      const base = r.pick(texts);
      failures.push(...check(`mutation #${i++} (seed ${SEED + 1})`, mutate(r, base)));
    });
    summary("mutations");
    expect(failures.slice(0, 20), failures.slice(0, 20).join("\n")).toEqual([]);
  }, 3_600_000);

  it("a stray opener in a real file stays inside the depth budget", () => {
    // What a developer types before they close it: one unbalanced token, the rest of the file below it.
    const openers = ["/*", "*/", "{", "{&", '"', "'", "~", "(", "&IF a &THEN", "DO:", "// ", "/* /*", "{&a"];
    const r = rng(SEED + 2);
    const failures: string[] = [];
    let i = 0;
    timeBox(SECONDS, () => {
      const lines = r.pick(texts).split(/\r?\n/);
      const at = r.int(lines.length);
      const opener = r.pick(openers);
      lines[at] = lines[at].slice(0, r.int(lines[at].length + 1)) + opener + lines[at].slice(r.int(lines[at].length + 1));
      failures.push(...check(`stray ${JSON.stringify(opener)} #${i++} (seed ${SEED + 2})`, lines.join("\n")));
    });
    summary("stray");
    expect(failures.slice(0, 20), failures.slice(0, 20).join("\n")).toEqual([]);
  }, 3_600_000);

  it("keeps the corpus inside the depth budget after the fuzz", () => {
    const name = (f: string) => relative(repoRoot, f).split(sep).join("/");
    const failures: string[] = [];
    for (const f of files.slice(0, 40)) failures.push(...check(name(f), readFileSync(f, "latin1")));
    expect(failures, failures.join("\n")).toEqual([]);
  });
});
