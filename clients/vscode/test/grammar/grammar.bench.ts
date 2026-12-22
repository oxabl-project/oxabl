// What the TextMate grammars cost on vscode-textmate and vscode-oniguruma, the engine of VS Code:
// `pnpm bench`. A slow pattern shows as one slow input.
import { readFileSync } from "node:fs";
import { createRequire } from "node:module";
import { resolve } from "node:path";
import * as vsctm from "vscode-textmate";
import * as onig from "vscode-oniguruma";
import { bench, describe } from "vitest";
import { corpusFiles, dfCorpusFiles, repoRoot, shapes } from "./inputs";

const wasm = readFileSync(createRequire(import.meta.url).resolve("vscode-oniguruma/release/onig.wasm"));
await onig.loadWASM(wasm.buffer.slice(wasm.byteOffset, wasm.byteOffset + wasm.byteLength));

async function load(scope: string, file: string): Promise<vsctm.IGrammar> {
  const path = resolve(repoRoot, "clients/vscode/syntaxes", file);
  const registry = new vsctm.Registry({
    onigLib: Promise.resolve({
      createOnigScanner: (sources: string[]) => new onig.OnigScanner(sources),
      createOnigString: (s: string) => new onig.OnigString(s),
    }),
    loadGrammar: async (name) => (name === scope ? vsctm.parseRawGrammar(readFileSync(path, "utf8"), path) : null),
  });
  const grammar = await registry.loadGrammar(scope);
  if (!grammar) throw new Error(`cannot load ${path}`);
  return grammar;
}

const abl = await load("source.abl", "abl.tmLanguage.json");
const df = await load("source.df", "df.tmLanguage.json");

function tokenize(grammar: vsctm.IGrammar, lines: string[]) {
  let stack = vsctm.INITIAL;
  for (const line of lines) stack = grammar.tokenizeLine(line, stack).ruleStack;
}

const read = (files: string[]) => files.map((f) => readFileSync(f, "latin1").split(/\r?\n/));
const ablTexts = read(corpusFiles());
const dfTexts = read(dfCorpusFiles());
// The editor tokenizes no line past this (`editor.maxTokenizationLineLength`).
const LINE_CAP = 20_000;
const few = { iterations: 3, time: 0, warmupIterations: 1, warmupTime: 0 };

describe("corpus", () => {
  bench("every ABL file of the repository", () => ablTexts.forEach((lines) => tokenize(abl, lines)), few);
  bench("every .df file of the repository", () => dfTexts.forEach((lines) => tokenize(df, lines)), few);
});

describe("pathological shapes, size 10,000", () => {
  for (const [name, make] of Object.entries(shapes)) {
    const lines = make(10_000).split(/\r?\n/).map((line) => line.slice(0, LINE_CAP));
    bench(name, () => tokenize(abl, lines), few);
  }
});

// The scanner caches of the engine must not slow a normal file down after hostile input.
describe("corpus after the shapes", () => {
  bench("every ABL file of the repository", () => ablTexts.forEach((lines) => tokenize(abl, lines)), few);
});
