// The inputs of the grammar fuzz test and of the grammar benchmark.
import { readdirSync, statSync } from "node:fs";
import { dirname, extname, join, resolve } from "node:path";
import { fileURLToPath } from "node:url";

export const repoRoot = resolve(dirname(fileURLToPath(import.meta.url)), "../../../..");

const EXTENSIONS = new Set([".p", ".w", ".cls", ".i", ".v", ".abl"]);
const SKIP_DIRS = new Set(["target", "node_modules"]);

// Every ABL file under resources/ and under a tests/ directory of a crate.
export function corpusFiles(): string[] {
  const found: string[] = [];
  const walk = (dir: string, inTests: boolean) => {
    for (const name of readdirSync(dir)) {
      if (SKIP_DIRS.has(name)) continue;
      const path = join(dir, name);
      if (statSync(path).isDirectory()) {
        walk(path, inTests || name === "tests");
      } else if (inTests && EXTENSIONS.has(extname(name).toLowerCase())) {
        found.push(path);
      }
    }
  };
  walk(join(repoRoot, "resources"), true);
  const crates = join(repoRoot, "crates");
  for (const name of readdirSync(crates)) {
    const path = join(crates, name);
    if (statSync(path).isDirectory()) walk(path, false);
  }
  return found.sort();
}

// Every `.df` file under crates/: the fixtures of the schema parser and the rules, and the metaschema.
export function dfCorpusFiles(): string[] {
  const found: string[] = [];
  const walk = (dir: string) => {
    for (const name of readdirSync(dir)) {
      if (SKIP_DIRS.has(name)) continue;
      const path = join(dir, name);
      if (statSync(path).isDirectory()) walk(path);
      else if (extname(name).toLowerCase() === ".df") found.push(path);
    }
  };
  walk(join(repoRoot, "crates"));
  return found.sort();
}

// Pathological shapes. Each takes a size n and returns a whole input.
const rep = (s: string, n: number) => s.repeat(n);
export const shapes: Record<string, (n: number) => string> = {
  "open comments, one line": (n) => rep("/*", n),
  "open comments, one per line": (n) => rep("/*\n", n),
  "nested comments with text": (n) => rep("/* a ", n) + rep(" */", n),
  "closed comments, one line": (n) => rep("/* a */ ", n),
  "unbalanced double quote": (n) => `x = "${rep("a", n)}`,
  "unbalanced single quote": (n) => `x = '${rep("a", n)}`,
  "unbalanced quotes, one per line": (n) => rep('"a\n', n),
  "quotes alternating": (n) => rep(`"'`, n),
  "long run of tildes": (n) => rep("~", n),
  "tildes before quote": (n) => `x = "${rep("~", n)}"`,
  "tilde quote pairs": (n) => `x = "${rep('~"', n)}`,
  "open include refs": (n) => rep("{", n),
  "open preprocessor refs": (n) => rep("{&", n),
  "preprocessor refs, closed": (n) => rep("{&a}", n),
  "nested include refs": (n) => rep("{a ", n) + rep("}", n),
  "open include refs, one per line": (n) => rep("{a\n", n),
  "strings in open include refs": (n) => "{a " + rep('{"b" ', n),
  "nested preprocessor refs": (n) => rep("{&a ", n) + rep("}", n),
  "nested refs, one per line": (n) => rep("{&a\n", n),
  "&IF run": (n) => rep("&IF ", n),
  "&IF nest, one per line": (n) => rep("&IF a &THEN\n", n),
  "&IF nest with ELSE": (n) => rep("&IF a &THEN\n&ELSE\n", n) + rep("&ENDIF\n", n),
  "&SCOPED-DEFINE run": (n) => rep("&SCOPED-DEFINE a ", n),
  "&SCOPED-DEFINE run, continued": (n) => rep("&SCOPED-DEFINE a ~\n", n),
  "open include refs in a define": (n) => "&GLOBAL-DEFINE a {b " + rep("{", n),
  "open comments in a define, continued": (n) => rep("&GLOBAL-DEFINE a /* ~\n", n),
  "hyphen run": (n) => rep("-", n),
  "hyphenated name": (n) => rep("a-", n) + "b",
  "keyword hyphen chain": (n) => rep("no-undo-", n),
  "colon run": (n) => rep(":", n),
  "colon names": (n) => rep("a:", n),
  "period run": (n) => rep(".", n),
  "period names": (n) => rep("a.", n),
  "slash star run": (n) => rep("/", n) + rep("*", n),
  "star slash run": (n) => rep("*/", n),
  "block comment lines": (n) => "/*\n" + rep("a\n", n),
  "dots and colons": (n) => rep(".:", n),
  "digits and dots": (n) => rep("1.", n),
  "long numeric": (n) => rep("1", n),
  "long identifier": (n) => rep("a", n),
  "long spaces": (n) => `x${rep(" ", n)}y`,
  "long whitespace tail": (n) => `x = 1.${rep(" ", n)}`,
  "long tabs": (n) => rep("\t", n),
  "long line of operators": (n) => rep("+ - * / < > = <> >= <= ", n),
  "parentheses": (n) => rep("(", n) + rep(")", n),
  "parentheses, one per line": (n) => rep("(\n", n),
  "brackets": (n) => rep("[", n),
  "block nesting": (n) => rep("DO:\n", n) + rep("END.\n", n),
  "block nesting, one line": (n) => rep("DO: ", n) + rep("END. ", n),
  "block nesting, unclosed": (n) => rep("IF a THEN DO:\n", n),
  "procedure nesting": (n) => rep("PROCEDURE p:\n", n),
  "function nesting": (n) => rep("FUNCTION f RETURNS INTEGER ():\n", n),
  "method nesting": (n) => rep("METHOD PUBLIC VOID m():\n", n),
  "class nesting": (n) => rep("CLASS c:\n", n),
  "define without end": (n) => rep("DEFINE VARIABLE a AS INTEGER ", n),
  "define chain": (n) => "DEFINE " + rep("VARIABLE ", n),
  "generic type nesting": (n) => "DEFINE VARIABLE a AS A" + rep("<B", n) + rep(">", n) + ".",
  "for each nest": (n) => rep("FOR EACH a:\n", n),
  "string with colon suffix": (n) => rep('"a":U ', n),
  "unicode": (n) => rep("é€𝄞", n),
  "nul and control": (n) => rep("\u0000\u0001\u0007", n),
  "carriage returns": (n) => rep("a\r", n),
};
