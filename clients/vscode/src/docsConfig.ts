// Where the documentation view reads the OpenEdge version of a project. Like
// `snippets.ts`, this module has no `vscode` import.

import * as path from "node:path";

import { tomlAssignments } from "./snippets";

const STRING = String.raw`(?:"([^"]*)"|'([^']*)')`;
const VALUE = new RegExp(`^${STRING}`);
const INLINE = new RegExp(String.raw`[{,]\s*(?:proversion|"proversion"|'proversion')\s*=\s*${STRING}`);

/**
 * The `PROVERSION` of the `oxabl.toml` text: `[workspace.preprocessor]`
 * `proversion`, as a plain key, a dotted key or an inline table. `undefined`
 * when the file sets none. A line reader like `keywordCaseOf`, not a TOML parser.
 */
export function proversionOf(toml: string): string | undefined {
  for (const { key, value } of tomlAssignments(toml)) {
    let match: RegExpExecArray | null | undefined;
    if (key === "workspace.preprocessor.proversion") {
      match = VALUE.exec(value);
    } else if (key === "workspace.preprocessor" || key === "workspace") {
      match = INLINE.exec(value);
    }
    const found = match?.[1] ?? match?.[2];
    if (found !== undefined) {
      return found;
    }
  }
  return undefined;
}

/**
 * The `PROVERSION` for a file in `dir`, from the nearest `oxabl.toml` in
 * `dir` or above it. `read` returns the text of a file, or `undefined` when
 * there is none. The nearest file decides, also when it sets no version.
 */
export async function proversionFor(
  dir: string,
  read: (file: string) => Promise<string | undefined>,
): Promise<string | undefined> {
  for (let current = dir; ; current = path.dirname(current)) {
    const text = await read(path.join(current, "oxabl.toml")).catch(() => undefined);
    if (text !== undefined) {
      return proversionOf(text);
    }
    if (path.dirname(current) === current) {
      return undefined;
    }
  }
}

/** The most directories that a `ProversionCache` keeps; a hover in a new directory past it starts the table again. */
const MAX_DIRECTORIES = 256;

/**
 * `proversionFor` with the answer kept for each directory, so a hover reads
 * no file after the first in a directory. The owner calls `clear` when an
 * `oxabl.toml` is created, changed or deleted.
 */
export class ProversionCache {
  private readonly kept = new Map<string, string | undefined>();

  constructor(private readonly read: (file: string) => Promise<string | undefined>) {}

  async get(dir: string): Promise<string | undefined> {
    if (this.kept.has(dir)) {
      return this.kept.get(dir);
    }
    const found = await proversionFor(dir, this.read);
    if (this.kept.size >= MAX_DIRECTORIES) {
      this.kept.clear();
    }
    this.kept.set(dir, found);
    return found;
  }

  clear(): void {
    this.kept.clear();
  }
}
