// Which files a language model tool may read or compile: the ones below the
// folder of its workspace, after symbolic links are followed. The daemon applies
// the same rule to a path it is given (`Unit::file`); the extension applies it
// first for the files that it opens itself.
//
// Like `roots.ts`, this module is free of any `vscode` import.

import * as fs from "node:fs";
import * as path from "node:path";

import { isInside } from "./roots";

/** `file` with its symbolic links followed, as far as it exists. The part that does not exist is kept as written. */
async function realpathLoose(file: string): Promise<string> {
  try {
    return await fs.promises.realpath(file);
  } catch (err) {
    const parent = path.dirname(file);
    if ((err as NodeJS.ErrnoException).code !== "ENOENT" || parent === file) {
      throw err;
    }
    return path.join(await realpathLoose(parent), path.basename(file));
  }
}

/**
 * The absolute path of `file` (relative to `root`, or absolute) with its links
 * followed, or why it is not below `root`. A file that does not exist is below
 * `root` when the directory it would be in is. The reason never says whether a
 * file outside `root` exists.
 */
export async function resolveInside(root: string | undefined, file: string): Promise<{ path: string } | { error: string }> {
  if (root === undefined) {
    return { error: `${file} cannot be resolved: the window has no workspace folder` };
  }
  const outside = { error: `${file} is outside the workspace folder ${root}: a tool reads only files below it` };
  try {
    const real = await realpathLoose(path.resolve(root, file));
    return isInside(real, await fs.promises.realpath(root)) ? { path: real } : outside;
  } catch {
    // A path that cannot be followed (a loop, a denied directory) is not shown to be inside.
    return outside;
  }
}
