// The read-only documents of a diff view: which documents the server serves, and the
// file each one shows. Free of any `vscode` import, like `folders.ts`.

import { isAbsolute } from "node:path";

import { isInside } from "./roots";

/**
 * The URI schemes of a read-only view of a file. The old side of a Git diff is a `git:`
 * document, and GitLens makes `gitlens:` documents. Both carry the path of the file in the
 * path of the URI. Any other scheme stays with the grammar.
 */
export const READ_ONLY_SCHEMES: readonly string[] = ["git", "gitlens"];

/** The method that names the file of a read-only document to the server, before its `didOpen`. */
export const READ_ONLY_METHOD = "oxabl/readOnlyDocument";

/**
 * The file that the document at `uri` shows, when the server may serve it: its scheme is a
 * read-only scheme and its path is absolute and inside one of `roots`. The server never reads
 * the URI, so the client is the one that knows what a scheme means.
 */
export function viewedFile(uri: { scheme: string; fsPath: string }, roots: readonly string[]): string | undefined {
  if (!READ_ONLY_SCHEMES.includes(uri.scheme) || !isAbsolute(uri.fsPath)) {
    return undefined;
  }
  return roots.some((root) => isInside(uri.fsPath, root)) ? uri.fsPath : undefined;
}
