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

/** Whether the server says in `initialize` that it takes `oxabl/readOnlyDocument`. */
export function serverTakesReadOnlyDocuments(capabilities: { experimental?: unknown } | undefined): boolean {
  const experimental = capabilities?.experimental;
  return (
    typeof experimental === "object" &&
    experimental !== null &&
    (experimental as { readOnlyDocuments?: unknown }).readOnlyDocuments === true
  );
}

/** The `textDocument.uri` of the params of a request, as the protocol writes it. */
function documentUriOf(params: unknown): string | undefined {
  if (typeof params !== "object" || params === null) {
    return undefined;
  }
  const document = (params as { textDocument?: unknown }).textDocument;
  if (typeof document !== "object" || document === null) {
    return undefined;
  }
  const uri = (document as { uri?: unknown }).uri;
  return typeof uri === "string" ? uri : undefined;
}

interface DocumentUri {
  scheme: string;
  fsPath: string;
  toString(): string;
}

/**
 * What the client sends of the documents that are not files. The server takes such a document as
 * read-only only after an announcement, and takes it for a buffer otherwise (an older server never
 * announces), so a document goes to the server only when the server has said that it knows the
 * announcement, and only when it shows a file in a root. Its later `didChange` and `didClose` go
 * only when its `didOpen` went.
 */
export class ReadOnlySync {
  private readonly announced = new Set<string>();

  constructor(
    private readonly roots: () => readonly string[],
    private readonly serverTakes: () => boolean,
  ) {}

  /** The file to announce for a document that opens, or `undefined` when the document stays with the grammar. */
  open(uri: DocumentUri): string | undefined {
    const file = this.serverTakes() ? viewedFile(uri, this.roots()) : undefined;
    if (file !== undefined) {
      this.announced.add(uri.toString());
    }
    return file;
  }

  /** Whether the server has the document at `uri`: a file, or a document that was announced. */
  sent(uri: DocumentUri): boolean {
    return uri.scheme === "file" || this.announced.has(uri.toString());
  }

  /**
   * Whether a request with these params goes to the server. A request about a document that is
   * not a file and that the server does not have (an old server, a document outside the roots,
   * an announcement the server refused) would fail there, and the library shows each failure as
   * an error notification. Such a request gets no answer instead. A request that names no
   * document, or a `file:` document, always goes.
   */
  takes(params: unknown): boolean {
    const uri = documentUriOf(params);
    return uri === undefined || uri.startsWith("file:") || this.announced.has(uri);
  }

  /** Forget every announcement: the library sends the open documents again when the client restarts. */
  reset(): void {
    this.announced.clear();
  }

  /** Forget a document that closes. Gives whether the server has it, so its `didClose` goes. */
  close(uri: DocumentUri): boolean {
    return uri.scheme === "file" || this.announced.delete(uri.toString());
  }
}
