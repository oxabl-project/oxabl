// The `.df` documents: which of them the server takes. Free of any `vscode` import, like
// `readOnly.ts`.
//
// An older server has no idea of a `.df` document: it would take the text for an ABL buffer and
// report ABL findings for it. So a `.df` document goes to the server only when the server says in
// `initialize` that it takes them (`experimental.dfDocuments`).

/** The language id of a `.df` file. */
export const DF_LANGUAGE_ID = "df";

/** Whether the server says in `initialize` that it takes `.df` documents. */
export function serverTakesDfDocuments(capabilities: { experimental?: unknown } | undefined): boolean {
  const experimental = capabilities?.experimental;
  return (
    typeof experimental === "object" &&
    experimental !== null &&
    (experimental as { dfDocuments?: unknown }).dfDocuments === true
  );
}

/** Whether the path of a URI ends in `.df`, in any case. The query and the fragment are no part of it. */
export function isDfUri(uri: string): boolean {
  const end = uri.search(/[?#]/);
  const path = end < 0 ? uri : uri.slice(0, end);
  return path.toLowerCase().endsWith(".df");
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

interface DfCandidate {
  languageId: string;
  uri: { toString(): string };
}

/**
 * What the client sends of the `.df` documents. A document is a `.df` document when its language
 * is `df` or its path ends in `.df` (the server's own rule). The events of such a document
 * (`didOpen`, `didChange`, `didSave`, `didClose`) go only to a server that takes them, and a
 * request about one gets no answer from a server that does not: it would fail there, and the
 * library shows each failure as an error notification. A document of any other kind always goes.
 */
export class DfDocuments {
  private readonly opened = new Set<string>();

  constructor(private readonly serverTakes: () => boolean) {}

  /** Whether the document is a `.df` document. */
  isDf(document: DfCandidate): boolean {
    return document.languageId === DF_LANGUAGE_ID || isDfUri(document.uri.toString());
  }

  /** Whether the `didOpen` of the document goes to the server. Remembers a `.df` document either way. */
  open(document: DfCandidate): boolean {
    if (!this.isDf(document)) {
      return true;
    }
    this.opened.add(document.uri.toString());
    return this.serverTakes();
  }

  /** Whether a `didChange` or a `didSave` of the document goes to the server. */
  sends(document: DfCandidate): boolean {
    return !this.isDf(document) || this.serverTakes();
  }

  /** Whether the `didClose` of the document goes to the server. Forgets the document. */
  close(document: DfCandidate): boolean {
    this.opened.delete(document.uri.toString());
    return this.sends(document);
  }

  /** Whether a request with these params goes to the server. A request that names no document always goes. */
  takes(params: unknown): boolean {
    const uri = documentUriOf(params);
    if (uri === undefined || !(this.opened.has(uri) || isDfUri(uri))) {
      return true;
    }
    return this.serverTakes();
  }

  /** Forget every document: the library sends the open documents again when the client restarts. */
  reset(): void {
    this.opened.clear();
  }
}
