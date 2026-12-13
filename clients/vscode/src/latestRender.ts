// One cancellable render at a time, for a page that asks the server for
// answers that can take long (the usage sections). No `vscode` import: the rule
// is tested on its own (latestRender.test.ts).

/** What `vscode.CancellationTokenSource` offers that this needs. */
export interface Cancellable {
  cancel(): void;
  dispose(): void;
}

/**
 * Hands out one source for each render and cancels the one before it, so that a
 * request of a render that a later render replaced, or of a page that was
 * closed, ends at the server and frees its place there. The server keeps at
 * most four usage requests for each workspace; a request that nobody reads must
 * not keep one.
 */
export class LatestRender<S extends Cancellable> {
  private current: S | undefined;

  constructor(private readonly make: () => S) {}

  /** Cancel the render before this one, and start the next. */
  begin(): S {
    this.cancel();
    this.current = this.make();
    return this.current;
  }

  /** Cancel the render in progress, if any: the page closed or its scope went away. */
  cancel(): void {
    const source = this.current;
    this.current = undefined;
    source?.cancel();
    source?.dispose();
  }
}

/** The error code of a request that was cancelled (`RequestCancelled`, `ServerCancelled`). */
export const isCancelledCode = (code: number | undefined): boolean => code === -32800 || code === -32802;
