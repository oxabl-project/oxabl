// The server ended while the editor still sends: each message fails to be written until the
// connection says that it is closed. The library stops the client for good after the third
// such error, so the server is not started again and its reason is never shown. What to do
// with a server that ended is decided when the connection closes.
//
// Like `progress.ts`, this module is free of any `vscode` import.

/** The code of the library for a request that could not be written. */
const MESSAGE_WRITE_ERROR = -32099;

/** What Node says of a write to a process that ended; Windows can say `EOF`. */
const WRITE_AFTER_EXIT = new Set<unknown>(["EPIPE", "EOF", "ERR_STREAM_DESTROYED", "ERR_STREAM_WRITE_AFTER_END"]);

const codeOf = (error: unknown): unknown =>
  typeof error === "object" && error !== null ? (error as { code?: unknown }).code : undefined;

/** Whether `error` of a connection is a write to a server that ended. */
export function isWriteAfterExit(error: unknown): boolean {
  return WRITE_AFTER_EXIT.has(codeOf(error));
}

/** Whether `error` is of a request or a notification that the library could not write. */
export function isFailedWrite(error: unknown): boolean {
  return codeOf(error) === MESSAGE_WRITE_ERROR || isWriteAfterExit(error);
}
