// A newer build of oxabl keeps the daemon of a root: the server of this window answers
// `initialize` with an error that says so (`docs/design/daemon-takeover.md`). The person
// reads it once, and that server is not started again.
//
// Like `progress.ts`, this module is free of any `vscode` import.

/** The message of the server, when `error` is its refusal because of a newer build. */
export function newerBuildMessage(error: unknown): string | undefined {
  if (typeof error !== "object" || error === null) {
    return undefined;
  }
  const { data, message } = error as { data?: unknown; message?: unknown };
  const reason = typeof data === "object" && data !== null ? (data as { oxablReason?: unknown }).oxablReason : undefined;
  return reason === "newerBuild" && typeof message === "string" ? message : undefined;
}

/** The one message of a window, whichever of its clients is refused. */
export class ReloadNotice {
  private told = false;

  constructor(private readonly show: (message: string) => void) {}

  tell(message: string): void {
    if (!this.told) {
      this.told = true;
      this.show(message);
    }
  }

  /** The person asked for a restart: a refusal after it is news again. */
  reset(): void {
    this.told = false;
  }
}

/** What one client knows about its refusal. */
export class Refusal {
  private taken = false;

  constructor(private readonly notice: ReloadNotice) {}

  /** Whether the server of this client was refused: it must not be started again. */
  get refused(): boolean {
    return this.taken;
  }

  /** Take the error of a failed `initialize`. True when it is the refusal. */
  take(error: unknown): boolean {
    const message = newerBuildMessage(error);
    if (message === undefined) {
      return false;
    }
    this.taken = true;
    this.notice.tell(message);
    return true;
  }
}
