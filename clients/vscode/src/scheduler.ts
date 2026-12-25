// Coalescing of build requests for one root, the way rust-analyzer's flycheck
// and watch-mode compilers do it:
//
// - a request that comes after a quiet time starts a build at once; the ones
//   that follow it closely wait for a trailing debounce with a maximum wait, so
//   a burst stops at most the build that its first request started, and a
//   constant stream of writes cannot starve the build;
// - single flight: one running build and at most one pending request. A
//   request while a build runs sends that build one `SIGINT`; the pending
//   build starts when it has exited and the debounce has settled.
//
// Like `server.ts`, this module is free of any `vscode` import; the timers
// are the global ones, so tests drive it with fake timers.

export const MAX_WAIT_MS = 5_000;
const BACKOFF_START_MS = 1_000;
const BACKOFF_MAX_MS = 30_000;

export interface SchedulerHooks {
  /** Start a build. `exited` must be called when it ends. */
  start(): void;
  /** Send the running build one `SIGINT`. */
  cancel(): void;
  /** The debounce in milliseconds, read at each request. */
  debounceMs(): number;
}

/** A claim on the root that waits for the running build to end. */
export interface Claim {
  /** The release function once the root is held, or `undefined` when the claim was abandoned first. */
  granted: Promise<(() => void) | undefined>;
  /** Give up the claim while it waits. It does nothing once the root is held. */
  abandon(): void;
}

export class Scheduler {
  private readonly claims: Array<() => void> = [];
  private running = false;
  private cancelSent = false;
  private dirty = false;
  private timer: NodeJS.Timeout | undefined;
  private burstStart = 0;
  private lastRequest = -Infinity;
  private preemptions = 0;
  private readonly idleWaiters: Array<() => void> = [];

  constructor(private readonly hooks: SchedulerHooks) {}

  /**
   * A file changed: a build is wanted, at once when no other request came within the
   * debounce. `slackMs` lengthens the debounce of this request, which then always waits.
   */
  request(slackMs = 0): void {
    this.dirty = true;
    this.cancelRunning();
    const now = Date.now();
    const debounce = this.hooks.debounceMs();
    const quiet = now - this.lastRequest >= debounce;
    this.lastRequest = now;
    if (!this.timer) {
      this.burstStart = now;
    }
    if (quiet && slackMs === 0) {
      this.arm(0);
      return;
    }
    this.arm(Math.max(0, Math.min(debounce + slackMs, this.burstStart + MAX_WAIT_MS - now)));
  }

  /** A build is wanted now, without the debounce (the Build command). */
  requestNow(): void {
    this.dirty = true;
    this.cancelRunning();
    this.arm(0);
  }

  /**
   * Hold the root for a build of another kind (a tool call) once the running
   * build has ended. A claim comes before the build that a file change wants,
   * which starts when the claim is released (the function that `granted`
   * resolves with). The running build is not stopped: it may be the work that the
   * claim needs done.
   */
  claim(): Claim {
    let grant!: (release: (() => void) | undefined) => void;
    const granted = new Promise<(() => void) | undefined>((resolve) => (grant = resolve));
    const take = () => {
      this.running = true;
      this.cancelSent = false;
      grant(() => this.exited());
    };
    if (this.running) {
      this.claims.push(take);
    } else {
      take();
    }
    return {
      granted,
      abandon: () => {
        const at = this.claims.indexOf(take);
        if (at >= 0) {
          this.claims.splice(at, 1);
          grant(undefined);
        }
      },
    };
  }

  /** The running build ended, whatever the exit code. */
  exited(): void {
    this.running = false;
    this.cancelSent = false;
    this.preemptions = 0;
    const next = this.claims.shift();
    if (next) {
      next();
      return;
    }
    this.startWhenReady();
    this.notifyIdle();
  }

  /** The running build was stopped by another process: ask for one more, after a growing pause. */
  preempted(): void {
    this.running = false;
    this.cancelSent = false;
    this.dirty = true;
    const wait = Math.min(BACKOFF_MAX_MS, BACKOFF_START_MS * 2 ** this.preemptions);
    this.preemptions += 1;
    this.arm(wait);
    this.claims.shift()?.();
  }

  /** Drop the pending request and stop the running build. */
  cancelAll(): void {
    this.dirty = false;
    clearTimeout(this.timer);
    this.timer = undefined;
    this.cancelRunning();
    this.notifyIdle();
  }

  isRunning(): boolean {
    return this.running;
  }

  /** Nothing runs, nothing waits for its turn and no build is wanted. */
  isIdle(): boolean {
    return !this.running && !this.dirty && !this.timer && this.claims.length === 0;
  }

  /** Resolves when the scheduler is idle: the running build ended and the build that a change wanted ran. */
  whenIdle(): Promise<void> {
    if (this.isIdle()) {
      return Promise.resolve();
    }
    return new Promise((resolve) => this.idleWaiters.push(resolve));
  }

  private notifyIdle(): void {
    if (this.isIdle()) {
      this.idleWaiters.splice(0).forEach((resolve) => resolve());
    }
  }

  private cancelRunning(): void {
    if (this.running && !this.cancelSent) {
      this.cancelSent = true;
      this.hooks.cancel();
    }
  }

  private arm(ms: number): void {
    clearTimeout(this.timer);
    this.timer = setTimeout(() => {
      this.timer = undefined;
      this.startWhenReady();
      this.notifyIdle();
    }, ms);
  }

  private startWhenReady(): void {
    if (this.dirty && !this.timer && !this.running) {
      this.dirty = false;
      this.running = true;
      this.hooks.start();
    }
  }
}
