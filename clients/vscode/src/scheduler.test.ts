import { afterEach, beforeEach, describe, expect, it, vi } from "vitest";

import { MAX_WAIT_MS, Scheduler } from "./scheduler";

function setup(debounce = 500) {
  const calls = { start: 0, cancel: 0 };
  const scheduler = new Scheduler({
    start: () => void calls.start++,
    cancel: () => void calls.cancel++,
    debounceMs: () => debounce,
  });
  return { calls, scheduler };
}

beforeEach(() => vi.useFakeTimers());
afterEach(() => vi.useRealTimers());

describe("Scheduler", () => {
  it("starts a build at once for a request that comes after a quiet time", () => {
    const { calls, scheduler } = setup();
    scheduler.request();
    vi.advanceTimersByTime(0);
    expect(calls.start).toBe(1);
    scheduler.exited();
    vi.advanceTimersByTime(500);
    scheduler.request();
    vi.advanceTimersByTime(0);
    expect(calls).toEqual({ start: 2, cancel: 0 });
  });

  it("restarts a running build at once for a request that comes after a quiet time", () => {
    const { calls, scheduler } = setup();
    scheduler.request();
    vi.advanceTimersByTime(3_000);
    scheduler.request();
    expect(calls).toEqual({ start: 1, cancel: 1 });
    vi.advanceTimersByTime(0);
    scheduler.exited();
    expect(calls).toEqual({ start: 2, cancel: 1 });
  });

  it("stops one build of a burst and starts one after it, however many requests came", () => {
    const { calls, scheduler } = setup();
    for (let i = 0; i < 10; i++) {
      scheduler.request();
      vi.advanceTimersByTime(100);
      if (i === 1) {
        expect(calls).toEqual({ start: 1, cancel: 1 });
        scheduler.exited();
      }
    }
    expect(calls).toEqual({ start: 1, cancel: 1 });
    vi.advanceTimersByTime(399);
    expect(calls.start).toBe(1);
    vi.advanceTimersByTime(1);
    expect(calls).toEqual({ start: 2, cancel: 1 });
  });

  it("lengthens the debounce by the slack of a request, which never starts a build at once", () => {
    const { calls, scheduler } = setup();
    scheduler.request(600);
    vi.advanceTimersByTime(1_099);
    expect(calls.start).toBe(0);
    vi.advanceTimersByTime(1);
    expect(calls.start).toBe(1);
  });

  it("starts a build at the maximum wait when requests never stop", () => {
    const { calls, scheduler } = setup();
    scheduler.request();
    vi.advanceTimersByTime(0);
    scheduler.exited();
    for (let t = 0; t < MAX_WAIT_MS; t += 100) {
      expect(calls.start).toBe(1);
      scheduler.request();
      vi.advanceTimersByTime(100);
    }
    expect(calls.start).toBe(2);
  });

  it("sends the running build one SIGINT for a burst and starts one build after it", () => {
    const { calls, scheduler } = setup();
    scheduler.requestNow();
    vi.advanceTimersByTime(0);
    expect(calls.start).toBe(1);

    for (let i = 0; i < 200; i++) {
      scheduler.request();
      vi.advanceTimersByTime(10);
    }
    expect(calls.cancel).toBe(1);
    scheduler.exited();
    expect(calls.start).toBe(1);
    vi.advanceTimersByTime(500);
    expect(calls.start).toBe(2);
    scheduler.exited();
    vi.advanceTimersByTime(10_000);
    expect(calls).toEqual({ start: 2, cancel: 1 });
  });

  it("waits for the debounce after the cancelled build exited", () => {
    const { calls, scheduler } = setup();
    scheduler.requestNow();
    vi.advanceTimersByTime(0);
    scheduler.request();
    scheduler.request();
    scheduler.exited();
    vi.advanceTimersByTime(499);
    expect(calls.start).toBe(1);
    vi.advanceTimersByTime(1);
    expect(calls.start).toBe(2);
  });

  it("does not start a second build while one runs", () => {
    const { calls, scheduler } = setup();
    scheduler.requestNow();
    vi.advanceTimersByTime(0);
    scheduler.request();
    vi.advanceTimersByTime(5_000);
    expect(calls.start).toBe(1);
  });

  it("asks for one more build after a preemption, with a growing pause", () => {
    const { calls, scheduler } = setup();
    scheduler.requestNow();
    vi.advanceTimersByTime(0);
    scheduler.preempted();
    vi.advanceTimersByTime(999);
    expect(calls.start).toBe(1);
    vi.advanceTimersByTime(1);
    expect(calls.start).toBe(2);
    scheduler.preempted();
    vi.advanceTimersByTime(1_999);
    expect(calls.start).toBe(2);
    vi.advanceTimersByTime(1);
    expect(calls.start).toBe(3);
  });

  it("cancelAll drops the pending request and stops the running build", () => {
    const { calls, scheduler } = setup();
    scheduler.requestNow();
    vi.advanceTimersByTime(0);
    scheduler.request();
    scheduler.cancelAll();
    scheduler.exited();
    vi.advanceTimersByTime(10_000);
    expect(calls).toEqual({ start: 1, cancel: 1 });
  });

  describe("whenIdle", () => {
    it("is at once for a scheduler with nothing to do", async () => {
      const { scheduler } = setup();
      expect(scheduler.isIdle()).toBe(true);
      await scheduler.whenIdle();
    });

    it("waits for the debounce, the build that follows and its exit", async () => {
      const { calls, scheduler } = setup();
      scheduler.request();
      expect(scheduler.isIdle()).toBe(false);
      let idle = false;
      void scheduler.whenIdle().then(() => (idle = true));
      await vi.advanceTimersByTimeAsync(500);
      expect(calls.start).toBe(1);
      expect(idle).toBe(false);
      scheduler.exited();
      await vi.advanceTimersByTimeAsync(0);
      expect(idle).toBe(true);
    });

    it("waits for the build that a change asked for while one ran", async () => {
      const { calls, scheduler } = setup();
      scheduler.requestNow();
      await vi.advanceTimersByTimeAsync(0);
      scheduler.request();
      let idle = false;
      void scheduler.whenIdle().then(() => (idle = true));
      scheduler.exited();
      await vi.advanceTimersByTimeAsync(500);
      expect(calls.start).toBe(2);
      expect(idle).toBe(false);
      scheduler.exited();
      await vi.advanceTimersByTimeAsync(0);
      expect(idle).toBe(true);
    });

    it("is idle after cancelAll", async () => {
      const { scheduler } = setup();
      scheduler.request();
      let idle = false;
      void scheduler.whenIdle().then(() => (idle = true));
      scheduler.cancelAll();
      await vi.advanceTimersByTimeAsync(0);
      expect(idle).toBe(true);
    });
  });

  describe("claim", () => {
    it("is granted at once when no build runs, and a build that a change wants waits for its release", async () => {
      const { calls, scheduler } = setup();
      const claim = scheduler.claim();
      const release = await claim.granted;
      expect(release).toBeTypeOf("function");
      scheduler.request();
      vi.advanceTimersByTime(5_000);
      expect(calls.start).toBe(0);
      release!();
      vi.advanceTimersByTime(0);
      expect(calls.start).toBe(1);
    });

    it("waits for the running build, which it does not stop, and comes before the next build", async () => {
      const { calls, scheduler } = setup();
      scheduler.requestNow();
      vi.advanceTimersByTime(0);
      expect(calls.start).toBe(1);
      let granted = false;
      const claim = scheduler.claim();
      void claim.granted.then(() => (granted = true));
      await Promise.resolve();
      expect(granted).toBe(false);
      expect(calls.cancel).toBe(0);
      scheduler.request();
      expect(calls.cancel).toBe(1);
      scheduler.exited();
      const release = await claim.granted;
      expect(granted).toBe(true);
      vi.advanceTimersByTime(5_000);
      expect(calls.start).toBe(1);
      release!();
      vi.advanceTimersByTime(0);
      expect(calls.start).toBe(2);
    });

    it("gives the root to one claim at a time", async () => {
      const { scheduler } = setup();
      const first = await scheduler.claim().granted;
      let second = false;
      void scheduler.claim().granted.then(() => (second = true));
      await Promise.resolve();
      expect(second).toBe(false);
      first!();
      await Promise.resolve();
      await Promise.resolve();
      expect(second).toBe(true);
    });

    it("can be given up while it waits, and then holds nothing", async () => {
      const { calls, scheduler } = setup();
      scheduler.requestNow();
      vi.advanceTimersByTime(0);
      const claim = scheduler.claim();
      claim.abandon();
      expect(await claim.granted).toBeUndefined();
      scheduler.exited();
      expect(scheduler.isRunning()).toBe(false);
      expect(calls.start).toBe(1);
    });

    it("is not given up once the root is held", async () => {
      const { scheduler } = setup();
      const claim = scheduler.claim();
      const release = await claim.granted;
      claim.abandon();
      expect(scheduler.isRunning()).toBe(true);
      release!();
      expect(scheduler.isRunning()).toBe(false);
    });
  });
});
