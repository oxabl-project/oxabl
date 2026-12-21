import { describe, expect, it } from "vitest";

import { LatestRender, isCancelledCode } from "./latestRender";

class Source {
  cancelled = false;
  disposed = false;
  cancel() {
    this.cancelled = true;
  }
  dispose() {
    this.disposed = true;
  }
}

describe("LatestRender", () => {
  it("cancels the render before when a later render starts", () => {
    const renders = new LatestRender(() => new Source());
    const first = renders.begin();
    expect(first.cancelled).toBe(false);
    const second = renders.begin();
    expect(first.cancelled).toBe(true);
    expect(first.disposed).toBe(true);
    expect(second.cancelled).toBe(false);
  });

  it("cancels the render in progress when the page closes, once", () => {
    const renders = new LatestRender(() => new Source());
    const only = renders.begin();
    renders.cancel();
    expect(only.cancelled).toBe(true);
    renders.cancel();
    const next = renders.begin();
    expect(next.cancelled).toBe(false);
  });

  it("has nothing to cancel before the first render", () => {
    expect(() => new LatestRender(() => new Source()).cancel()).not.toThrow();
  });
});

describe("isCancelledCode", () => {
  it("is true for the two cancel codes only", () => {
    expect(isCancelledCode(-32800)).toBe(true);
    expect(isCancelledCode(-32802)).toBe(true);
    expect(isCancelledCode(-32803)).toBe(false);
    expect(isCancelledCode(undefined)).toBe(false);
  });
});
