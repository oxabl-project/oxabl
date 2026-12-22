import { describe, expect, it } from "vitest";
import { waitForToast } from "./editor.mjs";

// A window whose notification toasts are the next entry of `reads` at each read.
function windowWith(...reads) {
  let at = 0;
  const allTextContents = async () => reads[Math.min(at++, reads.length - 1)];
  return { locator: () => ({ allTextContents }) };
}

describe("waitForToast", () => {
  it("returns a toast that shows after the first read", async () => {
    const page = windowWith([], ["oxabl: something else"], ["oxabl build: ready"]);
    await expect(waitForToast(page, "ready", 5_000)).resolves.toBe("oxabl build: ready");
  });

  it("times out with the text it waited for and the toasts it saw", async () => {
    await expect(waitForToast(windowWith([]), "ready", 50)).rejects.toThrow(
      'timed out after 0.05s waiting for an oxabl toast with "ready"; the oxabl toasts: []',
    );
    await expect(waitForToast(windowWith(["oxabl: other"]), "ready", 50)).rejects.toThrow('the oxabl toasts: ["oxabl: other"]');
  });
});
