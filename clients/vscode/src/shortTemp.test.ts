import * as fs from "node:fs";
import * as os from "node:os";
import { describe, expect, it } from "vitest";

// `test/short-temp.mjs` makes the temporary directory a short path on Windows. This test fails when it stops doing so, because
// then no other test meets a short path.
describe("the temporary directory of the suite", () => {
  it.runIf(process.platform === "win32")("is a short (8.3) path whose real path is longer", () => {
    const temporary = os.tmpdir();
    expect(temporary).toContain("~");
    const real = fs.realpathSync.native(temporary);
    expect(real).not.toBe(temporary);
    expect(real.length).toBeGreaterThan(temporary.length);
  });
});
