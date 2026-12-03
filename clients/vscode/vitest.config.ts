import { defineConfig } from "vitest/config";

// The end-to-end suite (test/e2e) drives a real VS Code and runs through
// `pnpm run test:e2e`, not here.
export default defineConfig({
  test: {
    // On Windows the temporary directory is a short (8.3) path, as it is for a user with a long name.
    globalSetup: ["./test/short-temp.mjs"],
    // A stand-in program of the tests (`src/standIn.ts`) starts in about a second on Windows, and several
    // tests start a few, in parallel with the other test files.
    testTimeout: process.platform === "win32" ? 30_000 : 5_000,
    include: ["src/**/*.test.ts", "test/grammar/**/*.test.ts", "test/e2e/lib/**/*.test.mjs"],
  },
});
