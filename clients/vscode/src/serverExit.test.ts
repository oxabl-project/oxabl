import { spawn } from "node:child_process";
import { once } from "node:events";
import { describe, expect, it } from "vitest";

import { isFailedWrite, isWriteAfterExit } from "./serverExit";

/** The error of a write to a process that ended. */
async function writeAfterExit(): Promise<unknown> {
  const child = spawn(process.execPath, ["-e", ""], { stdio: ["pipe", "ignore", "ignore"] });
  child.stdin.on("error", () => {});
  await once(child, "exit");
  return new Promise((resolve) => {
    const write = () => child.stdin.write("x", (error) => (error ? resolve(error) : write()));
    write();
  });
}

describe("a server that ended", () => {
  it("is known by the error that Node gives for a write to it", async () => {
    expect(isWriteAfterExit(await writeAfterExit())).toBe(true);
  });

  it("is not seen in another error", () => {
    for (const error of [undefined, null, "EPIPE", new Error("EPIPE"), { code: "ENOENT" }, { code: -32099 }]) {
      expect(isWriteAfterExit(error)).toBe(false);
    }
  });

  it("is why a message was not written", () => {
    expect(isFailedWrite({ code: "EPIPE" })).toBe(true);
    expect(isFailedWrite({ code: -32099, message: "Cannot call write after a stream was destroyed" })).toBe(true);
    for (const error of [undefined, new Error("x"), { code: -32803 }]) {
      expect(isFailedWrite(error)).toBe(false);
    }
  });
});
