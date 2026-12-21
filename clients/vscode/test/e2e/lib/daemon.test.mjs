import { spawn } from "node:child_process";
import fs from "node:fs";
import os from "node:os";
import path from "node:path";
import { afterEach, describe, expect, it } from "vitest";
import { stopDaemons } from "./daemon.mjs";
import { failures } from "./report.mjs";

const started = [];
const dirs = [];

afterEach(() => {
  for (const child of started.splice(0)) child.kill();
  for (const dir of dirs.splice(0)) fs.rmSync(dir, { recursive: true, force: true });
});

// A runtime directory with the registration of a process that runs until it is killed.
function registered() {
  const runtime = fs.mkdtempSync(path.join(os.tmpdir(), "oxabl-e2e-daemon-"));
  dirs.push(runtime);
  const child = spawn(process.execPath, ["-e", "setInterval(() => {}, 1000)"], { stdio: "ignore", windowsHide: true });
  started.push(child);
  const dir = path.join(runtime, "oxabl", "daemon");
  fs.mkdirSync(dir, { recursive: true });
  fs.writeFileSync(path.join(dir, "d.json"), JSON.stringify({ pid: child.pid }));
  return { runtime, child };
}

const coded = (code) => Object.assign(new Error(code), { code });

describe("stopDaemons", () => {
  it("passes when the daemon ends between the check and the signal", async () => {
    const { runtime, child } = registered();
    const before = failures().length;
    // The daemon ends by itself just before the signal, which then finds no process.
    const signal = (pid) => {
      child.kill("SIGKILL");
      throw coded("ESRCH");
    };
    await stopDaemons("ended-first", runtime, { signal });
    expect(failures().length).toBe(before);
  });

  it("fails on any other error of the signal", async () => {
    const { runtime } = registered();
    await expect(stopDaemons("refused", runtime, { signal: () => { throw coded("EPERM"); } })).rejects.toThrow("EPERM");
  });
});
