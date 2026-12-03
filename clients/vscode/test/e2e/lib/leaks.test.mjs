import { spawn } from "node:child_process";
import fs from "node:fs";
import os from "node:os";
import path from "node:path";
import { afterEach, describe, expect, it } from "vitest";
import { holding, leakedProcesses } from "./leaks.mjs";

const started = [];
const dirs = [];

// A process that runs until it is killed and holds `marker` in its command line.
function sleeper(marker) {
  const child = spawn(process.execPath, ["-e", "setInterval(() => {}, 1000)", marker], { stdio: "ignore", windowsHide: true });
  started.push(child);
  return child;
}

const alive = (pid) => {
  try {
    process.kill(pid, 0);
    return true;
  } catch {
    return false;
  }
};

const waitForExit = async (pid) => {
  for (let i = 0; i < 100 && alive(pid); i++) await new Promise((r) => setTimeout(r, 50));
  return !alive(pid);
};

const scenarioDir = () => {
  const dir = fs.mkdtempSync(path.join(os.tmpdir(), "oxabl-leak-"));
  dirs.push(dir);
  return dir;
};

afterEach(() => {
  for (const child of started.splice(0)) child.kill();
  for (const dir of dirs.splice(0)) fs.rmSync(dir, { recursive: true, force: true });
});

describe("leakedProcesses", () => {
  it("finds and kills a process that holds a scenario directory, and only that", async () => {
    const dir = scenarioDir();
    const leaked = sleeper(path.join(dir, "user-data"));
    const bystander = sleeper(path.join(os.tmpdir(), "oxabl-leak-other"));
    await new Promise((r) => setTimeout(r, 500));

    const left = await leakedProcesses([dir], { settleTries: 0 });

    expect(left.map((l) => l.pid)).toEqual([leaked.pid]);
    expect(await waitForExit(leaked.pid)).toBe(true);
    expect(alive(bystander.pid)).toBe(true);
  });

  it("reports nothing when no process holds the directory", async () => {
    const left = await leakedProcesses([scenarioDir()], { settleTries: 0 });
    expect(left).toEqual([]);
  });

  it("rejects when the processes cannot be listed: no leak is not established", async () => {
    const list = () => {
      throw new Error("no listing");
    };
    await expect(leakedProcesses(["/x"], { list, settleTries: 0 })).rejects.toThrow("no listing");
  });

  it("rejects a listing that is empty or does not hold this process with a command line", async () => {
    const other = { pid: process.pid + 1, cmd: "/x/y" };
    for (const rows of [[], [other], [{ pid: process.pid, cmd: "" }, other]]) {
      await expect(leakedProcesses(["/x"], { list: () => rows, settleTries: 0 })).rejects.toThrow("does not hold this process");
    }
  });

  it("takes a listing that holds this process with a command line", async () => {
    const list = () => [{ pid: process.pid, cmd: "node leaks" }];
    expect(await leakedProcesses(["/x"], { list, settleTries: 0 })).toEqual([]);
  });

  it.runIf(process.platform === "win32")("matches a Windows path in any case and with either slash", () => {
    const processes = [{ pid: 1, cmd: '"C:/Work/Profiles/A/user-data" --flag' }];
    expect(holding(processes, ["c:\\work\\PROFILES\\a"]).map((l) => l.pid)).toEqual([1]);
  });

  it("never reports this process", () => {
    expect(holding([{ pid: process.pid, cmd: "/x/y" }], ["/x"])).toEqual([]);
  });
});
