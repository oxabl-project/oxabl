// Finds the processes of a scenario that are still running after its window closed.
import { execFileSync } from "node:child_process";
import fs from "node:fs";

const WINDOWS = process.platform === "win32";

const POWERSHELL_LIST =
  "[Console]::OutputEncoding = [System.Text.Encoding]::UTF8; " +
  "Get-CimInstance Win32_Process | Select-Object ProcessId, CommandLine | ConvertTo-Json -Compress";

function listWindows() {
  const text = execFileSync("powershell.exe", ["-NoProfile", "-NonInteractive", "-Command", POWERSHELL_LIST], {
    encoding: "utf8",
    maxBuffer: 256 * 1024 * 1024,
    windowsHide: true,
  });
  // One process gives an object, not a list. A process whose command line is hidden gives null.
  const rows = [JSON.parse(text)].flat();
  return rows.filter((row) => row && typeof row.CommandLine === "string").map((row) => ({ pid: Number(row.ProcessId), cmd: row.CommandLine }));
}

function listProc() {
  const found = [];
  for (const pid of fs.readdirSync("/proc").filter((d) => /^\d+$/.test(d))) {
    try {
      found.push({ pid: Number(pid), cmd: fs.readFileSync(`/proc/${pid}/cmdline`, "utf8").replaceAll("\0", " ") });
    } catch {
      // The process ended while we read it.
    }
  }
  return found;
}

function listPs() {
  const text = execFileSync("ps", ["-axww", "-o", "pid=", "-o", "command="], { encoding: "utf8", maxBuffer: 256 * 1024 * 1024 });
  return text
    .split("\n")
    .map((line) => /^\s*(\d+)\s+(.*)$/.exec(line))
    .filter(Boolean)
    .map((m) => ({ pid: Number(m[1]), cmd: m[2] }));
}

/** Every process of the machine as `{ pid, cmd }`. Throws when the system cannot list them. */
export function listProcesses() {
  if (WINDOWS) return listWindows();
  if (fs.existsSync("/proc")) return listProc();
  return listPs();
}

/**
 * Returns `processes` when the listing holds this process with a command line. A listing that
 * does not (empty, a null command line for every row, another shape) cannot show a leak, so it
 * throws and "no leak" is not established.
 */
export function requireSelf(processes) {
  const self = processes.find(({ pid }) => pid === process.pid);
  if (!self || self.cmd.trim() === "") {
    throw new Error(`the process listing does not hold this process (pid ${process.pid}) with a command line: ${processes.length} rows`);
  }
  return processes;
}

// A Windows path is written with either slash and in any case in a command line.
const fold = (text) => (WINDOWS ? text.toLowerCase().replaceAll("\\", "/") : text);

/** The entries of `processes` whose command line holds one of `dirs`, without this process. */
export function holding(processes, dirs) {
  const wanted = dirs.map(fold);
  return processes
    .filter(({ pid, cmd }) => pid !== process.pid && wanted.some((d) => fold(cmd).includes(d)))
    .map(({ pid, cmd }) => ({ pid, cmd: cmd.trim() }));
}

/**
 * Kills (by PID) and returns the processes whose command line holds one of `dirs`. It rejects when
 * the processes cannot be listed, or the listing lacks this process: "no leak" is then not established, and a caller must not take it
 * as a pass. `settleTries` is the number of waits of 250 ms for the processes to end by themselves.
 */
export async function leakedProcesses(dirs, { list = listProcesses, settleTries = 20 } = {}) {
  const listed = () => requireSelf(list());
  // Processes need a moment to exit after the window closed.
  for (let i = 0; i < settleTries && holding(listed(), dirs).length; i++) await new Promise((r) => setTimeout(r, 250));
  const left = holding(listed(), dirs);
  for (const { pid } of left) {
    try {
      process.kill(pid, "SIGKILL");
    } catch {
      // Gone already.
    }
  }
  return left;
}
