// A program that a test can start with `execFile`, on every system. The programs are JavaScript, run by the
// Node that runs the tests. On Unix a stand-in is a script with a shebang line. Windows starts `.exe` files
// only, so there it is a copy of a small launcher (`test/standin/launcher.rs`, built once with `rustc` and
// kept in the temporary directory) that carries the script at the end of its file and runs it with Node.
//
// In both forms the script sees `process.argv[1]` as the path of the stand-in and the arguments after it.

import * as childProcess from "node:child_process";
import * as crypto from "node:crypto";
import * as fs from "node:fs";
import * as os from "node:os";
import * as path from "node:path";

const WINDOWS = process.platform === "win32";
const LAUNCHER_SOURCE = path.join(__dirname, "..", "test", "standin", "launcher.rs");

/** The file name of a program on this system: `oxabl` is `oxabl.exe` on Windows. */
export const exe = (name: string): string => (WINDOWS ? `${name}.exe` : name);

// The environment when the tests start. A test may point PATH at a folder of its own stand-ins, and the
// launcher must still be built with the machine's rustc.
const STARTING_ENV = { ...process.env };

let launcher: Buffer | undefined;

/** The launcher program (Windows only), built from `test/standin/launcher.rs` the first time it is needed. */
function launcherBytes(): Buffer {
  if (launcher) {
    return launcher;
  }
  const source = fs.readFileSync(LAUNCHER_SOURCE);
  const home = path.join(os.tmpdir(), `oxabl-standin-${crypto.createHash("sha256").update(source).digest("hex").slice(0, 16)}`);
  const built = path.join(home, "launcher.exe");
  if (!fs.existsSync(built)) {
    // Test files run in parallel: each builds in a folder of its own and the first rename wins.
    const work = fs.mkdtempSync(path.join(os.tmpdir(), "oxabl-standin-build-"));
    try {
      const out = path.join(work, "launcher.exe");
      // CI names the toolchain's `rustc` (xtask `vscode-e2e-windows`); elsewhere it is on `PATH`.
      const rustc = process.env.OXABL_TEST_RUSTC || "rustc";
      const run = childProcess.spawnSync(rustc, ["--edition", "2021", "-O", "-o", out, LAUNCHER_SOURCE], {
        encoding: "utf8",
        env: STARTING_ENV,
      });
      if (run.error || run.status !== 0 || !fs.existsSync(out)) {
        throw new Error(`cannot build the stand-in launcher with rustc: ${run.error?.message ?? run.stderr}`);
      }
      fs.mkdirSync(home, { recursive: true });
      try {
        fs.renameSync(out, built);
      } catch (error) {
        if (!fs.existsSync(built)) {
          throw error;
        }
      }
    } finally {
      fs.rmSync(work, { recursive: true, force: true });
    }
  }
  launcher = fs.readFileSync(built);
  return launcher;
}

/** The bytes of a program that runs `source` (JavaScript) with this Node, for a file made executable by `writeStandIn`. */
export function standInBytes(source: string): Buffer {
  if (!WINDOWS) {
    return Buffer.from(`#!${process.execPath}\n${source}`);
  }
  const payload = Buffer.from(`${process.execPath}\n${source}`);
  const length = Buffer.alloc(8);
  length.writeBigUInt64LE(BigInt(payload.length));
  return Buffer.concat([launcherBytes(), payload, length]);
}

/** Writes the program at `file` (give it `exe(...)`) and makes it executable. */
export function writeStandIn(file: string, source: string): void {
  fs.mkdirSync(path.dirname(file), { recursive: true });
  fs.writeFileSync(file, standInBytes(source), { mode: 0o755 });
}
