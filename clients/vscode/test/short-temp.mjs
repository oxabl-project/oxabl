// Vitest global setup. On Windows it points TEMP and TMP at the 8.3 short form of a directory with a long name, so
// every test that makes a temporary directory meets a short path. Windows gives such a path to a user whose name is
// longer than eight characters (`C:\Users\RUNNER~1\...`), and a person can open a workspace through one. The code under
// test must return the real long path for it, and a test must compare with the real path.

import { execFileSync } from "node:child_process";
import * as fs from "node:fs";
import * as os from "node:os";
import * as path from "node:path";

/** The 8.3 form of the existing directory `directory`. */
function shortForm(directory) {
  const script = "(New-Object -ComObject Scripting.FileSystemObject).GetFolder($env:OXABL_SHORT_TEMP_SOURCE).ShortPath";
  const output = execFileSync("powershell.exe", ["-NoProfile", "-NonInteractive", "-Command", script], {
    env: { ...process.env, OXABL_SHORT_TEMP_SOURCE: directory },
    encoding: "utf8",
  });
  return output.trim();
}

export default function setup() {
  if (process.platform !== "win32") {
    return undefined;
  }
  const long = fs.mkdtempSync(path.join(os.tmpdir(), "oxabl-long-temporary-directory-"));
  const remove = () => fs.rmSync(long, { recursive: true, force: true });
  const short = shortForm(long);
  // A volume with 8.3 names off gives the long form back: the suite would then test nothing it claims to test.
  if (short === "" || short.toLowerCase() === long.toLowerCase() || !path.basename(short).includes("~")) {
    remove();
    throw new Error(`${long} has no 8.3 short form (${JSON.stringify(short)}): enable 8.3 names on its volume or set TEMP to a volume that has them`);
  }
  process.env.TEMP = short;
  process.env.TMP = short;
  return remove;
}
