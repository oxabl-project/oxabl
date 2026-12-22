import { spawn, spawnSync } from "node:child_process";
import * as fs from "node:fs";
import * as os from "node:os";
import * as path from "node:path";
import { describe, expect, it } from "vitest";

import {
  approvalKey,
  approvalText,
  commandLine,
  findProjectRoot,
  hashFiles,
  launchError,
  notRunnable,
  overlayArgs,
  parseLaunch,
  RUN_SCRIPT,
  runArgs,
  powershellWord,
  terminalOptions,
  windowsScript,
  type Launch,
  visible,
} from "./runModel";

/** The JSON of `oxabl run --print-command --json` for a launch. */
function document(value: Launch): string {
  const { programAt, parameterFiles, workerRoot, ...rest } = value;
  return JSON.stringify({ ...rest, program_at: programAt, parameter_files: parameterFiles, worker_root: workerRoot }) + "\n";
}

const launch: Launch = {
  command: ["_progres", "-b", "-pf", "/w/my dir/db.pf", "-p", "a.p"],
  env: { PROPATH: "/w/build/r:/w/src", TERM: "dumb" },
  cwd: "/w",
  mode: "batch",
  program: "a.p",
  tool: null,
  propath: ["/w/build/r", "/w/src"],
  workerRoot: "/work",
  programAt: [5],
  parameterFiles: ["/w/my dir/db.pf"],
  warnings: [],
};

describe("parseLaunch", () => {
  it("reads the document of oxabl run --print-command --json", () => {
    expect(parseLaunch(document(launch))).toEqual(launch);
  });

  it("keeps a missing program and tool as null", () => {
    const { program: _program, tool: _tool, ...rest } = launch;
    expect(parseLaunch(JSON.stringify(rest))).toMatchObject({ program: null, tool: null });
  });

  it("reads the places of the program, the parameter files and the warnings, and has none of them for an older binary", () => {
    const text = JSON.stringify({ ...launch, program_at: [5, 7], parameter_files: ["/w/a.pf"], warnings: ["stale"] });
    expect(parseLaunch(text)).toMatchObject({ programAt: [5, 7], parameterFiles: ["/w/a.pf"], warnings: ["stale"] });
    const { programAt: _at, parameterFiles: _files, warnings: _warnings, ...old } = launch;
    expect(parseLaunch(JSON.stringify(old))).toMatchObject({ programAt: [], parameterFiles: [], warnings: [], workerRoot: null });
  });

  it("refuses any other shape", () => {
    for (const text of ["", "not json", "null", "[]", JSON.stringify({ ...launch, command: [] }), JSON.stringify({ ...launch, command: [1] }), JSON.stringify({ ...launch, env: { A: 1 } }), JSON.stringify({ ...launch, cwd: 3 })]) {
      expect(parseLaunch(text), text).toBeUndefined();
    }
  });
});

describe("commandLine", () => {
  it("shows the variables and the quoted command, as a person could type it", () => {
    expect(commandLine(launch)).toBe("PROPATH=/w/build/r:/w/src TERM=dumb _progres -b -pf '/w/my dir/db.pf' -p a.p");
    expect(commandLine({ ...launch, env: {}, command: ["x", "it's", ""] })).toBe("x 'it'\\''s' ''");
  });

  it("is what the question to the person shows", () => {
    const { message, detail } = approvalText("/w", launch);
    expect(message).toContain("oxabl.toml");
    expect(detail).toContain(commandLine(launch));
    expect(detail).toContain("/w");
  });
});

describe("approvalKey", () => {
  it("is the same for another program and another PROPATH, and differs for another command, variable or directory", () => {
    const other = { ...launch, program: "b.p", command: ["_progres", "-b", "-pf", "/w/my dir/db.pf", "-p", "b.p"], env: { PROPATH: "/elsewhere", TERM: "dumb" } };
    expect(approvalKey(other)).toBe(approvalKey(launch));
    expect(approvalKey({ ...launch, command: ["evil", ...launch.command.slice(1)] })).not.toBe(approvalKey(launch));
    expect(approvalKey({ ...launch, env: { ...launch.env, LD_PRELOAD: "/x.so" } })).not.toBe(approvalKey(launch));
    expect(approvalKey({ ...launch, cwd: "/elsewhere" })).not.toBe(approvalKey(launch));
    expect(approvalKey({ ...launch, command: [...launch.command, "-extra"] })).not.toBe(approvalKey(launch));
  });

  it("hides the program only where oxabl run put it", () => {
    // `[run].command = ["{program}", ...]`: the program is the executable. A new startup is a new command.
    const asProgram = { ...launch, command: ["start-a.sh", "-x"], program: "start-a.sh", programAt: [] };
    expect(approvalKey({ ...asProgram, command: ["start-b.sh", "-x"], program: "start-b.sh" })).not.toBe(approvalKey(asProgram));
    // `["bash", "-lc", "_progres -p {program}"]`: the name is inside a shell word, which is part of the command.
    const inShell = { ...launch, command: ["bash", "-lc", "_progres -p a.p"], program: "a.p", programAt: [] };
    expect(approvalKey({ ...inShell, command: ["bash", "-lc", "_progres -p b.p"], program: "b.p" })).not.toBe(approvalKey(inShell));
    // A word that equals the program name but is not where the command put it stays in the key.
    const same = { ...launch, command: ["_progres", "-p", "a.p", "a.p"], programAt: [2] };
    expect(approvalKey({ ...same, command: ["_progres", "-p", "b.p", "a.p"], program: "b.p" })).toBe(approvalKey(same));
    expect(approvalKey({ ...same, command: ["_progres", "-p", "a.p", "b.p"] })).not.toBe(approvalKey(same));
  });

  it("keeps a program that an interpreter or a wrapper runs in the key", () => {
    // `sh -e {program}` and `sh -c 'exec "$0"' {program}`: oxabl run reports no place, so another program is another command.
    for (const command of [
      ["sh", "-e", "a.p"],
      ["sh", "-c", 'exec "$0"', "a.p"],
    ]) {
      const wrapped = { ...launch, command, program: "a.p", programAt: [] };
      const other = { ...wrapped, command: [...command.slice(0, -1), "b.p"], program: "b.p" };
      expect(approvalKey(other)).not.toBe(approvalKey(wrapped));
    }
  });

  it("never hides the program word", () => {
    const first = { ...launch, command: ["a.p", "-x"], program: "a.p", programAt: [0] };
    expect(approvalKey({ ...first, command: ["b.p", "-x"], program: "b.p" })).not.toBe(approvalKey(first));
  });

  it("changes with the content of a parameter file", () => {
    expect(approvalKey(launch, ["aa"])).not.toBe(approvalKey(launch, ["bb"]));
    expect(approvalKey(launch, ["aa"])).toBe(approvalKey(launch, ["aa"]));
  });
});

describe("hashFiles", () => {
  it("hashes the content, so another content is another hash, and names a file that cannot be read", async () => {
    const dir = fs.mkdtempSync(path.join(os.tmpdir(), "oxabl-run-"));
    try {
      const file = path.join(dir, "a.pf");
      fs.writeFileSync(file, "-db one");
      const [one] = await hashFiles([file]);
      fs.writeFileSync(file, "-db two");
      const [two, missing] = await hashFiles([file, path.join(dir, "none.pf")]);
      expect(one).toMatch(/^[0-9a-f]{64}$/);
      expect(two).not.toBe(one);
      expect(missing).toBe("unreadable");
    } finally {
      fs.rmSync(dir, { recursive: true });
    }
  });
});

describe("control and direction characters", () => {
  const tricky = { ...launch, env: { TERM: "dumb", NOTE: "a\nb\u001b[2Jc\u202ed" }, command: ["x", "line\none", "it's\ttab", "\u2066z"] };

  it("are written out in the command line, in the quoting that a shell reads", () => {
    const line = commandLine(tricky);
    expect(line).toBe("TERM=dumb NOTE=$'a\\nb\\x1b[2Jc\\u202ed' x $'line\\none' $'it\\'s\\ttab' $'\\u2066z'");
    expect(line).not.toMatch(/[\u0000-\u001f\u202e\u2066]/);
  });

  it("are written out in the question, also in the directory and the root", () => {
    const { detail } = approvalText("/w\u202e/x\n", { ...tricky, cwd: "/w\u001b[2J" });
    expect(detail).not.toMatch(/[\u001b\u202e\u2066]/);
    expect(detail.split("\n").length).toBe(3);
    expect(detail).toContain("/w\\x1b[2J");
    expect(detail).toContain("/w\\u202e/x\\n");
  });

  it("leave ordinary text, also non-ASCII, as it was", () => {
    expect(commandLine({ ...launch, env: {}, command: ["x", "café ü"] })).toBe("x 'café ü'");
  });
});

interface HiddenCase {
  code: string;
  hidden: boolean;
  escaped?: string;
}

// The Rust side reads the same file (`build_run_cli.rs`), so `HIDDEN` and `is_hidden` cannot drift apart.
const hiddenTable = JSON.parse(fs.readFileSync(path.join(__dirname, "..", "test", "hidden-characters.json"), "utf8")) as { cases: HiddenCase[] };

describe("the shared table of hidden characters", () => {
  it("is written out as the table says, and nothing else is", () => {
    expect(hiddenTable.cases.length).toBeGreaterThan(40);
    for (const { code, hidden, escaped } of hiddenTable.cases) {
      const char = String.fromCodePoint(parseInt(code, 16));
      const line = commandLine({ ...launch, command: ["x"], env: { C: `x${char}x` } });
      if (hidden) {
        expect(line, `U+${code}`).toBe(`C=$'x${escaped}x' x`);
      } else {
        expect(line, `U+${code}`).not.toContain("$'");
        expect(line, `U+${code}`).toContain(char);
      }
      expect(visible(char) !== char, `U+${code}`).toBe(hidden);
    }
  });
});

describe("findProjectRoot", () => {
  it("is the nearest directory with an oxabl.toml, and none when there is none", () => {
    const has = (dir: string): boolean => dir === "/w" || dir === "/w/shop";
    expect(findProjectRoot("/w/shop/src/a.p", has)).toBe("/w/shop");
    expect(findProjectRoot("/w/other/b.p", has)).toBe("/w");
    expect(findProjectRoot("/x/c.p", has)).toBeUndefined();
  });
});

describe("runArgs", () => {
  it("names the program after --, so a file name is never an option", () => {
    expect(runArgs("/w", [], { file: "/w/-x.p" })).toEqual(["run", "--root", "/w", "--print-command", "--json", "--", "/w/-x.p"]);
  });

  it("asks for the startup procedure with no target and for a tool with --tool", () => {
    expect(runArgs("/w", [], undefined)).toEqual(["run", "--root", "/w", "--print-command", "--json"]);
    expect(runArgs("/w", [], { tool: "dictionary" })).toEqual(["run", "--root", "/w", "--print-command", "--json", "--tool", "dictionary"]);
  });

  it("passes the overlay of oxabl.build.args and nothing else of them", () => {
    const extra = ["--no-cache", "--config-overlay", "/o.toml", "--workers", "2", "--config-overlay=/p.toml"];
    expect(overlayArgs(extra)).toEqual(["--config-overlay", "/o.toml", "--config-overlay=/p.toml"]);
    expect(runArgs("/w", extra, undefined)).not.toContain("--no-cache");
    expect(overlayArgs(["--config-overlay"])).toEqual([]);
  });
});

describe("launchError", () => {
  it("drops the prefix, names an old binary and never gives an empty message", () => {
    expect(launchError("error: OpenEdge was not found: `_progres` is not on the PATH.\n")).toBe("OpenEdge was not found: `_progres` is not on the PATH.");
    expect(launchError("error: unrecognized subcommand 'run'")).toContain("Update oxabl");
    expect(launchError("")).toContain("no message");
  });
});

describe("notRunnable", () => {
  it("is an include file", () => {
    expect(notRunnable("/w/a.i")).toContain("include");
    expect(notRunnable("/w/a.p")).toBeUndefined();
    expect(notRunnable("/w/A.W")).toBeUndefined();
  });
});

describe("the terminal", () => {
  const options = terminalOptions(launch, "oxabl: a.p", "linux");

  it("starts a shell that gets the command as its arguments, in the directory and with the variables", () => {
    expect(options).toMatchObject({ name: "oxabl: a.p", shellPath: "/bin/sh", cwd: "/w", env: launch.env });
    expect(options.shellArgs.slice(2)).toEqual(["oxabl-run", ...launch.command]);
  });
});

// The Unix wrapper is `/bin/sh`; Windows has its own wrapper in PowerShell, which the next block runs.
describe.skipIf(process.platform === "win32")("the terminal script on Unix", () => {
  const runScript = (command: string[], input: string) => {
    const shaped = terminalOptions({ ...launch, command, env: {} }, "x", "linux");
    return spawnSync(shaped.shellPath, shaped.shellArgs, { input, encoding: "utf8" });
  };

  it("keeps the output, says the exit code and ends with it, for a zero and a non-zero code", () => {
    const ok = runScript(["sh", "-c", "echo hello"], "\n");
    expect(ok.stdout).toContain("hello");
    expect(ok.stdout).toContain("[oxabl] exited with code 0");
    expect(ok.status).toBe(0);
    const failed = runScript(["sh", "-c", "echo oops >&2; exit 3"], "\n");
    expect(failed.stderr).toContain("oops");
    expect(failed.stdout).toContain("[oxabl] exited with code 3");
    expect(failed.status).toBe(3);
  });

  it("passes an argument with a space or a quote as one word", () => {
    const got = runScript(["printf", "[%s]", "a b", "it's;rm -rf x"], "\n");
    expect(got.stdout).toContain("[a b][it's;rm -rf x]");
  });

  it("waits for Enter before it closes", async () => {
    const shaped = terminalOptions({ ...launch, command: ["true"], env: {} }, "x", "linux");
    const child = spawn(shaped.shellPath, shaped.shellArgs, { stdio: ["pipe", "pipe", "pipe"] });
    let ended = false;
    const exit = new Promise<number | null>((resolve) => child.on("exit", (code) => resolve(code)));
    void exit.then(() => (ended = true));
    await new Promise((resolve) => setTimeout(resolve, 400));
    expect(ended).toBe(false);
    child.stdin.write("\n");
    expect(await exit).toBe(0);
  });
});

// The code of the program has no double quote: Windows PowerShell 5.1 takes the double quotes out of the
// arguments of a native program, so a word with one reaches the program changed.
describe.skipIf(process.platform !== "win32")("the terminal script on Windows", () => {
  const node = process.execPath;
  const runScript = (code: string, words: string[], input: string) => {
    const shaped = terminalOptions({ ...launch, command: [node, "-e", code, "--", ...words], env: {}, cwd: process.cwd(), mode: "character" }, "x", "win32");
    return spawnSync(shaped.shellPath, shaped.shellArgs, { input, encoding: "utf8" });
  };

  it("keeps the output, says the exit code and ends with it, for a zero and a non-zero code", () => {
    const ok = runScript("console.log('hello')", [], "\r\n");
    expect(ok.stdout).toContain("hello");
    expect(ok.stdout).toContain("[oxabl] exited with code 0");
    expect(ok.status).toBe(0);
    const failed = runScript("console.log('oops'); process.exit(3)", [], "\r\n");
    expect(failed.stdout).toContain("oops");
    expect(failed.stdout).toContain("[oxabl] exited with code 3");
    expect(failed.status).toBe(3);
  });

  it("passes an argument with a space or a quote as one word", () => {
    const got = runScript("console.log(process.argv.slice(1).map((word) => '[' + word + ']').join(''))", ["a b", "it's;rm -rf x"], "\r\n");
    expect(got.stdout).toContain("[a b][it's;rm -rf x]");
  });

  it("waits for Enter before it closes", async () => {
    const shaped = terminalOptions({ ...launch, command: [node, "-e", "0"], env: {}, cwd: process.cwd(), mode: "character" }, "x", "win32");
    const child = spawn(shaped.shellPath, shaped.shellArgs, { stdio: ["pipe", "pipe", "pipe"] });
    let ended = false;
    const exit = new Promise<number | null>((resolve) => child.on("exit", (code) => resolve(code)));
    void exit.then(() => (ended = true));
    await new Promise((resolve) => setTimeout(resolve, 2000));
    expect(ended).toBe(false);
    child.stdin.write("\r\n");
    expect(await exit).toBe(0);
  });
});

describe("the terminal on Windows", () => {
  const windows: Launch = {
    ...launch,
    command: ["C:\\Progress\\OpenEdge\\bin\\prowin.exe", "-basekey", "INI", "-ininame", "C:\\w\\my dir\\run.ini", "-p", "a.p"],
    env: { PROPATH: "C:\\w\\src,C:\\Progress\\OpenEdge" },
    cwd: "C:\\w",
    mode: "gui",
  };

  /** The script that PowerShell is given: the base64 of its UTF-16LE text. */
  const scriptOf = (options: ReturnType<typeof terminalOptions>): string => {
    const at = options.shellArgs.indexOf("-EncodedCommand");
    expect(at).toBeGreaterThan(-1);
    return Buffer.from(options.shellArgs[at + 1], "base64").toString("utf16le");
  };

  it("starts PowerShell, not /bin/sh, with the directory and the variables of the launch", () => {
    const options = terminalOptions(windows, "oxabl: a.p", "win32");
    expect(options).toMatchObject({ name: "oxabl: a.p", shellPath: "powershell.exe", cwd: "C:\\w", env: windows.env });
    expect(options.shellArgs.slice(0, 3)).toEqual(["-NoLogo", "-NoProfile", "-EncodedCommand"]);
    expect(options.shellArgs.join(" ")).not.toContain("prowin.exe");
  });

  it("runs the command as quoted words, says the exit code and waits for Enter", () => {
    const script = scriptOf(terminalOptions(windows, "x", "win32"));
    expect(script).toContain("& 'C:\\Progress\\OpenEdge\\bin\\prowin.exe' '-basekey' 'INI' '-ininame' 'C:\\w\\my dir\\run.ini' '-p' 'a.p'");
    expect(script).toContain("[oxabl] exited with code $code. Press Enter to close the terminal.");
    expect(script).toContain("[Console]::ReadLine()");
    expect(script.trimEnd().endsWith("exit $code")).toBe(true);
  });

  it("waits for a graphical client, which does not block PowerShell, and not for the others", () => {
    expect(windowsScript(windows)).toContain("'a.p' | Out-Null;");
    expect(windowsScript({ ...windows, mode: "character" })).not.toContain("Out-Null");
    expect(windowsScript({ ...windows, mode: "batch" })).not.toContain("Out-Null");
  });

  it("makes every word a string literal, so no word is read as code", () => {
    expect(powershellWord("a b")).toBe("'a b'");
    expect(powershellWord("it's")).toBe("'it''s'");
    expect(powershellWord("\u2019x\u2018")).toBe("'\u2019\u2019x\u2018\u2018'");
    const hostile = ["x", "$(calc)", "a'; calc; '", "`n", "line\none"];
    const script = windowsScript({ command: hostile, mode: "character" });
    expect(script).toContain("& 'x' '$(calc)' 'a''; calc; ''' '`n' 'line\none'");
  });

  it("keeps the shell of a Unix window, whatever the command holds", () => {
    expect(terminalOptions(windows, "x", "linux").shellPath).toBe("/bin/sh");
    expect(terminalOptions(windows, "x", "darwin").shellArgs.slice(0, 3)).toEqual(["-c", RUN_SCRIPT, "oxabl-run"]);
  });
});
