import { spawn, spawnSync } from "node:child_process";
import { describe, expect, it } from "vitest";

import {
  approvalKey,
  approvalText,
  commandLine,
  findProjectRoot,
  launchError,
  notRunnable,
  overlayArgs,
  parseLaunch,
  runArgs,
  terminalOptions,
  type Launch,
} from "./runModel";

const launch: Launch = {
  command: ["_progres", "-b", "-pf", "/w/my dir/db.pf", "-p", "a.p"],
  env: { PROPATH: "/w/build/r:/w/src", TERM: "dumb" },
  cwd: "/w",
  mode: "batch",
  program: "a.p",
  tool: null,
  propath: ["/w/build/r", "/w/src"],
};

describe("parseLaunch", () => {
  it("reads the document of oxabl run --print-command --json", () => {
    expect(parseLaunch(JSON.stringify(launch) + "\n")).toEqual(launch);
  });

  it("keeps a missing program and tool as null", () => {
    const { program: _program, tool: _tool, ...rest } = launch;
    expect(parseLaunch(JSON.stringify(rest))).toMatchObject({ program: null, tool: null });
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
  const options = terminalOptions(launch, "oxabl: a.p");

  it("starts a shell that gets the command as its arguments, in the directory and with the variables", () => {
    expect(options).toMatchObject({ name: "oxabl: a.p", shellPath: "/bin/sh", cwd: "/w", env: launch.env });
    expect(options.shellArgs.slice(2)).toEqual(["oxabl-run", ...launch.command]);
  });

  const runScript = (command: string[], input: string) => {
    const shaped = terminalOptions({ ...launch, command, env: {} }, "x");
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
    const shaped = terminalOptions({ ...launch, command: ["true"], env: {} }, "x");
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
