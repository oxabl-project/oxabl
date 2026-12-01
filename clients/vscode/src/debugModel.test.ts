import * as fs from "node:fs";
import * as path from "node:path";
import { describe, expect, it } from "vitest";

import {
  checkConfig,
  debugApprovalKey,
  debugApprovalText,
  derivedFields,
  merge,
  notDebuggable,
  parameterFilesOf,
  programFile,
  targetOf,
} from "./debugModel";
import { approvalKey, type Launch } from "./runModel";

const launch: Launch = {
  command: ["_progres", "-b", "-pf", "/w/db.pf", "-p", "a.p"],
  env: { PROPATH: "/w/build/r:/w/src", TERM: "dumb" },
  cwd: "/w",
  mode: "batch",
  program: "a.p",
  tool: null,
  propath: ["/w/build/r", "/w/src"],
  programAt: [5],
  parameterFiles: ["/w/db.pf"],
  warnings: [],
};

const fieldsOf = (value: ReturnType<typeof derivedFields>) => {
  if ("error" in value) {
    throw new Error(value.error);
  }
  return value.fields;
};

describe("derivedFields", () => {
  it("puts the wrapper where oxabl run put the program, and takes the rest of the setup as it is", () => {
    expect(fieldsOf(derivedFields(launch, { program: "/w/src/a.p" }))).toEqual({
      command: ["_progres", "-b", "-pf", "/w/db.pf", "-p", "{wrapper}"],
      cwd: "/w",
      env: { TERM: "dumb" },
      propath: ["/w/build/r", "/w/src"],
      program: "a.p",
    });
  });

  it("names the class, not the placeholder program, for a class", () => {
    const fields = fieldsOf(derivedFields({ ...launch, program: "oxabl-debug.p" }, { class: "app.Main" }));
    expect(fields).toMatchObject({ class: "app.Main", command: expect.arrayContaining(["{wrapper}"]) });
    expect(fields).not.toHaveProperty("program");
  });

  it("gives the AVM its PROPATH through docker exec, because the variable of the process does not reach the container", () => {
    const docker = { ...launch, command: ["docker", "exec", "-i", "-w", "/w", "dev", "_progres", "-b", "-p", "a.p"], programAt: [9] };
    expect(fieldsOf(derivedFields(docker, { program: "a.p" })).command).toEqual([
      "docker", "exec", "-e", "PROPATH={propath}", "-i", "-w", "/w", "dev", "_progres", "-b", "-p", "{wrapper}",
    ]);
    const podman = { ...docker, command: ["/usr/bin/podman", ...docker.command.slice(1)] };
    expect((fieldsOf(derivedFields(podman, { program: "a.p" })).command as string[]).slice(1, 4)).toEqual(["exec", "-e", "PROPATH={propath}"]);
    // Another command that happens to name docker later is not a container command.
    const other = { ...launch, command: ["ssh", "host", "docker", "exec", "-p", "a.p"], programAt: [5] };
    expect(fieldsOf(derivedFields(other, { program: "a.p" })).command).not.toContain("-e");
  });

  it("refuses a command in which the program is not where oxabl run put it after -p", () => {
    for (const bad of [
      { ...launch, programAt: [] },
      { ...launch, programAt: [5, 3] },
      { ...launch, programAt: [4] },
      { ...launch, programAt: [0] },
      { ...launch, command: ["sh", "-c", "_progres -p a.p"], programAt: [] },
      { ...launch, command: ["_progres", "-b", "-x", "a.p"], programAt: [3] },
    ]) {
      expect(derivedFields(bad, { program: "a.p" }), JSON.stringify(bad.command)).toMatchObject({ error: expect.stringContaining("{wrapper}") });
    }
  });

  it("refuses a launch with no program name", () => {
    expect(derivedFields({ ...launch, program: null }, { program: "a.p" })).toMatchObject({ error: expect.stringContaining("no program") });
  });
});

describe("merge", () => {
  const derived = { command: ["x", "{wrapper}"], cwd: "/w", env: { TERM: "dumb" }, propath: ["/w"], program: "a.p" };

  it("keeps what the person set, adds what they left out, and takes the program from the derivation", () => {
    const merged = merge(
      { type: "oxabl", request: "launch", name: "n", program: "/w/src/a.p", stopOnEntry: true, cwd: "/elsewhere", env: { A: "1" }, terminateCommand: undefined },
      derived,
    );
    expect(merged).toEqual({
      type: "oxabl",
      request: "launch",
      name: "n",
      program: "a.p",
      stopOnEntry: true,
      cwd: "/elsewhere",
      command: ["x", "{wrapper}"],
      propath: ["/w"],
      env: { TERM: "dumb", A: "1" },
    });
  });

  it("lets the person's variable replace one of the project", () => {
    expect(merge({ env: { TERM: "xterm" } }, derived).env).toEqual({ TERM: "xterm" });
  });
});

describe("checkConfig", () => {
  it("names the field that has the wrong type", () => {
    expect(checkConfig({ command: "x" })).toContain('"command"');
    expect(checkConfig({ command: [1] })).toContain('"command"');
    expect(checkConfig({ command: [] })).toContain("empty");
    expect(checkConfig({ env: { A: 1 } })).toContain('"env"');
    expect(checkConfig({ terminateCommand: "kill" })).toContain('"terminateCommand"');
    expect(checkConfig({ cwd: 3 })).toContain('"cwd"');
    expect(checkConfig({ propath: "/w" })).toContain('"propath"');
  });

  it("accepts a good configuration, and needs the port of an attach", () => {
    expect(checkConfig({ request: "launch", command: ["x"], env: { A: "1" }, propath: ["/w"], cwd: "/w" })).toBeUndefined();
    expect(checkConfig({ request: "attach" })).toContain("port");
    expect(checkConfig({ request: "attach", port: "9999" })).toContain("port");
    expect(checkConfig({ request: "attach", port: 0 })).toContain("port");
    expect(checkConfig({ request: "attach", port: 70000 })).toContain("port");
    expect(checkConfig({ request: "attach", port: 9999, host: "h" })).toBeUndefined();
  });
});

describe("targetOf", () => {
  it("is a program or a class, and never both or none", () => {
    expect(targetOf({ program: "a.p" })).toEqual({ program: "a.p" });
    expect(targetOf({ class: "app.Main" })).toEqual({ class: "app.Main" });
    expect(targetOf({ program: "a.p", class: "app.Main" })).toHaveProperty("error");
    expect(targetOf({})).toHaveProperty("error");
    expect(targetOf({ program: "" })).toHaveProperty("error");
  });
});

describe("programFile", () => {
  it("makes a relative program a path of the folder and leaves an absolute one", () => {
    expect(programFile("src/a.p", "/w")).toBe("/w/src/a.p");
    expect(programFile("/x/a.p", "/w")).toBe("/x/a.p");
    expect(programFile("a.p", undefined)).toBe("a.p");
  });
});

describe("notDebuggable", () => {
  it("is an include and a class", () => {
    expect(notDebuggable("/w/a.i")).toContain("include");
    expect(notDebuggable("/w/A.cls")).toContain("class");
    expect(notDebuggable("/w/a.p")).toBeUndefined();
    expect(notDebuggable("/w/a.w")).toBeUndefined();
  });
});

describe("parameterFilesOf", () => {
  it("lists the -pf files and reads a relative one from the directory of the AVM", () => {
    expect(parameterFilesOf(["_progres", "-pf", "db.pf", "-pf", "/abs/x.pf", "-pf", "{root}/r.pf", "-b"], "/w", "/work")).toEqual([
      "/w/db.pf",
      "/abs/x.pf",
      "/work/r.pf",
    ]);
    expect(parameterFilesOf(["_progres", "-pf"], "/w", "/w")).toEqual([]);
  });
});

describe("debugApprovalKey", () => {
  const config = { command: ["_progres", "-b", "-p", "{wrapper}"], env: { TERM: "dumb" }, cwd: "/w", propath: ["/w"], program: "a.p" };

  it("is the same for another program and another PROPATH, and differs for anything that changes what runs", () => {
    expect(debugApprovalKey({ ...config, program: "b.p", propath: ["/elsewhere"] })).toBe(debugApprovalKey(config));
    for (const changed of [
      { ...config, command: ["evil", ...config.command.slice(1)] },
      { ...config, command: [...config.command, "-extra"] },
      { ...config, env: { ...config.env, LD_PRELOAD: "/x.so" } },
      { ...config, cwd: "/elsewhere" },
      { ...config, root: "/work" },
      { ...config, wrapperPath: "/tmp/w.p" },
      { ...config, wrapperAvmPath: "/tmp/w.p" },
      { ...config, terminateCommand: ["sh", "-c", "x"] },
    ]) {
      expect(debugApprovalKey(changed), JSON.stringify(changed)).not.toBe(debugApprovalKey(config));
    }
  });

  it("changes with the content of a parameter file", () => {
    expect(debugApprovalKey(config, ["aa"])).not.toBe(debugApprovalKey(config, ["bb"]));
    expect(debugApprovalKey(config, ["aa"])).toBe(debugApprovalKey(config, ["aa"]));
  });

  it("is never the key of a run of the same words", () => {
    const run = { ...launch, command: config.command, env: config.env, cwd: config.cwd, programAt: [] };
    expect(debugApprovalKey(config)).not.toBe(approvalKey(run));
  });
});

describe("debugApprovalText", () => {
  const config = { command: ["_progres", "-b", "-p", "{wrapper}"], env: { TERM: "dumb" }, cwd: "/w" };

  it("shows the command, the variables, the directory and where the command comes from", () => {
    const { message, detail } = debugApprovalText("/w", config, "oxabl.toml");
    expect(message).toBe("Debug with this command from oxabl.toml?");
    expect(detail).toContain("TERM=dumb _progres -b -p '{wrapper}'");
    expect(detail).toContain("starts in /w");
    expect(detail).toContain("oxabl.toml of /w");
    expect(debugApprovalText("/w", config, "launch.json").detail).toContain("launch configuration");
  });

  it("shows the terminate command, and says that a container command kills in the container", () => {
    expect(debugApprovalText("/w", { ...config, terminateCommand: ["ssh", "h", "kill", "{pid}"] }, "launch.json").detail).toContain("ssh h kill '{pid}'");
    expect(debugApprovalText("/w", { ...config, command: ["docker", "exec", "c", "_progres"] }, "oxabl.toml").detail).toContain("kill -KILL");
    expect(debugApprovalText("/w", config, "oxabl.toml").detail).not.toContain("kill");
  });

  it("writes out the characters that a person cannot see", () => {
    const { detail } = debugApprovalText("/w\u202e", { ...config, cwd: "/w\u001b[2J", env: { X: "a\nb" } }, "oxabl.toml");
    expect(detail).not.toMatch(/[\u001b\u202e]/);
    expect(detail).toContain("/w\\x1b[2J");
  });
});

describe("the launch schema of package.json", () => {
  const manifest = JSON.parse(fs.readFileSync(path.join(__dirname, "..", "package.json"), "utf8"));
  const debuggers = manifest.contributes.debuggers as { type: string; languages: string[]; configurationAttributes: Record<string, { properties: Record<string, unknown> }> }[];

  /** The camelCase names of the fields of a struct of `crates/oxabl_dap/src/args.rs`. */
  function fieldsOfStruct(name: string): string[] {
    const source = fs.readFileSync(path.join(__dirname, "..", "..", "..", "crates", "oxabl_dap", "src", "args.rs"), "utf8");
    const start = source.indexOf(`pub struct ${name} {`);
    const body = source.slice(start, source.indexOf("\n}", start));
    return [...body.matchAll(/^\s+pub (\w+):/gm)].map(([, field]) => field.replace(/_(\w)/g, (_, c: string) => c.toUpperCase()));
  }

  it("describes exactly the arguments that the adapter reads", () => {
    const [oxabl] = debuggers;
    expect(oxabl.type).toBe("oxabl");
    expect(oxabl.languages).toEqual(["abl"]);
    expect(Object.keys(oxabl.configurationAttributes.launch.properties).sort()).toEqual(fieldsOfStruct("LaunchArguments").sort());
    expect(Object.keys(oxabl.configurationAttributes.attach.properties).sort()).toEqual(fieldsOfStruct("AttachArguments").sort());
  });

  it("allows breakpoints in ABL files and puts a debug button next to the run button", () => {
    expect(manifest.contributes.breakpoints).toEqual([{ language: "abl" }]);
    const buttons = manifest.contributes.menus["editor/title/run"] as { command: string; when: string }[];
    expect(buttons.map((button) => button.command)).toEqual(["oxabl.run", "oxabl.debug"]);
    expect(buttons[1].when).toBe(buttons[0].when);
    expect(manifest.activationEvents).toContain("onDebugResolve:oxabl");
  });

  it("has launch snippets that are valid configurations of the type", () => {
    const [oxabl] = debuggers as unknown as { configurationSnippets: { body: Record<string, unknown> }[]; initialConfigurations: Record<string, unknown>[] }[];
    expect(oxabl.configurationSnippets.length).toBeGreaterThanOrEqual(4);
    for (const body of [...oxabl.configurationSnippets.map((snippet) => snippet.body), ...oxabl.initialConfigurations]) {
      expect(body.type).toBe("oxabl");
      expect(["launch", "attach"]).toContain(body.request);
      const known = Object.keys(manifest.contributes.debuggers[0].configurationAttributes[body.request as string].properties);
      for (const key of Object.keys(body)) {
        expect(["type", "request", "name", ...known], `${String(body.name)}: ${key}`).toContain(key);
      }
    }
  });
});
