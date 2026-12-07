import * as fs from "node:fs";
import * as os from "node:os";
import * as path from "node:path";
import { afterEach, beforeEach, describe, expect, it } from "vitest";

import { initArgs, initProject, initSummary } from "./init";
import { exe, writeStandIn } from "./standIn";

const manifest = JSON.parse(fs.readFileSync(path.join(__dirname, "..", "package.json"), "utf8"));

let tmp: string;
beforeEach(() => {
  tmp = fs.mkdtempSync(path.join(os.tmpdir(), "oxabl-init-"));
});
afterEach(() => {
  fs.rmSync(tmp, { recursive: true, force: true });
});

/** A stand-in program that logs its arguments as JSON and then runs `body` (JavaScript). */
function fakeBinary(body: string): { binary: string; args: () => string[] } {
  const log = path.join(tmp, "args.json");
  const binary = path.join(tmp, exe("oxabl"));
  writeStandIn(
    binary,
    `require("fs").writeFileSync(${JSON.stringify(log)}, JSON.stringify(process.argv.slice(2)));\n${body}\n`,
  );
  return { binary, args: () => JSON.parse(fs.readFileSync(log, "utf8")) };
}

const say = (text: string, stream: "stdout" | "stderr" = "stdout") =>
  `process.${stream}.write(${JSON.stringify(`${text}\n`)});`;

describe("initProject", () => {
  it("runs `oxabl init -- <dir>` and parses stdout outcome and stderr report", async () => {
    const dir = path.join(tmp, "proj");
    const fake = fakeBinary(
      [
        say("source: openedge-project.json", "stderr"),
        say("imported: workspace.name = \"proj\"", "stderr"),
        say("warning: no .df schema file found", "stderr"),
        say(`created ${path.join(dir, "oxabl.toml")}`, "stdout"),
      ].join("\n"),
    );

    const result = await initProject(fake.binary, dir);

    expect(fake.args()).toEqual(["init", "--", dir]);
    expect(result).toEqual({
      ok: true,
      configPath: path.join(dir, "oxabl.toml"),
      outcome: `created ${path.join(dir, "oxabl.toml")}`,
      lines: [
        "source: openedge-project.json",
        "imported: workspace.name = \"proj\"",
        "warning: no .df schema file found",
      ],
      warnings: 1,
    });
    if (result.ok) {
      expect(initSummary(result)).toBe("oxabl: Created oxabl.toml (openedge-project.json) with 1 warning.");
    }
  });

  it("passes --force when replacing an existing oxabl.toml", async () => {
    const dir = path.join(tmp, "-leading-dash");
    expect(initArgs(dir)).toEqual(["init", "--", dir]);
    expect(initArgs(dir, { force: true })).toEqual(["init", "--force", "--", dir]);

    const fake = fakeBinary(
      [
        say("source: scanned directory", "stderr"),
        say(`replaced ${path.join(dir, "oxabl.toml")}`, "stdout"),
      ].join("\n"),
    );
    const result = await initProject(fake.binary, dir, { force: true });

    expect(fake.args()).toEqual(["init", "--force", "--", dir]);
    expect(result.ok).toBe(true);
    if (result.ok) {
      expect(initSummary(result)).toBe("oxabl: Replaced oxabl.toml (scanned directory).");
    }
  });

  it("classifies an existing oxabl.toml refusal as kind: exists", async () => {
    const dir = path.join(tmp, "proj");
    const fake = fakeBinary(
      `${say(`error: ${path.join(dir, "oxabl.toml")} exists; pass --force to replace it, or --stdout to print the new file`, "stderr")}\nprocess.exitCode = 1;`,
    );

    const result = await initProject(fake.binary, dir);

    expect(result).toEqual({
      ok: false,
      kind: "exists",
      configPath: path.join(dir, "oxabl.toml"),
      message: `error: ${path.join(dir, "oxabl.toml")} exists; pass --force to replace it, or --stdout to print the new file`,
    });
  });

  it("says a binary without the init subcommand is too old", async () => {
    const fake = fakeBinary(`${say("error: unrecognized subcommand 'init'", "stderr")}\nprocess.exitCode = 2;`);

    const result = await initProject(fake.binary, tmp);

    expect(result.ok).toBe(false);
    expect(!result.ok && result.kind).toBe("too-old");
    expect(!result.ok && result.message).toContain("too old");
  });

  it("does not throw when the binary cannot start", async () => {
    const result = await initProject(path.join(tmp, "missing"), tmp);

    expect(result.ok).toBe(false);
    expect(!result.ok && result.kind).toBe("error");
  });
});

describe("the init command manifest", () => {
  it("is contributed with its palette title and activates without an ABL file", () => {
    const commands: { command: string; title: string }[] = manifest.contributes.commands;
    expect(commands.find((c) => c.command === "oxabl.init")?.title).toBe("oxabl: Initialize Project");
    expect(manifest.activationEvents).toContain("onCommand:oxabl.init");
  });
});
