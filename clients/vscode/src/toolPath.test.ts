import * as fs from "node:fs";
import * as os from "node:os";
import * as path from "node:path";
import { afterAll, beforeAll, describe, expect, it } from "vitest";

import { resolveInside } from "./toolPath";

let base: string;
let root: string;
let outside: string;

beforeAll(() => {
  base = fs.realpathSync.native(fs.mkdtempSync(path.join(os.tmpdir(), "oxabl-toolpath-")));
  root = path.join(base, "folder");
  outside = path.join(base, "elsewhere");
  fs.mkdirSync(path.join(root, "src"), { recursive: true });
  fs.mkdirSync(outside);
  fs.writeFileSync(path.join(root, "src", "a.p"), "MESSAGE 1.\n");
  fs.writeFileSync(path.join(outside, "secret.p"), "MESSAGE 2.\n");
  fs.symlinkSync(path.join(outside, "secret.p"), path.join(root, "link.p"));
  fs.symlinkSync(outside, path.join(root, "linked-dir"));
  fs.symlinkSync(path.join(root, "src", "a.p"), path.join(root, "inner-link.p"));
});

afterAll(() => {
  fs.rmSync(base, { recursive: true, force: true });
});

describe("resolveInside", () => {
  it("takes a file below the folder, relative or absolute", async () => {
    expect(await resolveInside(root, "src/a.p")).toEqual({ path: path.join(root, "src", "a.p") });
    expect(await resolveInside(root, path.join(root, "src", "a.p"))).toEqual({ path: path.join(root, "src", "a.p") });
  });

  it("takes a file that does not exist yet, below the folder", async () => {
    expect(await resolveInside(root, "src/new.p")).toEqual({ path: path.join(root, "src", "new.p") });
    expect(await resolveInside(root, "nodir/new.p")).toEqual({ path: path.join(root, "nodir", "new.p") });
  });

  it("follows a link that stays below the folder", async () => {
    expect(await resolveInside(root, "inner-link.p")).toEqual({ path: path.join(root, "src", "a.p") });
  });

  it("refuses a file anywhere else on the machine", async () => {
    const answer = await resolveInside(root, "/etc/passwd");
    expect(answer).toHaveProperty("error");
    expect((answer as { error: string }).error).toContain("is outside the workspace folder");
  });

  it("refuses a path that climbs out with `..`", async () => {
    expect(await resolveInside(root, "../elsewhere/secret.p")).toHaveProperty("error");
    expect(await resolveInside(root, "src/../../elsewhere/secret.p")).toHaveProperty("error");
  });

  it("refuses a sibling folder with the same prefix", async () => {
    fs.mkdirSync(`${root}-more`, { recursive: true });
    expect(await resolveInside(root, `${root}-more/a.p`)).toHaveProperty("error");
  });

  it("refuses a link to a file outside the folder", async () => {
    expect(await resolveInside(root, "link.p")).toHaveProperty("error");
  });

  it("refuses a file below a link to a directory outside the folder, also one that does not exist", async () => {
    expect(await resolveInside(root, "linked-dir/secret.p")).toHaveProperty("error");
    expect(await resolveInside(root, "linked-dir/none.p")).toHaveProperty("error");
  });

  it("says the same for a file outside that exists and one that does not", async () => {
    for (const file of ["/etc/passwd", "/etc/no-such-file-oxabl"]) {
      const answer = (await resolveInside(root, file)) as { error: string };
      expect(answer.error).toBe(`${file} is outside the workspace folder ${root}: a tool reads only files below it`);
    }
  });

  it("refuses everything when the window has no folder", async () => {
    expect(await resolveInside(undefined, "a.p")).toHaveProperty("error");
  });
});
