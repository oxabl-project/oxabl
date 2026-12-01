import * as path from "node:path";
import { describe, expect, it } from "vitest";

import { READ_ONLY_SCHEMES, viewedFile } from "./readOnly";

const root = path.join(path.sep, "w", "project");
const file = path.join(root, "src", "main.p");

describe("viewedFile", () => {
  it("gives the path of a git document inside a workspace folder", () => {
    expect(viewedFile({ scheme: "git", fsPath: file }, [root])).toBe(file);
  });

  it("serves the schemes of a diff view and no other", () => {
    expect(READ_ONLY_SCHEMES).toEqual(["git", "gitlens"]);
    expect(viewedFile({ scheme: "gitlens", fsPath: file }, [root])).toBe(file);
    for (const scheme of ["untitled", "output", "vscode-userdata", "https", "pr"]) {
      expect(viewedFile({ scheme, fsPath: file }, [root])).toBeUndefined();
    }
  });

  it("leaves a document outside every folder to the grammar", () => {
    expect(viewedFile({ scheme: "git", fsPath: path.join(path.sep, "w", "other", "main.p") }, [root])).toBeUndefined();
    expect(viewedFile({ scheme: "git", fsPath: path.join(path.sep, "w", "project2", "main.p") }, [root])).toBeUndefined();
    expect(viewedFile({ scheme: "git", fsPath: file }, [])).toBeUndefined();
  });

  it("takes the folder that holds the file, whichever it is", () => {
    const other = path.join(path.sep, "w", "other");
    expect(viewedFile({ scheme: "git", fsPath: file }, [other, root])).toBe(file);
  });

  it("refuses a path that is not absolute", () => {
    expect(viewedFile({ scheme: "git", fsPath: path.join("src", "main.p") }, [root])).toBeUndefined();
  });
});
