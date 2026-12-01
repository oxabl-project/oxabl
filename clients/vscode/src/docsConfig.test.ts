import { describe, expect, it } from "vitest";

import { proversionFor, proversionOf } from "./docsConfig";

describe("the PROVERSION of an oxabl.toml", () => {
  it("is read from the table, a dotted key and an inline table", () => {
    expect(proversionOf('[workspace.preprocessor]\nproversion = "12.8"\n')).toBe("12.8");
    expect(proversionOf('[workspace]\npreprocessor.proversion = "12.2"\n')).toBe("12.2");
    expect(proversionOf('workspace.preprocessor.proversion = \'13.0\'\n')).toBe("13.0");
    expect(proversionOf('[workspace]\npreprocessor = { opsys = "UNIX", proversion = "12.8" }\n')).toBe("12.8");
    expect(proversionOf('[workspace.preprocessor]\nproversion = "12.8" # LTS\n')).toBe("12.8");
  });

  it("is not read from another table, a comment or a string", () => {
    expect(proversionOf('[other]\nproversion = "12.8"\n')).toBeUndefined();
    expect(proversionOf('[workspace.preprocessor]\n# proversion = "12.8"\n')).toBeUndefined();
    expect(proversionOf('[workspace.preprocessor]\nnote = """\nproversion = "12.8"\n"""\n')).toBeUndefined();
    expect(proversionOf("[workspace]\nname = \"x\"\n")).toBeUndefined();
  });
});

describe("the PROVERSION for a directory", () => {
  const files: Record<string, string> = {
    "/work/a/oxabl.toml": '[workspace.preprocessor]\nproversion = "12.8"\n',
    "/work/b/oxabl.toml": '[workspace]\nname = "b"\n',
  };
  const read = async (file: string) => files[file];

  it("comes from the nearest oxabl.toml", async () => {
    expect(await proversionFor("/work/a/src/deep", read)).toBe("12.8");
  });

  it("stops at the nearest file, also when it sets none", async () => {
    expect(await proversionFor("/work/b/src", read)).toBeUndefined();
  });

  it("is none when no file is found", async () => {
    expect(await proversionFor("/elsewhere/x", read)).toBeUndefined();
  });
});
