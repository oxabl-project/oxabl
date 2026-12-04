import { describe, expect, it } from "vitest";

import { ProversionCache, proversionFor, proversionOf } from "./docsConfig";
import { native } from "./testPaths";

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
    [native("/work/a/oxabl.toml")]: '[workspace.preprocessor]\nproversion = "12.8"\n',
    [native("/work/b/oxabl.toml")]: '[workspace]\nname = "b"\n',
  };
  const read = async (file: string) => files[file];

  it("comes from the nearest oxabl.toml", async () => {
    expect(await proversionFor(native("/work/a/src/deep"), read)).toBe("12.8");
  });

  it("stops at the nearest file, also when it sets none", async () => {
    expect(await proversionFor(native("/work/b/src"), read)).toBeUndefined();
  });

  it("is none when no file is found", async () => {
    expect(await proversionFor(native("/elsewhere/x"), read)).toBeUndefined();
  });
});

describe("the PROVERSION kept for each directory", () => {
  it("is read once for a directory, and each directory has its own", async () => {
    const files: Record<string, string> = {
      [native("/work/a/oxabl.toml")]: '[workspace.preprocessor]\nproversion = "12.8"\n',
      [native("/work/b/oxabl.toml")]: '[workspace.preprocessor]\nproversion = "12.2"\n',
    };
    const reads: string[] = [];
    const cache = new ProversionCache(async (file) => {
      reads.push(file);
      return files[file];
    });
    expect(await cache.get(native("/work/a/src"))).toBe("12.8");
    expect(await cache.get(native("/work/b/src"))).toBe("12.2");
    const count = reads.length;
    expect(await cache.get(native("/work/a/src"))).toBe("12.8");
    expect(await cache.get(native("/work/b/src"))).toBe("12.2");
    expect(reads).toHaveLength(count);
  });

  it("reads again after clear, and keeps a directory with no version", async () => {
    let text: string | undefined = '[workspace.preprocessor]\nproversion = "12.8"\n';
    let reads = 0;
    const cache = new ProversionCache(async () => {
      reads++;
      return text;
    });
    expect(await cache.get(native("/work/a"))).toBe("12.8");
    text = '[workspace.preprocessor]\nproversion = "13.0"\n';
    expect(await cache.get(native("/work/a"))).toBe("12.8");
    cache.clear();
    expect(await cache.get(native("/work/a"))).toBe("13.0");
    text = undefined;
    cache.clear();
    expect(await cache.get(native("/none"))).toBeUndefined();
    const before = reads;
    expect(await cache.get(native("/none"))).toBeUndefined();
    expect(reads).toBe(before);
  });
});
