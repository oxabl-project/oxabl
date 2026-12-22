import * as fs from "node:fs";
import * as path from "node:path";
import { describe, expect, it } from "vitest";

const root = path.join(__dirname, "..", "..", "..");
const contributes = JSON.parse(fs.readFileSync(path.join(__dirname, "..", "package.json"), "utf8")).contributes;

describe("oxabl.toml validation by Even Better TOML", () => {
  it("names the schema of the oxabl release by an absolute https URL", () => {
    const cargoToml = fs.readFileSync(path.join(root, "crates/oxabl/Cargo.toml"), "utf8");
    const version = /^\[package\][^[]*?^version = "([^"]+)"/ms.exec(cargoToml)?.[1];

    expect(contributes.tomlValidation).toEqual([
      {
        fileMatch: "oxabl.toml",
        url: `https://github.com/oxabl-project/oxabl/releases/download/oxabl-v${version}/oxabl.schema.json`,
      },
    ]);
  });

  it("sets no schema association: Taplo does not read a relative path", () => {
    expect(contributes.configurationDefaults).not.toHaveProperty(["evenBetterToml.schema.associations"]);
  });
});
