//! The language model tools of the VS Code extension (`contributes.languageModelTools`
//! in `clients/vscode/package.json`) ask the daemon's tools (`oxabl/tool`). The
//! manifest has to hold a static schema, so this test fails when a schema and the
//! daemon's list disagree about an input, and when a tool exists on one side only.

use std::collections::BTreeSet;
use std::path::PathBuf;

use serde_json::Value;

/// The language model tool of each daemon tool that has one. The daemon's `hover`,
/// `outline` and `workspace_symbols` are for `oxabl mcp` only: `workspace_symbols`
/// serves the `name` of `oxabl_references` and `oxabl_definition` inside the extension.
const PAIRS: [(&str, &str); 11] = [
    ("oxabl_check", "check"),
    ("oxabl_explain", "explain"),
    ("oxabl_effects", "effects"),
    ("oxabl_table_usage", "table_usage"),
    ("oxabl_field_usage", "field_usage"),
    ("oxabl_index_usage", "index_usage"),
    ("oxabl_schema_diff", "schema_diff"),
    ("oxabl_what_if", "what_if"),
    ("oxabl_expand", "expand"),
    ("oxabl_references", "references"),
    ("oxabl_definition", "definition"),
];

/// The tools that no daemon tool backs. `oxabl_compile` asks `oxabl/checkSyntax`, the three views
/// ask `oxabl/compileView`, and `oxabl_build` runs `oxabl build`. All start the worker command of
/// `oxabl.toml`. `oxabl mcp --allow-build` serves the same four with the same inputs under the names
/// `build`, `xref`, `listing` and `debug_listing` (`mcp_stdio.rs` compares those schemas).
const WORKER_TOOLS: [&str; 5] = [
    "oxabl_compile",
    "oxabl_xref",
    "oxabl_listing",
    "oxabl_debug_listing",
    "oxabl_build",
];

/// Inputs that the extension adds to every schema, or to the two that name a symbol.
const EXTENSION_INPUTS: [&str; 2] = ["folder", "name"];

fn manifest() -> Value {
    let path = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../clients/vscode/package.json");
    let text = std::fs::read_to_string(&path).unwrap_or_else(|e| panic!("{}: {e}", path.display()));
    serde_json::from_str(&text).expect("package.json is JSON")
}

fn contributed(manifest: &Value) -> Vec<&Value> {
    manifest["contributes"]["languageModelTools"]
        .as_array()
        .expect("package.json contributes languageModelTools")
        .iter()
        .collect()
}

fn daemon_tools() -> Vec<Value> {
    oxabl_daemon::tools::descriptors()
        .as_array()
        .expect("a list")
        .clone()
}

fn names<'a>(values: impl IntoIterator<Item = &'a Value>, key: &str) -> BTreeSet<String> {
    values
        .into_iter()
        .map(|value| value[key].as_str().expect("a name").to_string())
        .collect()
}

fn required(schema: &Value) -> BTreeSet<String> {
    schema["required"]
        .as_array()
        .into_iter()
        .flatten()
        .map(|name| name.as_str().expect("a name").to_string())
        .collect()
}

#[test]
fn the_manifest_contributes_exactly_the_tools_of_the_extension() {
    let manifest = manifest();
    let tools = contributed(&manifest);
    let expected: BTreeSet<String> = PAIRS
        .iter()
        .map(|(name, _)| (*name).to_string())
        .chain(WORKER_TOOLS.iter().map(|name| (*name).to_string()))
        .collect();
    assert_eq!(names(tools.iter().copied(), "name"), expected);
    let events: BTreeSet<String> = manifest["activationEvents"]
        .as_array()
        .expect("activation events")
        .iter()
        .filter_map(|event| event.as_str()?.strip_prefix("onLanguageModelTool:"))
        .map(str::to_string)
        .collect();
    assert_eq!(events, expected, "each tool activates the extension");
    for tool in tools {
        let name = &tool["name"];
        assert!(
            tool["modelDescription"]
                .as_str()
                .is_some_and(|d| d.len() > 40),
            "{name} has a description for the model"
        );
        assert!(
            tool["userDescription"]
                .as_str()
                .is_some_and(|d| !d.is_empty()),
            "{name} has a description for the person"
        );
        assert_eq!(tool["inputSchema"]["type"], "object");
        assert_eq!(tool["inputSchema"]["additionalProperties"], false);
    }
}

#[test]
fn each_schema_takes_the_inputs_of_its_daemon_tool() {
    let manifest = manifest();
    let tools = contributed(&manifest);
    let daemon = daemon_tools();
    for (name, daemon_name) in PAIRS {
        let schema = &tools
            .iter()
            .find(|tool| tool["name"] == name)
            .unwrap_or_else(|| panic!("{name} is contributed"))["inputSchema"];
        let backing = &daemon
            .iter()
            .find(|tool| tool["name"] == daemon_name)
            .unwrap_or_else(|| panic!("the daemon has {daemon_name}"))["inputSchema"];
        let properties = schema["properties"].as_object().expect("properties");
        for (input, wanted) in backing["properties"].as_object().expect("properties") {
            let got = properties
                .get(input)
                .unwrap_or_else(|| panic!("{name} lacks the input `{input}` of {daemon_name}"));
            for key in ["type", "minimum", "maximum"] {
                assert_eq!(
                    got.get(key),
                    wanted.get(key),
                    "{name}: `{input}` differs from {daemon_name} in `{key}`"
                );
            }
        }
        let own: BTreeSet<&str> = properties
            .keys()
            .map(String::as_str)
            .filter(|input| backing["properties"].get(*input).is_none())
            .collect();
        let allowed: BTreeSet<&str> = if matches!(daemon_name, "references" | "definition") {
            EXTENSION_INPUTS.into_iter().collect()
        } else {
            BTreeSet::from(["folder"])
        };
        assert_eq!(own, allowed, "{name} adds inputs the daemon tool lacks");
        if !matches!(daemon_name, "references" | "definition") {
            assert_eq!(
                required(schema),
                required(backing),
                "{name}: required inputs"
            );
        }
    }
}

#[test]
fn the_tools_that_start_a_worker_take_a_file_and_the_build_takes_files() {
    let manifest = manifest();
    let tools = contributed(&manifest);
    let find = |name: &str| {
        tools
            .iter()
            .find(|tool| tool["name"] == name)
            .unwrap_or_else(|| panic!("{name} is contributed"))
    };
    for name in [
        "oxabl_compile",
        "oxabl_xref",
        "oxabl_listing",
        "oxabl_debug_listing",
    ] {
        let tool = find(name);
        assert_eq!(
            required(&tool["inputSchema"]),
            BTreeSet::from(["path".to_string()]),
            "{name} asks for a file"
        );
    }
    let build = find("oxabl_build");
    assert!(required(&build["inputSchema"]).is_empty());
    assert_eq!(build["inputSchema"]["properties"]["files"]["type"], "array");
    for name in WORKER_TOOLS {
        assert!(
            find(name)["modelDescription"]
                .as_str()
                .is_some_and(|d| d.contains("[build.workers]")),
            "the model learns when {name} works"
        );
    }
}
