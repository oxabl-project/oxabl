//! `oxabl schema`: the JSON Schema of `oxabl.toml` that editors read.

use std::process::Command;

use serde_json::Value;

fn schema() -> Value {
    let out = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .arg("schema")
        .output()
        .expect("oxabl schema starts");
    assert!(out.status.success(), "{out:?}");
    serde_json::from_slice(&out.stdout).expect("the schema is JSON")
}

/// Every key of every object in `value`.
fn keys(value: &Value, found: &mut Vec<String>) {
    match value {
        Value::Object(map) => {
            for (key, part) in map {
                found.push(key.clone());
                keys(part, found);
            }
        }
        Value::Array(parts) => parts.iter().for_each(|part| keys(part, found)),
        _ => {}
    }
}

/// The server of a TOML editor runs out of stack on a reference in `allOf`.
#[test]
fn the_schema_writes_each_table_in_its_place() {
    let mut found = Vec::new();
    keys(&schema(), &mut found);
    for keyword in ["$ref", "allOf", "definitions"] {
        assert!(!found.iter().any(|key| key == keyword), "found `{keyword}`");
    }
}

/// What a table keeps when it is written in its place: the keys beside a
/// reference, the keys that a type adds to a flattened one, and the values that
/// a map of rule names takes.
#[test]
fn a_table_in_its_place_keeps_its_keys() {
    let schema = schema();
    let workspace = &schema["properties"]["workspace"]["properties"];

    let style = &workspace["style"];
    let text = style["description"].as_str().expect("a description");
    assert!(text.starts_with("Formatter style rules"), "{text}");
    for key in ["preset", "keyword_case"] {
        assert!(style["properties"][key].is_object(), "no `{key}`");
    }

    let severity = &workspace["lint"]["additionalProperties"]["enum"];
    let severity = severity.as_array().expect("the severities of a rule");
    assert!(severity.contains(&Value::from("off")), "{severity:?}");
}
