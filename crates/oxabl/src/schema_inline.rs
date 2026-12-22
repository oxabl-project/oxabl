//! Writes each table of the `oxabl.toml` schema in its place.
//!
//! `schemars` names the schema of each type in `definitions` and wraps a
//! described reference to it in `allOf`. Taplo, which serves completion in TOML
//! editors, runs out of stack on that form. The inline mode of `schemars` 0.8 is
//! no help: it drops the keys that a type adds to a flattened one.

use serde_json::{Map, Value};

/// More levels than the configuration nests. A type that holds itself passes it.
const DEPTH_MAX: u32 = 64;

const DEFINITIONS: &str = "#/definitions/";

/// Replace each reference of `schema` with the definition it names, and remove
/// `definitions`. The keys beside a reference win over those of the definition.
pub(crate) fn inline_references(schema: &mut Value) {
    let definitions = match schema.as_object_mut() {
        Some(root) => match root.remove("definitions") {
            Some(Value::Object(definitions)) => definitions,
            _ => Map::new(),
        },
        None => Map::new(),
    };
    inline(schema, &definitions, 0);
}

fn inline(value: &mut Value, definitions: &Map<String, Value>, depth: u32) {
    assert!(
        depth < DEPTH_MAX,
        "a type of the configuration holds itself"
    );
    match value {
        Value::Object(map) => {
            while let Some(name) = take_reference(map) {
                let Some(Value::Object(definition)) = definitions.get(&name) else {
                    panic!("the schema names no definition `{name}`");
                };
                for (key, part) in definition {
                    if !map.contains_key(key) {
                        map.insert(key.clone(), part.clone());
                    }
                }
            }
            for part in map.values_mut() {
                inline(part, definitions, depth + 1);
            }
        }
        Value::Array(parts) => {
            for part in parts {
                inline(part, definitions, depth + 1);
            }
        }
        _ => {}
    }
}

/// Remove the reference of `map` and give the name in it: a `$ref`, or an
/// `allOf` that holds one `$ref` and nothing else.
fn take_reference(map: &mut Map<String, Value>) -> Option<String> {
    let name = |value: &Value| {
        let name = value.as_str()?.strip_prefix(DEFINITIONS)?;
        Some(name.to_string())
    };
    if let Some(found) = map.get("$ref").and_then(name) {
        map.remove("$ref");
        return Some(found);
    }
    let found = match map.get("allOf")?.as_array()?.as_slice() {
        [Value::Object(only)] if only.len() == 1 => only.get("$ref").and_then(name)?,
        _ => return None,
    };
    map.remove("allOf");
    Some(found)
}
