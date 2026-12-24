//! Facts of the committed catalog, `resources/progress_builtin_reflected.json`
//! (`docs/design/builtin-catalog.md`, "The catalog"). A change of the importer, the filter or the
//! committed file that loses one of these facts fails here.

use serde_json::{Value, json};
use std::fs;
use std::path::Path;

fn catalog() -> Value {
    let path = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../../resources/progress_builtin_reflected.json");
    let text =
        fs::read_to_string(&path).unwrap_or_else(|e| panic!("reading {}: {e}", path.display()));
    serde_json::from_str(&text).expect("the catalog is JSON")
}

fn type_of<'a>(catalog: &'a Value, name: &str) -> &'a Value {
    catalog["types"]
        .as_array()
        .expect("types")
        .iter()
        .find(|t| t["name"] == name)
        .unwrap_or_else(|| panic!("no type {name}"))
}

fn members<'a>(t: &'a Value, key: &str, name: &str) -> Vec<&'a Value> {
    t[key]
        .as_array()
        .unwrap_or_else(|| panic!("no list {key}"))
        .iter()
        .filter(|m| m["name"] == name)
        .collect()
}

fn one<'a>(t: &'a Value, key: &str, name: &str) -> &'a Value {
    let found = members(t, key, name);
    assert_eq!(found.len(), 1, "{name} in {key} of {}", t["name"]);
    found[0]
}

#[test]
fn byte_bucket_put_bytes_has_four_overloads() {
    let catalog = catalog();
    let bucket = type_of(&catalog, "OpenEdge.Core.ByteBucket");
    assert_eq!(members(bucket, "methods", "PutBytes").len(), 4);
}

#[test]
fn the_character_array_holder_value_is_an_indeterminate_character_extent() {
    let catalog = catalog();
    let holder = type_of(&catalog, "Ccs.Common.Support.ICharacterArrayHolder");
    assert_eq!(
        one(holder, "properties", "Value")["type"],
        "CHARACTER EXTENT"
    );
}

#[test]
fn the_value_of_a_memptr_is_the_primitive_and_not_the_class() {
    let catalog = catalog();
    let memptr = type_of(&catalog, "OpenEdge.Core.Memptr");
    assert_eq!(one(memptr, "properties", "Value")["type"], "MEMPTR");
}

#[test]
fn json_object_get_names_returns_an_indeterminate_character_extent() {
    let catalog = catalog();
    let object = type_of(&catalog, "Progress.Json.ObjectModel.JsonObject");
    assert_eq!(
        one(object, "methods", "GetNames")["returns"],
        "CHARACTER EXTENT"
    );
}

#[test]
fn app_error_has_its_own_members_and_constructors() {
    let catalog = catalog();
    let error = type_of(&catalog, "Progress.Lang.AppError");
    one(error, "methods", "AddMessage");
    one(error, "methods", "RemoveMessage");
    one(error, "properties", "ReturnValue");
    assert_eq!(
        error["constructors"]
            .as_array()
            .expect("constructors")
            .len(),
        3
    );
    assert_eq!(error["complete"], true);
}

#[test]
fn a_hash_algorithm_enum_value_has_its_number() {
    let catalog = catalog();
    let algorithm = type_of(&catalog, "OpenEdge.Core.HashAlgorithmEnum");
    let sha = algorithm["enum"]
        .as_array()
        .expect("enum")
        .iter()
        .find(|v| v["name"] == "SHA-256")
        .expect("SHA-256");
    assert_eq!(sha["value"], 2);
}

#[test]
fn a_protected_method_keeps_its_input_output_parameter() {
    let catalog = catalog();
    let client = type_of(&catalog, "OpenEdge.Net.HTTP.HttpClient");
    let start = one(client, "methods", "RequestTraceStart");
    assert_eq!(start["access"], "protected");
    assert_eq!(start["params"][0]["mode"], "input-output");
}

#[test]
fn no_type_has_a_hidden_list_and_no_member_is_private() {
    let catalog = catalog();
    let types = catalog["types"].as_array().expect("types");
    assert!(types.len() > 1200, "{} types", types.len());
    for t in types {
        assert!(t.get("hidden").is_none(), "{} has a hidden list", t["name"]);
        assert!(
            t["complete"].is_boolean(),
            "{} has no complete flag",
            t["name"]
        );
        for key in [
            "constructors",
            "methods",
            "properties",
            "events",
            "variables",
        ] {
            for member in t.get(key).and_then(Value::as_array).into_iter().flatten() {
                let access = member["access"].as_str().expect("an access");
                assert!(
                    access == "public" || access == "protected",
                    "{} has a member with access {access}",
                    t["name"]
                );
            }
        }
    }
}

#[test]
fn a_type_that_does_not_load_is_never_complete() {
    let catalog = catalog();
    let mut count = 0;
    for t in catalog["types"].as_array().expect("types") {
        if t.get("not_loaded").is_some() {
            count += 1;
            assert_eq!(t["complete"], false, "{}", t["name"]);
            assert_eq!(t["tried"], json!(["windows-gui"]), "{}", t["name"]);
        }
    }
    assert_eq!(count, 23);
}
