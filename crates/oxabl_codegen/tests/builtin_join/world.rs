//! A synthetic reflected catalog and crawl, built as JSON. The types are synthetic: no name is a
//! class of a product. The roots are the types that the join needs to exist (`Progress.Lang.Object`
//! and the two owners of the implicit rows of the enums).

use oxabl_codegen::builtin_join::{Built, JoinError, build};
use serde_json::{Map, Value, json};

pub const OBJECT: &str = "Progress.Lang.Object";
pub const ENUM: &str = "Progress.Lang.Enum";
pub const FLAGS_ENUM: &str = "Progress.Lang.FlagsEnum";

pub struct World {
    pub reflected: Vec<Value>,
    pub crawl: Map<String, Value>,
    pub api_docs: String,
    pub reference_docs: String,
}

/// A loaded type with no member.
pub fn loaded(name: &str, kind: &str) -> Value {
    json!({
        "name": name, "kind": kind, "documented": true, "complete": true,
        "abstract": false, "final": false, "flags_enum": false,
        "inherits": null, "implements": [],
        "constructors": [], "methods": [], "properties": [], "events": [], "variables": [],
        "enum": []
    })
}

pub fn not_loaded(name: &str) -> Value {
    json!({"name": name, "not_loaded": 15287, "complete": false})
}

/// The page entry of a type of the crawl.
pub fn page(kind: &str, page: &str) -> Value {
    json!({"kind": kind, "package": "Demo", "page": page})
}

pub fn set(value: &mut Value, key: &str, to: Value) {
    value[key] = to;
}

pub fn push(value: &mut Value, key: &str, item: Value) {
    value[key]
        .as_array_mut()
        .expect("the key holds a list")
        .push(item);
}

pub fn param(mode: &str, name: &str, ty: &str) -> Value {
    json!({"mode": mode, "name": name, "type": ty})
}

pub fn method(name: &str, returns: &str, params: Vec<Value>) -> Value {
    json!({
        "name": name, "access": "public", "static": false, "abstract": false, "final": false,
        "override": false, "returns": returns, "params": params
    })
}

pub fn property(name: &str, ty: &str, get: Option<&str>, set: Option<&str>) -> Value {
    json!({
        "name": name, "access": "public", "static": false, "abstract": false, "final": false,
        "override": false, "type": ty, "get": get, "set": set
    })
}

pub fn constructor(access: &str, params: Vec<Value>) -> Value {
    json!({"access": access, "params": params})
}

impl World {
    pub fn new() -> World {
        let mut world = World {
            reflected: Vec::new(),
            crawl: Map::new(),
            api_docs: "12.8".to_string(),
            reference_docs: "13.1".to_string(),
        };
        let mut object = loaded(OBJECT, "class");
        push(&mut object, "constructors", constructor("public", vec![]));
        push(
            &mut object,
            "methods",
            method("ToString", "CHARACTER", vec![]),
        );
        world.add(object, "Progress.Lang.Object-class.html");
        let mut enum_root = loaded(ENUM, "class");
        set(&mut enum_root, "inherits", json!(OBJECT));
        push(
            &mut enum_root,
            "methods",
            method("ToObject", OBJECT, vec![]),
        );
        world.add(enum_root, "Progress.Lang.Enum-class.html");
        let mut flags_root = loaded(FLAGS_ENUM, "class");
        set(&mut flags_root, "inherits", json!(ENUM));
        push(
            &mut flags_root,
            "methods",
            method("IsFlagSet", "LOGICAL", vec![]),
        );
        world.add(flags_root, "Progress.Lang.FlagsEnum-class.html");
        world
    }

    /// A loaded and documented type, with its page.
    pub fn add(&mut self, ty: Value, page_name: &str) {
        let name = ty["name"].as_str().expect("a name").to_string();
        let kind = ty["kind"].as_str().expect("a kind").to_string();
        let key = match ty["type_params"].as_array() {
            Some(params) => {
                let names: Vec<&str> = params.iter().filter_map(Value::as_str).collect();
                format!("{name}<{}>", names.join(","))
            }
            None => name,
        };
        self.crawl.insert(key, page(&kind, page_name));
        self.reflected.push(ty);
    }

    /// A type that the crawl documents and the runtime does not load.
    pub fn add_not_loaded(&mut self, name: &str, entry: Value) {
        self.crawl.insert(name.to_string(), entry);
        self.reflected
            .push(not_loaded(name.split('<').next().unwrap_or(name)));
    }

    /// A type that the runtime loads and no page documents.
    pub fn add_undocumented(&mut self, name: &str, kind: &str) {
        let mut ty = loaded(name, kind);
        set(&mut ty, "documented", json!(false));
        set(&mut ty, "complete", json!(false));
        self.reflected.push(ty);
    }

    pub fn reflected_text(&self) -> String {
        json!({
            "format": 1, "openedge": "12.8.9", "proversion": "12.8",
            "types": self.reflected
        })
        .to_string()
    }

    pub fn crawl_text(&self) -> String {
        let record = |bundle: &str, version: &str| {
            json!({
                "bundle_id": bundle, "docs_version": version,
                "docs_last_modified": "2026-01-02", "crawled_at": "2026-01-03T04:05:06Z"
            })
        };
        json!({
            "bundle_ids": ["openedge-abl-api-reference-128", "abl-reference"],
            "crawls": [
                record("openedge-abl-api-reference-128", &self.api_docs),
                record("abl-reference", &self.reference_docs)
            ],
            "types": self.crawl
        })
        .to_string()
    }

    pub fn build(&self) -> Result<Built, JoinError> {
        build(&self.reflected_text(), &self.crawl_text())
    }

    pub fn built(&self) -> Built {
        self.build().expect("the synthetic world joins")
    }

    /// The type of the world with this name, as JSON that a test can change.
    pub fn reflected_mut(&mut self, name: &str) -> &mut Value {
        self.reflected
            .iter_mut()
            .find(|ty| ty["name"] == name)
            .unwrap_or_else(|| panic!("no type {name}"))
    }
}
