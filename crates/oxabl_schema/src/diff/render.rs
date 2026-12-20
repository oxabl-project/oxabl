//! The text and the JSON of a [`SchemaDiff`].
//!
//! The text has one line for each change:
//!
//! ```text
//! + table t
//! - field t.f
//! ~ field t.f: FORMAT "x(8)" -> "x(10)"
//! > field t.a -> t.b
//! ```
//!
//! An attribute that a side does not set shows as `(none)`, and a physical
//! attribute ends with `(physical)`. A field or index of a renamed table is
//! listed under the new name of the table. The JSON is written here by hand
//! because the crate has no JSON dependency; its strings are escaped as JSON
//! requires, and the CLI tests parse it.

use super::{AttrChange, AttrClass, ObjectChange, SchemaDiff, TableDiff};

impl SchemaDiff {
    /// One line for each change. An empty diff is an empty string. The hints
    /// that were not applied are not part of it: the caller shows them.
    pub fn to_text(&self) -> String {
        let mut out = String::new();
        for table in &self.tables {
            table_text(&mut out, table);
        }
        for sequence in &self.sequences {
            let object = Object {
                kind: "sequence",
                path: sequence.name.clone(),
                was: renamed_from(&sequence.change, ""),
                change: &sequence.change,
                attributes: &sequence.attributes,
            };
            object_text(&mut out, &object);
        }
        out
    }

    /// The diff as one JSON object: `version`, `a` and `b` (the paths the
    /// caller names), `tables`, `sequences` and `hintProblems`.
    pub fn to_json(&self, a: &[String], b: &[String]) -> String {
        let mut out = String::from("{\"version\":1,\"a\":");
        strings(&mut out, a);
        out.push_str(",\"b\":");
        strings(&mut out, b);
        out.push_str(",\"tables\":[");
        list(&mut out, &self.tables, |out, table| {
            object_json(out, &table.name, &table.change, &table.attributes, |out| {
                out.push_str(",\"fields\":[");
                list(out, &table.fields, |out, f| {
                    object_json(out, &f.name, &f.change, &f.attributes, |_| {});
                });
                out.push_str("],\"indexes\":[");
                list(out, &table.indexes, |out, i| {
                    object_json(out, &i.name, &i.change, &i.attributes, |_| {});
                });
                out.push(']');
            });
        });
        out.push_str("],\"sequences\":[");
        list(&mut out, &self.sequences, |out, s| {
            object_json(out, &s.name, &s.change, &s.attributes, |_| {});
        });
        out.push_str("],\"hintProblems\":");
        strings(&mut out, &self.hint_problems);
        out.push('}');
        out
    }
}

/// One object as the text shows it.
struct Object<'a> {
    kind: &'static str,
    /// The name in the second schema, with its table for a field or index.
    path: String,
    /// The name in the first schema, with its table, of a renamed object.
    was: Option<String>,
    change: &'a ObjectChange,
    attributes: &'a [AttrChange],
}

fn table_text(out: &mut String, table: &TableDiff) {
    let table_was = match &table.change {
        ObjectChange::Renamed { from } => from.as_str(),
        _ => table.name.as_str(),
    };
    let table_object = Object {
        kind: "table",
        path: table.name.clone(),
        was: renamed_from(&table.change, ""),
        change: &table.change,
        attributes: &table.attributes,
    };
    object_text(out, &table_object);
    let members = table
        .fields
        .iter()
        .map(|f| ("field", &f.name, &f.change, f.attributes.as_slice()))
        .chain(
            table
                .indexes
                .iter()
                .map(|i| ("index", &i.name, &i.change, i.attributes.as_slice())),
        );
    for (kind, name, change, attributes) in members {
        let object = Object {
            kind,
            path: format!("{}.{name}", table.name),
            was: renamed_from(change, table_was),
            change,
            attributes,
        };
        object_text(out, &object);
    }
}

/// The path of the first schema for a renamed object. `table` is the table of
/// a field or index, empty for a table.
fn renamed_from(change: &ObjectChange, table: &str) -> Option<String> {
    let ObjectChange::Renamed { from } = change else {
        return None;
    };
    Some(if table.is_empty() {
        from.clone()
    } else {
        format!("{table}.{from}")
    })
}

fn object_text(out: &mut String, object: &Object<'_>) {
    let (kind, here) = (object.kind, &object.path);
    match (object.change, &object.was) {
        (ObjectChange::Added, _) => out.push_str(&format!("+ {kind} {here}\n")),
        (ObjectChange::Removed, _) => out.push_str(&format!("- {kind} {here}\n")),
        (ObjectChange::Renamed { .. }, Some(was)) => {
            out.push_str(&format!("> {kind} {was} -> {here}\n"));
        }
        _ => {}
    }
    for attribute in object.attributes {
        let shown = |value: &Option<String>| value.clone().unwrap_or_else(|| "(none)".into());
        let class = match attribute.class {
            AttrClass::Logical | AttrClass::NotStored => "",
            AttrClass::Physical => " (physical)",
        };
        out.push_str(&format!(
            "~ {kind} {here}: {} {} -> {}{class}\n",
            attribute.keyword,
            shown(&attribute.old),
            shown(&attribute.new)
        ));
    }
}

fn object_json(
    out: &mut String,
    name: &str,
    change: &ObjectChange,
    attributes: &[AttrChange],
    members: impl FnOnce(&mut String),
) {
    out.push_str("{\"name\":");
    string(out, name);
    let (word, from) = match change {
        ObjectChange::Added => ("added", None),
        ObjectChange::Removed => ("removed", None),
        ObjectChange::Renamed { from } => ("renamed", Some(from)),
        ObjectChange::Changed => ("changed", None),
        ObjectChange::Same => ("same", None),
    };
    out.push_str(",\"change\":");
    string(out, word);
    if let Some(from) = from {
        out.push_str(",\"from\":");
        string(out, from);
    }
    out.push_str(",\"attributes\":[");
    list(out, attributes, |out, a| {
        out.push_str("{\"keyword\":");
        string(out, &a.keyword);
        out.push_str(",\"class\":");
        string(out, a.class.as_str());
        out.push_str(",\"old\":");
        optional(out, a.old.as_deref());
        out.push_str(",\"new\":");
        optional(out, a.new.as_deref());
        out.push('}');
    });
    out.push(']');
    members(out);
    out.push('}');
}

fn list<T>(out: &mut String, items: &[T], mut each: impl FnMut(&mut String, &T)) {
    for (at, item) in items.iter().enumerate() {
        if at > 0 {
            out.push(',');
        }
        each(out, item);
    }
}

fn strings(out: &mut String, items: &[String]) {
    out.push('[');
    list(out, items, |out, s| string(out, s));
    out.push(']');
}

fn optional(out: &mut String, value: Option<&str>) {
    match value {
        Some(text) => string(out, text),
        None => out.push_str("null"),
    }
}

fn string(out: &mut String, text: &str) {
    out.push('"');
    for ch in text.chars() {
        match ch {
            '"' => out.push_str("\\\""),
            '\\' => out.push_str("\\\\"),
            '\n' => out.push_str("\\n"),
            '\r' => out.push_str("\\r"),
            '\t' => out.push_str("\\t"),
            c if u32::from(c) < 0x20 => out.push_str(&format!("\\u{:04x}", u32::from(c))),
            c => out.push(c),
        }
    }
    out.push('"');
}
