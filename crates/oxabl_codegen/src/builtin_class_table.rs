//! Compile `resources/progress_builtin_classes.json` into the static table the
//! semantic resolver looks built-in class names up in.
//!
//! The JSON stays the checked-in source of truth; the table is a sorted
//! `&'static` slice, so a lookup costs no startup parse and pulls no JSON
//! parser into the WASM payload. Each member is one line of ABL-like text in a
//! flat table, which `builtin_members.rs` reads on a completion request only.

use std::fmt::Write as _;

use crate::progress_docs::{
    ABL_REFERENCE_BUNDLE_ID, BuiltinIndex, DEFAULT_BUNDLE_ID, DOCS_HOST, Member, TypeEntry,
    TypeKind, is_identifier, strip_type_prefix,
};

/// The JSON the table is compiled from, relative to the workspace root.
pub const JSON_PATH: &str = "resources/progress_builtin_classes.json";
/// The generated table, relative to the workspace root.
pub const TABLE_RS_PATH: &str = "crates/oxabl_semantic/src/builtin_classes.rs";

/// One table row, in lookup order.
struct Row<'a> {
    key: String,
    name: &'a str,
    kind: &'static str,
    type_params: Vec<&'a str>,
    inherits: Option<&'a str>,
    implements: &'a [String],
    is_final: bool,
    page: &'a str,
    reference: bool,
    members: Vec<String>,
}

/// Read the JSON index at `path`.
pub fn read_index(path: &std::path::Path) -> Result<BuiltinIndex, String> {
    let text =
        std::fs::read_to_string(path).map_err(|e| format!("reading {}: {e}", path.display()))?;
    serde_json::from_str(&text).map_err(|e| format!("parsing {}: {e}", path.display()))
}

/// Split `HashMap<K,V>` into `HashMap` and `["K", "V"]`.
fn split_generic(name: &str) -> (&str, Vec<&str>) {
    match name.split_once('<') {
        Some((base, rest)) => (
            base,
            rest.trim_end_matches('>')
                .split(',')
                .map(str::trim)
                .filter(|p| !p.is_empty())
                .collect(),
        ),
        None => (name, Vec::new()),
    }
}

/// A string slice literal, laid out the way rustfmt lays out a struct field
/// holding one at `indent`: on one line while the array fits rustfmt's
/// 60-column `array_width` (the items, without the brackets), otherwise one item per line.
pub(crate) fn str_slice(field: &str, items: &[&str], indent: usize) -> String {
    let pad = " ".repeat(indent);
    let inner = items
        .iter()
        .map(|s| format!("{s:?}"))
        .collect::<Vec<_>>()
        .join(", ");
    let one_line = format!("{pad}{field}: &[{inner}],");
    if inner.len() <= 60 && one_line.len() <= 100 {
        return format!("{one_line}\n");
    }
    let mut out = format!("{pad}{field}: &[\n");
    for item in items {
        let _ = writeln!(out, "{pad}    {item:?},");
    }
    let _ = writeln!(out, "{pad}],");
    out
}

/// Parents that the crawled class pages leave out. The reference page of
/// `Progress.Lang.AppError` says that it inherits `Progress.Lang.ProError`,
/// but in a form the crawl does not read.
const SUPERTYPE_FIXES: &[(&str, &str)] = &[("Progress.Lang.AppError", "Progress.Lang.ProError")];

fn supertype_fix(name: &str) -> Option<&'static str> {
    SUPERTYPE_FIXES
        .iter()
        .find(|(class, _)| *class == name)
        .map(|(_, parent)| *parent)
}

/// Whether the page of a type is in the ABL Reference. Its `Progress.*`
/// pages end in the kind of the type; the other pages are in the API
/// reference.
fn in_abl_reference(page: &str) -> bool {
    let stem = page.trim_end_matches(".html");
    let stem = stem.rsplit_once('_').map_or(stem, |(head, tail)| {
        if tail.bytes().all(|b| b.is_ascii_digit()) {
            head
        } else {
            stem
        }
    });
    ["-class", "-interface", "-enumeration"]
        .iter()
        .any(|kind| stem.ends_with(kind))
}

/// The name of a member as a line of the table: an ABL identifier, after the
/// `Type:` prefix that a page can put before it. Anything else is text of
/// the page that is no name, and no table is written with it.
fn member_name<'a>(class: &str, name: &'a str) -> Result<&'a str, String> {
    let bare = strip_type_prefix(name);
    if is_identifier(bare) {
        Ok(bare)
    } else {
        Err(format!(
            "{class}: the member name {name:?} is not an ABL identifier"
        ))
    }
}

/// A type as the table writes it, or `?` for the text of a page that is no
/// type name. The pages add the kind of a type to it (`Progress.Lang.Enum
/// class`, `... enumeration`, `CLASS System.Enum`) and put the word
/// `EXTENT` after the type of an array.
fn type_text(raw: &str) -> String {
    let words: Vec<&str> = raw.split_whitespace().collect();
    let (extent, words) = match words.split_last() {
        Some((&"EXTENT", rest)) => (true, rest),
        _ => (false, &words[..]),
    };
    let words = match words {
        [first, rest @ ..] if first.eq_ignore_ascii_case("CLASS") && !rest.is_empty() => rest,
        _ => words,
    };
    let words = match words {
        [rest @ .., last]
            if !rest.is_empty()
                && ["class", "interface", "enumeration"]
                    .iter()
                    .any(|kind| last.eq_ignore_ascii_case(kind)) =>
        {
            rest
        }
        _ => words,
    };
    let [name] = words else {
        return "?".to_string();
    };
    let base = name.strip_suffix("[]").unwrap_or(name);
    let simple = base.split_once('<').map_or(base, |(head, _)| head);
    if !simple.split('.').all(is_identifier) || base.contains('<') && !base.ends_with('>') {
        return "?".to_string();
    }
    if extent {
        format!("{name} EXTENT")
    } else {
        (*name).to_string()
    }
}

/// The members of `entry` as lines of `BUILTIN_MEMBERS`: methods, then
/// properties, then events, then enum members, each sorted by name. An enum
/// member is a static property of the enum `class`.
fn member_lines(class: &str, entry: &TypeEntry) -> Result<Vec<String>, String> {
    let mut lines = Vec::new();
    for method in &entry.methods {
        let returns = method
            .return_type
            .as_deref()
            .map_or_else(|| "VOID".to_string(), type_text);
        lines.push(format!(
            "METHOD {}{}({}) AS {returns}",
            statik(method),
            member_name(class, &method.name)?,
            params(method)
        ));
    }
    for property in &entry.properties {
        let ty = property
            .return_type
            .as_deref()
            .map_or_else(|| "?".to_string(), type_text);
        lines.push(format!(
            "PROPERTY {}{} AS {ty}",
            statik(property),
            member_name(class, &property.name)?
        ));
    }
    for event in &entry.events {
        lines.push(format!(
            "EVENT {}{}({})",
            statik(event),
            member_name(class, &event.name)?,
            params(event)
        ));
    }
    for name in &entry.enum_members {
        lines.push(format!(
            "PROPERTY STATIC {} AS {class}",
            member_name(class, name)?
        ));
    }
    Ok(lines)
}

fn statik(member: &Member) -> &'static str {
    if member.is_static { "STATIC " } else { "" }
}

/// `name AS type, ...`, or the type alone where the page names no parameter.
fn params(member: &Member) -> String {
    member
        .params
        .iter()
        .map(|p| {
            let ty = type_text(&p.type_name);
            match &p.name {
                Some(name) if is_identifier(name) => format!("{name} AS {ty}"),
                _ => ty,
            }
        })
        .collect::<Vec<_>>()
        .join(", ")
}

/// The docs version that the crawl recorded for `bundle_id`.
fn docs_version<'a>(index: &'a BuiltinIndex, bundle_id: &str) -> Result<&'a str, String> {
    index
        .crawl_of(bundle_id)
        .map(|crawl| crawl.docs_version.as_str())
        .ok_or_else(|| format!("bundle `{bundle_id}` has no crawl record"))
}

/// Generate `builtin_classes.rs` from `index`.
pub fn generate(index: &BuiltinIndex) -> Result<String, String> {
    index.check_crawls()?;
    let mut rows: Vec<Row<'_>> = index
        .types
        .iter()
        .map(|(name, entry)| {
            let (base, type_params) = split_generic(name);
            Ok(Row {
                key: base.to_ascii_lowercase(),
                name: base,
                kind: match entry.kind {
                    TypeKind::Class => "Class",
                    TypeKind::Interface => "Interface",
                    TypeKind::Enum => "Enum",
                },
                type_params,
                inherits: entry.inherits.as_deref().or_else(|| supertype_fix(base)),
                implements: &entry.implements,
                is_final: entry.is_final,
                page: &entry.page,
                reference: in_abl_reference(&entry.page),
                members: member_lines(base, entry)?,
            })
        })
        .collect::<Result<_, String>>()?;
    rows.sort_by(|a, b| a.key.cmp(&b.key));
    if let Some(pair) = rows.windows(2).find(|w| w[0].key == w[1].key) {
        return Err(format!(
            "two built-in types share the lookup key `{}`",
            pair[0].key
        ));
    }

    let mut out = String::new();
    out.push_str("// Generated by oxabl_codegen - DO NOT EDIT\n\n");
    let api_docs = docs_version(index, DEFAULT_BUNDLE_ID)?;
    let reference_docs = docs_version(index, ABL_REFERENCE_BUNDLE_ID)?;
    let _ = writeln!(
        out,
        "//! The documented built-in classes, interfaces and enums. The `OpenEdge.*` and `Ccs.*`\n\
         //! types, with their members, are from the OpenEdge {api_docs} API reference; the `Progress.*`\n\
         //! types, with their members, are from the ABL Reference, which is the current docs\n\
         //! (OpenEdge {reference_docs} when they were crawled), so a `Progress.*` member that is new after\n\
         //! {api_docs} is listed."
    );
    out.push_str(
        "//!
//! Compiled from `resources/progress_builtin_classes.json` by
//! `cargo run -p oxabl_codegen -- builtin-class-table`. A name is looked up
//! case-insensitively and without its generic parameters, the way ABL source
//! names a type: `progress.collections.hashmap` finds `HashMap<K,V>`.
//! The members are lines of ABL-like text in one string, read on a completion
//! request only.

use std::cmp::Ordering;

use crate::ClassKind;

/// One documented built-in type.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[non_exhaustive]
pub struct BuiltinClass {
    /// The lookup key: the name folded to lowercase.
    key: &'static str,
    /// The qualified name as documented, without generic parameters.
    pub name: &'static str,
    pub kind: ClassKind,
    /// The generic type parameters, `[\"K\", \"V\"]` for `HashMap<K,V>`.
    pub type_params: &'static [&'static str],
    /// The parent class or super-interface, as documented. A .NET parent
    /// (`System.Object`) names no type in this table.
    pub inherits: Option<&'static str>,
    /// The implemented interfaces, as documented.
    pub implements: &'static [&'static str],
    /// The documentation says that no class inherits it.
    pub is_final: bool,
    /// The file name of its reference page.
    page: &'static str,
    /// The page is in the ABL Reference, else in the API reference.
    reference: bool,
    /// The byte range of its own members in `BUILTIN_MEMBERS`.
    members: (u32, u32),
}

impl BuiltinClass {
",
    );
    out.push_str(&format!(
        "    /// The reference page of the type.
    pub fn url(&self) -> String {{
        let bundle = if self.reference {{
            {ABL_REFERENCE_BUNDLE_ID:?}
        }} else {{
            {DEFAULT_BUNDLE_ID:?}
        }};
        format!(
            {:?},
            self.page
        )
    }}
",
        format!("{DOCS_HOST}/bundle/{{bundle}}/page/{{}}")
    ));
    out.push_str(
        "
    /// The members the type documents itself, not the inherited ones, as
    /// lines that [`BuiltinMember::parse`](crate::BuiltinMember::parse) reads.
    pub fn member_lines(&self) -> impl Iterator<Item = &'static str> {
        let (start, end) = self.members;
        BUILTIN_MEMBERS[start as usize..end as usize].split_terminator('\\n')
    }
}

/// Every documented built-in type, sorted by lookup key.
pub fn all_builtin_classes() -> &'static [BuiltinClass] {
    BUILTIN_CLASSES
}

/// The documented built-in type named `name`, which may be written in any case
/// and with generic arguments.
pub fn builtin_class(name: &str) -> Option<&'static BuiltinClass> {
    builtin_class_in(\"\", name)
}

/// Whether a documented built-in type has the simple name `name`: the last part
/// of its qualified name, in any case. A name that a built-in type shares with
/// a class of the workspace is one that the compiler may read either way.
pub fn builtin_has_simple_name(name: &str) -> bool {
    BUILTIN_CLASSES.iter().any(|class| {
        class
            .name
            .rsplit('.')
            .next()
            .is_some_and(|simple| simple.eq_ignore_ascii_case(name))
    })
}

/// [`builtin_class`] for the name `prefix` followed by `name`, without
/// building the joined string.
pub(crate) fn builtin_class_in(prefix: &str, name: &str) -> Option<&'static BuiltinClass> {
    let name = name.split_once('<').map_or(name, |(base, _)| base);
    BUILTIN_CLASSES
        .binary_search_by(|class| compare_folded(class.key, prefix, name))
        .ok()
        .map(|i| &BUILTIN_CLASSES[i])
}

fn compare_folded(key: &str, prefix: &str, name: &str) -> Ordering {
    let wanted = prefix
        .bytes()
        .chain(name.bytes())
        .map(|b| b.to_ascii_lowercase());
    key.bytes().cmp(wanted)
}

",
    );
    let _ = writeln!(
        out,
        "/// Sorted by `key` ({} entries).\nstatic BUILTIN_CLASSES: &[BuiltinClass] = &[",
        rows.len()
    );
    let mut start = 0usize;
    for row in &rows {
        out.push_str("    BuiltinClass {\n");
        let _ = writeln!(out, "        key: {:?},", row.key);
        let _ = writeln!(out, "        name: {:?},", row.name);
        let _ = writeln!(out, "        kind: ClassKind::{},", row.kind);
        out.push_str(&str_slice("type_params", &row.type_params, 8));
        match row.inherits {
            Some(parent) => {
                let _ = writeln!(out, "        inherits: Some({parent:?}),");
            }
            None => out.push_str("        inherits: None,\n"),
        }
        let implements: Vec<&str> = row.implements.iter().map(String::as_str).collect();
        out.push_str(&str_slice("implements", &implements, 8));
        out.push_str(&format!("        is_final: {},\n", row.is_final));
        out.push_str(&format!("        page: {:?},\n", row.page));
        out.push_str(&format!("        reference: {},\n", row.reference));
        let end = start + row.members.iter().map(|line| line.len() + 1).sum::<usize>();
        out.push_str(&format!("        members: ({start}, {end}),\n"));
        start = end;
        out.push_str("    },\n");
    }
    out.push_str("];\n\n");
    let lines: usize = rows.iter().map(|row| row.members.len()).sum();
    out.push_str(&format!(
        "/// The members of each type, one line each ({lines} lines, {start} bytes), in the order of\n\
         /// `BUILTIN_CLASSES`. One string holds them all, so the table needs no pointer for each line.\n\
         pub(crate) static BUILTIN_MEMBERS: &str = \"\\\n"
    ));
    for row in &rows {
        for line in &row.members {
            out.push_str(&format!("{}\\n\\\n", line.escape_debug()));
        }
    }
    out.push_str("\";\n");
    Ok(out)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn generated_table_matches_checked_in_catalog() {
        let root = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
        let index = read_index(&root.join(JSON_PATH)).unwrap();
        let expected = std::fs::read_to_string(root.join(TABLE_RS_PATH)).unwrap();
        assert_eq!(generate(&index).unwrap(), expected);
    }

    #[test]
    fn generic_names_split_into_base_and_parameters() {
        assert_eq!(
            split_generic("Progress.Collections.HashMap<K,V>"),
            ("Progress.Collections.HashMap", vec!["K", "V"])
        );
        assert_eq!(
            split_generic("Progress.Lang.Object"),
            ("Progress.Lang.Object", vec![])
        );
    }

    #[test]
    fn a_long_slice_breaks_one_item_per_line() {
        assert_eq!(
            str_slice("implements", &["A", "B"], 8),
            "        implements: &[\"A\", \"B\"],\n"
        );
        let long = "OpenEdge.Core.Collections.IStringStringMap";
        assert_eq!(
            str_slice("implements", &[long, long], 8),
            format!(
                "        implements: &[\n            {long:?},\n            {long:?},\n        ],\n"
            )
        );
    }

    fn member(name: &str, return_type: Option<&str>, params: &[(Option<&str>, &str)]) -> Member {
        Member {
            name: name.to_string(),
            return_type: return_type.map(str::to_string),
            params: params
                .iter()
                .map(|(name, ty)| crate::progress_docs::Param {
                    name: name.map(str::to_string),
                    type_name: ty.to_string(),
                })
                .collect(),
            is_static: false,
            is_abstract: false,
            is_final: false,
        }
    }

    fn crawl(bundle: &str, version: &str) -> crate::progress_docs::BundleCrawl {
        crate::progress_docs::BundleCrawl {
            bundle_id: bundle.to_string(),
            docs_version: version.to_string(),
            docs_last_modified: "2026-01-02".to_string(),
            crawled_at: "2026-01-03T04:05:06Z".to_string(),
        }
    }

    fn index_with(methods: Vec<Member>, properties: Vec<Member>) -> BuiltinIndex {
        let entry = TypeEntry {
            kind: TypeKind::Class,
            package: "Progress.Lang".to_string(),
            page: "Progress.Lang.Thing-class.html".to_string(),
            inherits: None,
            implements: Vec::new(),
            is_abstract: false,
            is_final: false,
            constructors: Vec::new(),
            methods,
            properties,
            events: Vec::new(),
            enum_members: Vec::new(),
        };
        BuiltinIndex {
            bundle_ids: vec![
                DEFAULT_BUNDLE_ID.to_string(),
                ABL_REFERENCE_BUNDLE_ID.to_string(),
            ],
            version: "12.8".to_string(),
            generated_at: String::new(),
            crawls: vec![
                crawl(DEFAULT_BUNDLE_ID, "12.8"),
                crawl(ABL_REFERENCE_BUNDLE_ID, "13.1"),
            ],
            packages: Vec::new(),
            types: [("Progress.Lang.Thing".to_string(), entry)].into(),
        }
    }

    #[test]
    fn a_member_name_that_is_no_identifier_is_refused() {
        for bad in [
            "file-name at line line-number",
            "&ltFile> Files",
            "Name\nproperty",
            "",
            "[ return-value = ] class-reference:Invoke",
        ] {
            let index = index_with(Vec::new(), vec![member(bad, Some("CHARACTER"), &[])]);
            let error = generate(&index).unwrap_err();
            assert!(error.contains("not an ABL identifier"), "{bad}: {error}");
            let index = index_with(vec![member(bad, None, &[])], Vec::new());
            assert!(generate(&index).is_err(), "{bad}");
        }
    }

    #[test]
    fn a_type_prefix_of_a_member_name_is_stripped() {
        let index = index_with(
            vec![member("EnumHelper:Add", Some("INT64"), &[])],
            Vec::new(),
        );
        let table = generate(&index).unwrap();
        assert!(table.contains("METHOD Add() AS INT64\\n"), "{table}");
        assert!(!table.contains("EnumHelper"));
    }

    #[test]
    fn the_text_of_a_page_is_not_written_as_a_type() {
        let cases = [
            (
                "Progress.Reflect.Method class EXTENT",
                "Progress.Reflect.Method EXTENT",
            ),
            (
                "Progress.Reflect.AccessMode enumeration",
                "Progress.Reflect.AccessMode",
            ),
            ("CLASS System.Enum", "System.Enum"),
            ("CHARACTER[]", "CHARACTER[]"),
            (
                "Progress.Collections.IMap<K,V>",
                "Progress.Collections.IMap<K,V>",
            ),
            ("Enum type", "?"),
            ("The type of the data member", "?"),
            ("INTEGER )", "?"),
            ("[", "?"),
        ];
        for (raw, wanted) in cases {
            assert_eq!(type_text(raw), wanted, "{raw}");
        }
        let index = index_with(
            vec![member(
                "Run",
                Some("Any data type"),
                &[(Some("x y"), "INTEGER"), (None, "Enum type")],
            )],
            Vec::new(),
        );
        let table = generate(&index).unwrap();
        assert!(table.contains("METHOD Run(INTEGER, ?) AS ?\\n"), "{table}");
    }

    #[test]
    fn the_header_says_which_docs_each_part_comes_from() {
        let mut index = index_with(Vec::new(), Vec::new());
        index.bundle_ids = vec![
            DEFAULT_BUNDLE_ID.to_string(),
            ABL_REFERENCE_BUNDLE_ID.to_string(),
        ];
        index.crawls = vec![
            crawl(DEFAULT_BUNDLE_ID, "12.8"),
            crawl(ABL_REFERENCE_BUNDLE_ID, "13.1"),
        ];
        let table = generate(&index).unwrap();
        assert!(table.contains("the OpenEdge 12.8 API reference"));
        assert!(table.contains("the ABL Reference"));
        assert!(table.contains("(OpenEdge 13.1 when they were crawled)"));

        index.crawls[0].docs_version = "12.9".to_string();
        index.crawls[1].docs_version = "14.0".to_string();
        let table = generate(&index).unwrap();
        assert!(table.contains("the OpenEdge 12.9 API reference"));
        assert!(table.contains("(OpenEdge 14.0 when they were crawled)"));
        assert!(table.contains("is new after\n//! 12.9 is listed"));
        assert!(!table.contains("13.1") && !table.contains("12.8"));
    }

    #[test]
    fn the_page_url_is_written_from_the_bundle_constants() {
        let table = generate(&index_with(Vec::new(), Vec::new())).unwrap();
        let url = table
            .split("pub fn url(&self) -> String {")
            .nth(1)
            .and_then(|rest| rest.split("/// The members the type").next())
            .unwrap();
        for bundle in [DEFAULT_BUNDLE_ID, ABL_REFERENCE_BUNDLE_ID] {
            assert!(url.contains(&format!("{bundle:?}")), "{url}");
        }
        assert!(
            url.contains(&format!("{DOCS_HOST}/bundle/{{bundle}}/page/{{}}")),
            "{url}"
        );
    }

    #[test]
    fn a_bundle_without_a_version_or_a_crawl_time_is_refused() {
        let complete = index_with(Vec::new(), Vec::new());
        assert!(generate(&complete).is_ok());

        let mut no_record = index_with(Vec::new(), Vec::new());
        no_record.crawls.clear();
        let error = generate(&no_record).unwrap_err();
        assert!(error.contains("no crawl record"), "{error}");

        let mut other_bundle = index_with(Vec::new(), Vec::new());
        other_bundle.crawls = vec![crawl("openedge-abl-api-reference-128", "12.8")];
        let error = generate(&other_bundle).unwrap_err();
        assert!(
            error.contains("`abl-reference` has no crawl record"),
            "{error}"
        );

        for field in ["docs_version", "docs_last_modified", "crawled_at"] {
            let mut index = index_with(Vec::new(), Vec::new());
            let record = &mut index.crawls[0];
            match field {
                "docs_version" => record.docs_version.clear(),
                "docs_last_modified" => record.docs_last_modified.clear(),
                _ => record.crawled_at.clear(),
            }
            let error = generate(&index).unwrap_err();
            assert!(error.contains(&format!("no `{field}`")), "{field}: {error}");
        }
    }

    #[test]
    fn the_checked_in_index_records_every_bundle() {
        let root = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
        let index = read_index(&root.join(JSON_PATH)).unwrap();
        assert_eq!(index.check_crawls(), Ok(()));
        assert_eq!(index.crawls.len(), index.bundle_ids.len());
    }
}
