//! Black-box tests of the join of the reflected catalog and the crawl
//! (`docs/design/builtin-data-layout.md`, "The join"). Each case of the join has a test with a
//! synthetic catalog and crawl, and each test names the branch of the join that its world needs.

#[path = "builtin_join/world.rs"]
mod world;

use oxabl_codegen::builtin_join::{Case, build, join};
use oxabl_semantic::builtin::{BuiltinMemberKind, BuiltinTypeId, Catalog, Tail};
use serde_json::{Value, json};
use world::{
    ENUM, FLAGS_ENUM, OBJECT, World, constructor, loaded, method, param, property, push, set,
};

fn type_id(catalog: &Catalog<'_>, qualified: &str) -> BuiltinTypeId {
    let (prefix, name) = qualified.rsplit_once('.').unwrap_or(("", qualified));
    catalog
        .type_named(prefix, name)
        .unwrap_or_else(|| panic!("{qualified} is in the catalog"))
}

/// The signatures of the candidates of `name` on `qualified`, nearest first.
fn signatures(catalog: &Catalog<'_>, qualified: &str, name: &str) -> Vec<String> {
    let Some(id) = catalog.member_name(name) else {
        return Vec::new();
    };
    catalog
        .members_named(type_id(catalog, qualified), id)
        .into_iter()
        .map(|member| {
            let mut text = String::new();
            catalog.member(member).write_signature(&mut text);
            text
        })
        .collect()
}

fn own_names(catalog: &Catalog<'_>, qualified: &str) -> Vec<String> {
    catalog
        .ty(type_id(catalog, qualified))
        .own_members()
        .into_iter()
        .map(|member| catalog.member(member).name().to_string())
        .collect()
}

fn error_of(world: &World) -> String {
    match world.build() {
        Ok(_) => panic!("the join must refuse this world"),
        Err(why) => why.to_string(),
    }
}

#[test]
fn a_bundle_without_a_version_or_a_crawl_time_is_refused() {
    let world = World::new();
    world.built();
    let refused = |change: &dyn Fn(&mut Value)| {
        let mut crawl: Value = serde_json::from_str(&world.crawl_text()).expect("JSON");
        change(&mut crawl);
        match join(&world.reflected_text(), &crawl.to_string()) {
            Ok(_) => panic!("the join must refuse this crawl"),
            Err(why) => why.to_string(),
        }
    };

    let error = refused(&|crawl| crawl["crawls"] = json!([]));
    assert!(error.contains("no crawl record"), "{error}");

    let error = refused(&|crawl| {
        crawl["crawls"].as_array_mut().expect("crawls").truncate(1);
    });
    assert!(
        error.contains("`abl-reference` has no crawl record"),
        "{error}"
    );

    for field in ["docs_version", "docs_last_modified", "crawled_at"] {
        let error = refused(&|crawl| crawl["crawls"][0][field] = json!(""));
        assert!(error.contains(&format!("no `{field}`")), "{field}: {error}");
        let error = refused(&|crawl| {
            let record = crawl["crawls"][0].as_object_mut().expect("a record");
            record.remove(field);
        });
        assert!(error.contains(&format!("no `{field}`")), "{field}: {error}");
    }
}

#[test]
fn a_documented_type_that_loads_is_documented_reflected_and_has_its_page() {
    let mut world = World::new();
    let mut ty = loaded("Demo.Base", "class");
    set(&mut ty, "inherits", json!(OBJECT));
    world.add(ty, "Demo.Base-class.html");
    let built = world.built();
    let catalog = Catalog::decode(&built.bytes).expect("valid");
    let base = catalog.ty(type_id(&catalog, "Demo.Base"));
    assert!(base.is_documented() && base.is_reflected());
    assert!(base.in_abl_reference());
    let mut page = String::new();
    base.write_page(&mut page);
    assert_eq!(page, "Demo.Base-class.html");
    assert_eq!(base.parent(), Some(type_id(&catalog, OBJECT)));
    assert_eq!(built.report.count(Case::TypesReflected), 4);
    // The members of the root are the tail that every surface shares, and no surface lists them.
    let to_string = catalog.member_name("ToString").expect("a name");
    assert_eq!(catalog.tail_named(Tail::Object, to_string).len(), 1);
    assert!(catalog.surface(type_id(&catalog, "Demo.Base")).is_empty());
}

#[test]
fn a_page_with_the_suffix_enumeration_class_keeps_its_name() {
    let mut world = World::new();
    world.add_not_loaded(
        "Demo.Kind",
        json!({
            "kind": "class", "package": "Demo", "page": "Demo.Kind-enumeration-class.html"
        }),
    );
    let built = world.built();
    let catalog = Catalog::decode(&built.bytes).expect("valid");
    let kind = catalog.ty(type_id(&catalog, "Demo.Kind"));
    assert!(kind.in_abl_reference());
    let mut page = String::new();
    kind.write_page(&mut page);
    assert_eq!(page, "Demo.Kind-enumeration-class.html");
}

#[test]
fn a_reflected_member_keeps_its_signature_and_every_overload() {
    let mut world = World::new();
    let mut ty = loaded("Demo.Base", "class");
    set(&mut ty, "inherits", json!(OBJECT));
    push(&mut ty, "constructors", constructor("protected", vec![]));
    push(
        &mut ty,
        "constructors",
        constructor("public", vec![param("input", "n", "INT64")]),
    );
    push(
        &mut ty,
        "methods",
        method("Fill", "VOID", vec![param("input", "text", "CHARACTER")]),
    );
    push(
        &mut ty,
        "methods",
        method("Fill", "VOID", vec![param("buffer", "b", "BUFFER")]),
    );
    push(
        &mut ty,
        "methods",
        method(
            "Names",
            "CHARACTER EXTENT",
            vec![param("output", "out", "INTEGER EXTENT 3")],
        ),
    );
    push(
        &mut ty,
        "properties",
        property("Handle", "OpenEdge.Core.Memptr", Some("public"), None),
    );
    world.add(ty, "Demo.Base-class.html");
    let mut memptr = loaded("OpenEdge.Core.Memptr", "class");
    set(&mut memptr, "inherits", json!(OBJECT));
    world.add(memptr, "OpenEdge.Core.Memptr.html");
    let built = world.built();
    let catalog = Catalog::decode(&built.bytes).expect("valid");
    assert_eq!(
        signatures(&catalog, "Demo.Base", "Fill"),
        [
            "METHOD Fill(INPUT text AS CHARACTER) AS VOID",
            "METHOD Fill(BUFFER b) AS VOID"
        ]
    );
    assert_eq!(
        signatures(&catalog, "Demo.Base", "Names"),
        ["METHOD Names(OUTPUT out AS INTEGER EXTENT 3) AS CHARACTER EXTENT"]
    );
    assert_eq!(
        signatures(&catalog, "Demo.Base", "Handle"),
        ["PROPERTY Handle AS OpenEdge.Core.Memptr"]
    );
    let ctors: Vec<String> = catalog
        .constructors(type_id(&catalog, "Demo.Base"))
        .into_iter()
        .map(|id| {
            let mut text = String::new();
            catalog.member(id).write_signature(&mut text);
            text
        })
        .collect();
    assert_eq!(
        ctors,
        [
            "CONSTRUCTOR PROTECTED Base()",
            "CONSTRUCTOR Base(INPUT n AS INT64)"
        ]
    );
    assert!(catalog.ty(type_id(&catalog, "Demo.Base")).can_new());
    assert_eq!(built.report.count(Case::ConstructorsReflected), 3);
}

#[test]
fn the_flags_and_the_parameter_words_of_a_member_are_kept() {
    let mut world = World::new();
    let mut ty = loaded("Demo.Base", "class");
    set(&mut ty, "inherits", json!(OBJECT));
    let mut run = method(
        "Run",
        "VOID",
        vec![
            param("input", "a", "INT64"),
            param("input-output", "b", "CHARACTER"),
            param("output", "c", "DATASET-HANDLE"),
        ],
    );
    run["params"][0]["append"] = json!(true);
    run["params"][1]["bind"] = json!(true);
    run["params"][2]["by_reference"] = json!(true);
    for flag in ["static", "abstract", "final", "override"] {
        run[flag] = json!(true);
    }
    run["access"] = json!("protected");
    push(&mut ty, "methods", run);
    let mut tick = loaded("Demo.Tick", "class");
    set(&mut tick, "inherits", json!(OBJECT));
    push(
        &mut tick,
        "events",
        json!({
            "name": "Ticked", "access": "protected", "static": true, "abstract": false,
            "final": false, "override": false,
            "params": [param("input", "sender", OBJECT)]
        }),
    );
    push(
        &mut tick,
        "variables",
        json!({
            "name": "Count", "access": "protected", "static": true, "abstract": false,
            "final": false, "override": false, "type": "INTEGER"
        }),
    );
    world.add(ty, "Demo.Base-class.html");
    world.add(tick, "Demo.Tick-class.html");
    let built = world.built();
    let catalog = Catalog::decode(&built.bytes).expect("valid");
    let run = one_member_of(&catalog, "Demo.Base", "Run");
    let row = catalog.member(run);
    assert!(row.is_static() && row.is_abstract() && row.is_final() && row.is_override());
    assert_eq!(
        row.access(),
        oxabl_semantic::builtin::AccessModifier::Protected
    );
    let mut text = String::new();
    row.write_signature(&mut text);
    assert_eq!(
        text,
        "METHOD PROTECTED STATIC Run(INPUT a AS INT64 APPEND, INPUT-OUTPUT b AS CHARACTER BIND, \
         OUTPUT DATASET-HANDLE c BY-REFERENCE) AS VOID"
    );
    assert_eq!(
        signatures(&catalog, "Demo.Tick", "Ticked"),
        ["EVENT PROTECTED STATIC Ticked(INPUT sender AS Progress.Lang.Object)"]
    );
    assert_eq!(
        signatures(&catalog, "Demo.Tick", "Count"),
        ["VARIABLE PROTECTED STATIC Count AS INTEGER"]
    );
}

fn one_member_of(
    catalog: &Catalog<'_>,
    qualified: &str,
    name: &str,
) -> oxabl_semantic::builtin::BuiltinMemberId {
    let found = catalog.members_named(
        type_id(catalog, qualified),
        catalog.member_name(name).expect("a name"),
    );
    assert_eq!(found.len(), 1);
    found.into_iter().next().expect("a member")
}

#[test]
fn the_flags_of_a_type_are_kept() {
    let mut world = World::new();
    let mut sealed = loaded("Demo.Sealed", "class");
    set(&mut sealed, "inherits", json!(OBJECT));
    set(&mut sealed, "final", json!(true));
    push(&mut sealed, "constructors", constructor("public", vec![]));
    world.add(sealed, "Demo.Sealed-class.html");
    let mut shape = loaded("Demo.Shape", "class");
    set(&mut shape, "inherits", json!(OBJECT));
    set(&mut shape, "abstract", json!(true));
    push(&mut shape, "constructors", constructor("public", vec![]));
    world.add(shape, "Demo.Shape-class.html");
    let catalog_bytes = world.built().bytes;
    let catalog = Catalog::decode(&catalog_bytes).expect("valid");
    let sealed = catalog.ty(type_id(&catalog, "Demo.Sealed"));
    assert!(sealed.is_final() && !sealed.is_abstract() && sealed.can_new());
    let shape = catalog.ty(type_id(&catalog, "Demo.Shape"));
    assert!(shape.is_abstract() && !shape.is_final() && !shape.can_new());
}

#[test]
fn a_getter_or_setter_that_a_user_cannot_call_is_none() {
    let mut world = World::new();
    let mut ty = loaded("Demo.Base", "class");
    set(&mut ty, "inherits", json!(OBJECT));
    for (name, get, set_to) in [
        ("Open", "public", Some("public")),
        ("Inner", "public", Some("private")),
        ("Pack", "public", Some("package-protected")),
        ("Hidden", "public", Some("package-private")),
        ("Guarded", "protected", Some("protected")),
    ] {
        push(
            &mut ty,
            "properties",
            property(name, "INT64", Some(get), set_to),
        );
    }
    world.add(ty, "Demo.Base-class.html");
    let built = world.built();
    let catalog = Catalog::decode(&built.bytes).expect("valid");
    let base = type_id(&catalog, "Demo.Base");
    let access = |name: &str| {
        let id = catalog.member_name(name).expect("a name");
        let member = catalog
            .members_named(base, id)
            .into_iter()
            .next()
            .expect("a member");
        (
            catalog.member(member).getter(),
            catalog.member(member).setter(),
        )
    };
    use oxabl_semantic::builtin::AccessModifier::{Protected, Public};
    assert_eq!(access("Open"), (Some(Public), Some(Public)));
    assert_eq!(access("Inner"), (Some(Public), None));
    assert_eq!(access("Pack"), (Some(Public), Some(Protected)));
    assert_eq!(access("Hidden"), (Some(Public), None));
    assert_eq!(access("Guarded"), (Some(Protected), Some(Protected)));
    assert_eq!(built.report.count(Case::AccessorPrivateAsNone), 2);
    assert_eq!(
        built
            .report
            .count(Case::AccessorPackageProtectedAsProtected),
        1
    );
}

#[test]
fn an_enum_value_is_written_with_its_number() {
    let mut world = enum_world();
    let color = world.reflected_mut("Demo.Color");
    for (name, value) in [("Dark", 3), ("SHA-256", 2)] {
        push(color, "enum", json!({"name": name, "value": value}));
    }
    let built = world.built();
    let catalog = Catalog::decode(&built.bytes).expect("valid");
    let color = catalog.ty(type_id(&catalog, "Demo.Color"));
    let mut values: Vec<(String, i64)> = color
        .enum_values()
        .map(|(id, value)| (catalog.member(id).name().to_string(), value))
        .collect();
    values.sort();
    assert_eq!(
        values,
        [
            ("Dark".to_string(), 3),
            ("Red".to_string(), 1),
            ("SHA-256".to_string(), 2)
        ]
    );
    assert_eq!(built.report.count(Case::EnumValuesReflected), 3);
    assert_eq!(
        signatures(&catalog, "Demo.Color", "Red"),
        ["ENUM-VALUE STATIC Red"]
    );
}

fn enum_world() -> World {
    let mut world = World::new();
    let get_enum = |own: &str| {
        vec![
            {
                let mut row = method("GetEnum", own, vec![param("input", "name", "CHARACTER")]);
                row["static"] = json!(true);
                row
            },
            {
                let mut row = method("GetEnum", own, vec![param("input", "value", "INT64")]);
                row["static"] = json!(true);
                row
            },
        ]
    };
    let mut color = loaded("Demo.Color", "enum");
    set(&mut color, "inherits", json!(ENUM));
    for row in get_enum("Demo.Color") {
        push(&mut color, "methods", row);
    }
    push(&mut color, "enum", json!({"name": "Red", "value": 1}));
    world.add(color, "Demo.Color-enumeration.html");
    let mut perm = loaded("Demo.Perm", "enum");
    set(&mut perm, "inherits", json!(FLAGS_ENUM));
    set(&mut perm, "flags_enum", json!(true));
    for row in get_enum("Demo.Perm") {
        push(&mut perm, "methods", row);
    }
    for (name, arg) in [
        ("SetFlag", "flags"),
        ("UnsetFlag", "flags"),
        ("ToggleFlag", "flags"),
    ] {
        push(
            &mut perm,
            "methods",
            method(name, "Demo.Perm", vec![param("input", arg, "Demo.Perm")]),
        );
    }
    world.add(perm, "Demo.Perm-enumeration.html");
    world
}

#[test]
fn the_implicit_rows_of_the_enums_are_one_shared_set() {
    let built = enum_world().built();
    let catalog = Catalog::decode(&built.bytes).expect("valid");
    let get_enum = catalog.member_name("GetEnum").expect("a name");
    let shared: Vec<_> = catalog
        .tail_named(Tail::Enum, get_enum)
        .into_iter()
        .collect();
    assert_eq!(shared.len(), 2);
    let row = catalog.member(shared[0]);
    assert!(row.is_implicit() && row.is_static());
    let mut text = String::new();
    row.write_signature(&mut text);
    assert_eq!(
        text,
        "METHOD STATIC GetEnum(INPUT name AS CHARACTER) AS Self"
    );
    let set_flag = catalog.member_name("SetFlag").expect("a name");
    let flags: Vec<_> = catalog
        .tail_named(Tail::FlagsEnum, set_flag)
        .into_iter()
        .collect();
    assert_eq!(flags.len(), 1);
    let mut text = String::new();
    catalog.member(flags[0]).write_signature(&mut text);
    assert_eq!(text, "METHOD SetFlag(INPUT flags AS Self) AS Self");
    // The enums hold none of these rows, and the surface of an enum lists none.
    for enum_name in ["Demo.Color", "Demo.Perm"] {
        assert!(
            own_names(&catalog, enum_name)
                .iter()
                .all(|n| !n.ends_with("Enum") && !n.ends_with("Flag"))
        );
    }
    assert!(catalog.ty(type_id(&catalog, "Demo.Perm")).is_flags_enum());
    assert!(!catalog.ty(type_id(&catalog, "Demo.Color")).is_flags_enum());
    let report = &built.report;
    assert_eq!(report.count(Case::ImplicitRowsShared), 5);
    assert_eq!(report.count(Case::ImplicitRowsOfEnums), 2 + 5);
    assert_eq!(report.count(Case::ImplicitParamNameDiffers), 0);
}

#[test]
fn a_parameter_name_of_an_implicit_row_that_differs_is_counted() {
    let mut world = enum_world();
    let mut other = loaded("Demo.Other", "enum");
    set(&mut other, "inherits", json!(FLAGS_ENUM));
    set(&mut other, "flags_enum", json!(true));
    let perm = world.reflected_mut("Demo.Perm").clone();
    for row in perm["methods"].as_array().expect("methods") {
        let mut row = row.clone();
        let own = "Demo.Other";
        row["returns"] = if row["returns"] == "Demo.Perm" {
            json!(own)
        } else {
            row["returns"].clone()
        };
        for p in row["params"].as_array_mut().expect("params") {
            if p["type"] == "Demo.Perm" {
                p["type"] = json!(own);
                p["name"] = json!("flag");
            }
        }
        push(&mut other, "methods", row);
    }
    world.add(other, "Demo.Other-enumeration.html");
    let built = world.built();
    assert_eq!(built.report.count(Case::ImplicitParamNameDiffers), 1);
}

#[test]
fn an_enum_whose_implicit_rows_are_not_the_shared_rows_is_refused() {
    let mut world = enum_world();
    let color = world.reflected_mut("Demo.Color");
    color["methods"][0]["returns"] = json!("CHARACTER");
    let why = error_of(&world);
    assert!(why.contains("implicit rows"), "{why}");
    assert!(why.contains("Demo.Color"), "{why}");
    assert!(why.contains("Demo.Perm"), "{why}");
}

#[test]
fn the_only_enum_with_no_implicit_row_is_refused() {
    let mut world = World::new();
    let mut color = loaded("Demo.Color", "enum");
    set(&mut color, "inherits", json!(ENUM));
    world.add(color, "Demo.Color-enumeration.html");
    let why = error_of(&world);
    assert!(why.contains("implicit rows"), "{why}");
}

#[test]
fn a_documented_type_has_the_spelling_of_its_page() {
    let mut world = World::new();
    let mut ty = loaded("Demo.base", "class");
    set(&mut ty, "inherits", json!(OBJECT));
    world.add(ty, "Demo.Base-class.html");
    world.crawl.remove("Demo.base");
    world.crawl.insert(
        "Demo.Base".into(),
        world::page("class", "Demo.Base-class.html"),
    );
    let built = world.built();
    let catalog = Catalog::decode(&built.bytes).expect("valid");
    assert_eq!(
        catalog.ty(type_id(&catalog, "Demo.Base")).name(),
        "Demo.Base"
    );
    assert_eq!(built.report.count(Case::TypesSpelledByDocs), 1);
}

#[test]
fn an_enum_with_no_implicit_row_is_refused() {
    let mut world = enum_world();
    world.reflected_mut("Demo.Color")["methods"] = json!([]);
    let why = error_of(&world);
    assert!(why.contains("implicit rows"), "{why}");
}

#[test]
fn a_type_that_does_not_load_has_documentation_rows_only() {
    let mut world = World::new();
    world.add_not_loaded(
        "Demo.Ghost",
        json!({
            "kind": "class", "package": "Demo", "page": "Demo.Ghost-class.html",
            "inherits": "Progress.Lang.Object", "is_final": true, "is_abstract": true,
            "constructors": [
                {"name": "Ghost", "params": [{"name": "n", "type_name": "INTEGER"}]},
                {"name": "\"a.b, c.d\"", "params": []}
            ],
            "methods": [
                {"name": "Run", "return_type": "CLASS System.Enum", "is_static": true,
                 "params": [{"name": "x", "type_name": "buffer"}, {"type_name": "CHARACTER"}]},
                {"name": "file-name at line", "params": []}
            ],
            "properties": [{"name": "Size", "return_type": "The size of the data"}],
            "events": [{"name": "Done", "params": []}]
        }),
    );
    let built = world.built();
    let catalog = Catalog::decode(&built.bytes).expect("valid");
    let ghost = catalog.ty(type_id(&catalog, "Demo.Ghost"));
    assert!(ghost.is_documented() && !ghost.is_reflected() && !ghost.is_complete());
    assert!(ghost.is_final());
    assert_eq!(
        signatures(&catalog, "Demo.Ghost", "Run"),
        ["METHOD STATIC Run(BUFFER x, INPUT arg2 AS CHARACTER) AS System.Enum"]
    );
    assert_eq!(
        signatures(&catalog, "Demo.Ghost", "Size"),
        ["PROPERTY Size AS ?"]
    );
    let size = one_member_of(&catalog, "Demo.Ghost", "Size");
    assert_eq!(
        catalog.member(size).getter(),
        Some(oxabl_semantic::builtin::AccessModifier::Public)
    );
    assert_eq!(catalog.member(size).setter(), None);
    assert!(ghost.is_abstract());
    assert_eq!(signatures(&catalog, "Demo.Ghost", "Done"), ["EVENT Done()"]);
    for id in ghost.own_members() {
        assert!(catalog.member(id).is_docs_only());
    }
    assert_eq!(
        catalog.constructors(type_id(&catalog, "Demo.Ghost")).len(),
        1
    );
    let report = &built.report;
    assert_eq!(report.count(Case::TypesNotLoaded), 1);
    assert_eq!(report.count(Case::DocsOnlyNotLoaded), 4);
    assert_eq!(report.count(Case::DocsParamWithoutName), 1);
    assert_eq!(report.count(Case::CrawlNamesDropped), 2);
}

#[test]
fn a_crawl_name_that_is_no_abl_name_is_listed_and_never_written() {
    let mut world = World::new();
    world.add_not_loaded(
        "Demo.Ghost",
        json!({
            "kind": "class", "package": "Demo", "page": "Demo.Ghost-class.html",
            "methods": [{"name": "[ return-value = ] class-reference:Invoke", "params": []}]
        }),
    );
    let built = world.built();
    let text = built.report.text();
    assert!(
        text.contains("dropped-crawl-name Demo.Ghost method \"[ return-value ="),
        "{text}"
    );
    let catalog = Catalog::decode(&built.bytes).expect("valid");
    assert!(catalog.member_name("Invoke").is_none());
    assert!(own_names(&catalog, "Demo.Ghost").is_empty());
}

#[test]
fn a_long_crawl_name_is_cut_in_the_report() {
    let mut world = World::new();
    let long = format!("{} end", "text of a page ".repeat(20));
    world.add_not_loaded(
        "Demo.Ghost",
        json!({
            "kind": "class", "package": "Demo", "page": "Demo.Ghost-class.html",
            "methods": [{"name": long, "params": []}]
        }),
    );
    let text = world.built().report.text();
    let line = text
        .lines()
        .find(|line| line.starts_with("dropped-crawl-name "))
        .expect("a dropped name");
    assert!(line.len() < 120, "{line}");
    assert!(line.ends_with("\"..."), "{line}");
}

#[test]
fn a_type_that_no_page_documents_has_no_member_and_is_not_complete() {
    let mut world = World::new();
    world.add_undocumented("Demo.Closure", "class");
    let built = world.built();
    let catalog = Catalog::decode(&built.bytes).expect("valid");
    let closure = catalog.ty(type_id(&catalog, "Demo.Closure"));
    assert!(!closure.is_documented() && closure.is_reflected());
    assert!(!closure.is_complete());
    assert_eq!(closure.own_members().len(), 0);
    assert_eq!(built.report.count(Case::TypesNotDocumented), 1);
}

#[test]
fn a_type_that_lost_a_member_and_its_subtypes_are_not_complete() {
    let mut world = World::new();
    for (name, parent, complete) in [
        ("Demo.Fine", OBJECT, true),
        ("Demo.Lost", OBJECT, false),
        ("Demo.LostChild", "Demo.Lost", false),
    ] {
        let mut ty = loaded(name, "class");
        set(&mut ty, "inherits", json!(parent));
        set(&mut ty, "complete", json!(complete));
        world.add(ty, &format!("{name}.html"));
    }
    world.add_undocumented("Demo.Hidden", "class");
    set(
        world.reflected_mut("Demo.Hidden"),
        "inherits",
        json!("Demo.Lost"),
    );
    let built = world.built();
    let catalog = Catalog::decode(&built.bytes).expect("valid");
    let complete = |name: &str| catalog.ty(type_id(&catalog, name)).is_complete();
    assert!(complete("Demo.Fine"));
    assert!(complete(OBJECT));
    assert!(!complete("Demo.Lost"));
    assert!(!complete("Demo.LostChild"));
    let model = join(&world.reflected_text(), &world.crawl_text())
        .expect("joins")
        .model;
    let unwritten = |name: &str| {
        model
            .types
            .iter()
            .find(|ty| ty.name == name)
            .map(|ty| ty.unwritten_members)
    };
    // Only the type that no supertype explains is known to have lost a member.
    assert_eq!(unwritten("Demo.Lost"), Some(true));
    assert_eq!(unwritten("Demo.LostChild"), Some(false));
    // A type that no page documents has lost its members, whatever its supertype has.
    assert_eq!(unwritten("Demo.Hidden"), Some(true));
    assert_eq!(unwritten("Demo.Fine"), Some(false));
}

fn newer_docs_world() -> World {
    let mut world = World::new();
    let mut annot = loaded("Demo.Annot", "class");
    set(&mut annot, "inherits", json!(OBJECT));
    push(&mut annot, "methods", method("Real", "VOID", vec![]));
    world.add(annot, "Demo.Annot-class.html");
    world.crawl["Demo.Annot"] = json!({
        "kind": "class", "package": "Demo", "page": "Demo.Annot-class.html",
        "inherits": OBJECT,
        "methods": [
            {"name": "Real"},
            {"name": "ToString", "return_type": "CHARACTER"},
            {"name": "GetAnnotations", "return_type": "Demo.Annot EXTENT",
             "params": [{"name": "kind", "type_name": "CHARACTER"}]},
            {"name": "HasAnnotation", "return_type": "LOGICAL"},
            {"name": "not a name", "return_type": "LOGICAL"}
        ],
        "properties": [{"name": "Level", "return_type": "INT64"}]
    });
    let mut watch = loaded("Demo.IWatch", "interface");
    push(&mut watch, "methods", method("Watch", "VOID", vec![]));
    world.add(watch, "Demo.IWatch.html");
    let annot = world.reflected_mut("Demo.Annot");
    set(annot, "implements", json!(["Demo.IWatch"]));
    world.crawl["Demo.Annot"]["methods"]
        .as_array_mut()
        .expect("methods")
        .push(json!({"name": "Watch"}));
    let mut plain = loaded("Demo.Plain", "class");
    set(&mut plain, "inherits", json!(OBJECT));
    world.add(plain, "Demo.Plain.html");
    world.crawl["Demo.Plain"] = json!({
        "kind": "class", "package": "Demo", "page": "Demo.Plain.html",
        "inherits": OBJECT,
        "methods": [{"name": "PrivateAtRuntime", "return_type": "LOGICAL"}]
    });
    world
}

#[test]
fn documentation_newer_than_the_runtime_gives_rows_for_the_members_it_lacks() {
    let built = newer_docs_world().built();
    let catalog = Catalog::decode(&built.bytes).expect("valid");
    assert_eq!(
        signatures(&catalog, "Demo.Annot", "GetAnnotations"),
        ["METHOD GetAnnotations(INPUT kind AS CHARACTER) AS Demo.Annot EXTENT"]
    );
    assert_eq!(
        signatures(&catalog, "Demo.Annot", "Level"),
        ["PROPERTY Level AS INT64"]
    );
    let annot = type_id(&catalog, "Demo.Annot");
    let docs_only: Vec<String> = catalog
        .ty(annot)
        .own_members()
        .into_iter()
        .filter(|id| catalog.member(*id).is_docs_only())
        .map(|id| catalog.member(id).name().to_string())
        .collect();
    assert_eq!(docs_only, ["GetAnnotations", "HasAnnotation", "Level"]);
    assert!(!catalog.ty(annot).is_complete());
    let report = &built.report;
    assert_eq!(report.count(Case::DocsOnlyNewerDocs), 3);
    assert_eq!(report.count(Case::CrawlNamesDropped), 1);
    let rows: Vec<&str> = report.docs_only_rows().collect();
    assert!(rows.contains(&"member.docs-only-newer-docs Demo.Annot HasAnnotation"));
    assert!(
        report
            .text()
            .contains("\ndocs-only member.docs-only-newer-docs Demo.Annot HasAnnotation\n")
    );
}

#[test]
fn a_member_that_a_supertype_has_is_not_a_documentation_row() {
    let built = newer_docs_world().built();
    let catalog = Catalog::decode(&built.bytes).expect("valid");
    // The page lists `ToString`, which `Progress.Lang.Object` has.
    let annot = type_id(&catalog, "Demo.Annot");
    assert!(
        catalog
            .ty(annot)
            .own_members()
            .into_iter()
            .all(|id| catalog.member(id).name() != "ToString")
    );
}

#[test]
fn documentation_of_the_version_of_the_runtime_never_gives_a_row() {
    let built = newer_docs_world().built();
    let catalog = Catalog::decode(&built.bytes).expect("valid");
    let plain = type_id(&catalog, "Demo.Plain");
    assert_eq!(catalog.ty(plain).own_members().len(), 0);
    assert!(catalog.ty(plain).is_complete());
    assert!(catalog.member_name("PrivateAtRuntime").is_none());
    assert!(!built.report.text().contains("PrivateAtRuntime"));
}

#[test]
fn a_generic_instance_inside_an_argument_keeps_its_type_and_loses_its_arguments() {
    let mut world = World::new();
    let mut seq = loaded("Demo.Seq", "class");
    set(&mut seq, "inherits", json!(OBJECT));
    set(&mut seq, "type_params", json!(["T"]));
    push(
        &mut seq,
        "methods",
        method(
            "Items",
            "Demo.Seq<Demo.Seq<T>>",
            vec![param("input", "item", "T")],
        ),
    );
    push(
        &mut seq,
        "methods",
        method("Wrap", "Demo.Seq<T> EXTENT", vec![]),
    );
    world.add(seq, "Demo.SeqltTgt.html");
    let built = world.built();
    let catalog = Catalog::decode(&built.bytes).expect("valid");
    assert_eq!(
        signatures(&catalog, "Demo.Seq", "Items"),
        ["METHOD Items(INPUT item AS T) AS Demo.Seq<Demo.Seq>"]
    );
    assert_eq!(
        signatures(&catalog, "Demo.Seq", "Wrap"),
        ["METHOD Wrap() AS Demo.Seq<T> EXTENT"]
    );
    assert_eq!(built.report.count(Case::NestedArgumentReduced), 1);
    let seq = catalog.ty(type_id(&catalog, "Demo.Seq"));
    assert_eq!(seq.type_params().collect::<Vec<_>>(), ["T"]);
    let mut page = String::new();
    seq.write_page(&mut page);
    assert_eq!(page, "Demo.SeqltTgt.html");
}

#[test]
fn the_supertypes_of_a_page_are_checked_against_the_kind_of_the_type() {
    let mut world = World::new();
    world.add_not_loaded(
        "Demo.IGhost",
        json!({
            "kind": "interface", "package": "Demo", "page": "Demo.IGhost-interface.html",
            "inherits": OBJECT
        }),
    );
    world.add_not_loaded(
        "Demo.Net",
        json!({
            "kind": "class", "package": "Demo", "page": "Demo.Net-class.html",
            "inherits": "System.Windows.Forms.Form"
        }),
    );
    world.add_not_loaded(
        "Demo.Kid",
        json!({
            "kind": "class", "package": "Demo", "page": "Demo.Kid-class.html",
            "inherits": "Demo.IGhost", "implements": ["Demo.IGhost", "Demo.IGhost", "Demo.Net"]
        }),
    );
    let built = world.built();
    let catalog = Catalog::decode(&built.bytes).expect("valid");
    let ghost = catalog.ty(type_id(&catalog, "Demo.IGhost"));
    assert_eq!(
        ghost.interfaces().len(),
        0,
        "an interface does not extend a class"
    );
    let kid = catalog.ty(type_id(&catalog, "Demo.Kid"));
    assert_eq!(kid.parent(), None, "an interface is not a parent");
    assert_eq!(
        kid.interfaces().collect::<Vec<_>>(),
        [type_id(&catalog, "Demo.IGhost")]
    );
    let net = catalog.ty(type_id(&catalog, "Demo.Net"));
    assert_eq!(net.parent(), None);
    let model = join(&world.reflected_text(), &world.crawl_text())
        .expect("joins")
        .model;
    let external = |name: &str| {
        model
            .types
            .iter()
            .find(|ty| ty.name == name)
            .map(|ty| ty.external_supertype)
    };
    assert_eq!(external("Demo.Net"), Some(true));
    assert_eq!(external("Demo.Kid"), Some(false));
    let report = &built.report;
    assert_eq!(report.count(Case::CrawlSupertypeNotValid), 3);
    assert_eq!(report.count(Case::CrawlSupertypeOutside), 1);
}

/// A change of the world that the join must refuse.
type Change = fn(&mut World);

#[test]
fn the_join_refuses_what_it_cannot_say_exactly() {
    let refused: [(&str, Change); 11] = [
        ("a class that no type of the catalog has", |w| {
            let ty = w.reflected_mut(OBJECT);
            push(ty, "methods", method("Peek", "Demo.Missing", vec![]));
        }),
        ("a word that no primitive has", |w| {
            let ty = w.reflected_mut(OBJECT);
            push(ty, "methods", method("Peek", "UNSIGNED-NIBBLE", vec![]));
        }),
        ("a page of another suffix", |w| {
            w.crawl["Progress.Lang.Object"]["page"] =
                json!("Progress.Lang.Object-enumerations.html");
        }),
        ("a page of another name", |w| {
            w.crawl["Progress.Lang.Object"]["page"] = json!("Progress.Lang.Thing-class.html");
        }),
        ("a documented type with no page", |w| {
            w.crawl.remove("Progress.Lang.Object");
        }),
        ("a page of a type that the catalog does not have", |w| {
            w.crawl
                .insert("Demo.Extra".into(), world::page("class", "Demo.Extra.html"));
        }),
        ("type parameters that differ from the page", |w| {
            let ty = w.reflected_mut(OBJECT);
            ty["type_params"] = json!(["T"]);
        }),
        ("an access that is neither public nor protected", |w| {
            let ty = w.reflected_mut(OBJECT);
            let mut row = method("Peek", "VOID", vec![]);
            row["access"] = json!("private");
            push(ty, "methods", row);
        }),
        ("a type that does not load and has no page", |w| {
            w.reflected.push(world::not_loaded("Demo.Gone"));
        }),
        (
            "a type that a page documents and the catalog calls undocumented",
            |w| {
                w.reflected_mut(OBJECT)["documented"] = json!(false);
            },
        ),
        ("a parameter mode that is unknown", |w| {
            let ty = w.reflected_mut(OBJECT);
            push(
                ty,
                "methods",
                method("Peek", "VOID", vec![param("sideways", "x", "INT64")]),
            );
        }),
    ];
    for (what, change) in refused {
        let mut world = World::new();
        change(&mut world);
        assert!(world.build().is_err(), "{what}");
    }
}

#[test]
fn the_join_refuses_a_file_it_does_not_read() {
    let world = World::new();
    let crawl = world.crawl_text();
    let reflected: Value = serde_json::from_str(&world.reflected_text()).expect("json");
    let mut wrong_format = reflected.clone();
    wrong_format["format"] = json!(2);
    assert!(build(&wrong_format.to_string(), &crawl).is_err());
    let mut unknown_key = reflected.clone();
    unknown_key["types"][0]["hidden"] = json!([]);
    assert!(build(&unknown_key.to_string(), &crawl).is_err());
    let mut other_release = reflected;
    other_release["proversion"] = json!("13.1");
    assert!(build(&other_release.to_string(), &crawl).is_err());
    assert!(build("{", &crawl).is_err());
}

#[test]
fn the_same_files_give_the_same_bytes_whatever_the_order_of_the_types() {
    let world = enum_world();
    let first = world.built().bytes;
    let mut reversed = enum_world();
    reversed.reflected.reverse();
    assert_eq!(first, reversed.built().bytes);
}

#[test]
fn every_case_of_the_join_has_a_count_in_the_report() {
    let text = enum_world().built().report.text();
    for case in Case::ALL {
        assert!(
            text.contains(&format!("count {} ", case.label())),
            "{}",
            case.label()
        );
    }
}

#[test]
fn the_kind_of_a_row_is_kept() {
    let mut world = enum_world();
    let color = world.reflected_mut("Demo.Color");
    push(
        color,
        "variables",
        json!({
            "name": "Count", "access": "protected", "static": false, "abstract": false,
            "final": false, "override": false, "type": "INTEGER"
        }),
    );
    let built = world.built();
    let catalog = Catalog::decode(&built.bytes).expect("valid");
    let id = catalog.member_name("Count").expect("a name");
    let found = catalog
        .members_named(type_id(&catalog, "Demo.Color"), id)
        .into_iter()
        .next()
        .expect("a row");
    assert_eq!(catalog.member(found).kind(), BuiltinMemberKind::Variable);
}

fn net_type(name: &str, kind: &str, superclass: &str) -> Value {
    let mut ty = loaded(name, kind);
    set(&mut ty, "inherits", json!(superclass));
    set(&mut ty, "complete", json!(false));
    ty
}

#[test]
fn a_reflected_type_with_a_net_supertype_keeps_its_rows_and_is_not_complete() {
    let mut world = World::new();
    let mut ty = net_type("Demo.Net", "class", "System.Windows.Forms.Form");
    set(&mut ty, "implements", json!(["System.IDisposable"]));
    push(
        &mut ty,
        "methods",
        method(
            "Show",
            "System.Type",
            vec![
                param("input", "sizes", "System.Int32 EXTENT"),
                param("input", "ratio", "DOUBLE"),
            ],
        ),
    );
    world.add(ty, "Demo.Net-class.html");
    let mut kid = loaded("Demo.Kid", "class");
    set(&mut kid, "inherits", json!("Demo.Net"));
    set(&mut kid, "complete", json!(false));
    world.add(kid, "Demo.Kid-class.html");
    let built = world.built();
    let catalog = Catalog::decode(&built.bytes).expect("valid");
    let net = catalog.ty(type_id(&catalog, "Demo.Net"));
    assert!(net.is_reflected() && !net.is_complete());
    assert!(net.has_outside_supertype());
    assert_eq!(net.parent(), None);
    assert_eq!(net.interfaces().len(), 0);
    let kid = catalog.ty(type_id(&catalog, "Demo.Kid"));
    assert!(!kid.is_complete() && !kid.has_outside_supertype());
    assert_eq!(
        signatures(&catalog, "Demo.Net", "Show"),
        ["METHOD Show(INPUT sizes AS System.Int32 EXTENT, INPUT ratio AS DOUBLE) AS System.Type"]
    );
}

#[test]
fn an_enum_of_dotnet_needs_no_implicit_row() {
    let mut world = enum_world();
    let ty = net_type("Demo.Kind", "enum", "System.Enum");
    world.add(ty, "Demo.Kind-enumeration.html");
    let built = world.built();
    let catalog = Catalog::decode(&built.bytes).expect("valid");
    assert!(!catalog.ty(type_id(&catalog, "Demo.Kind")).is_complete());
}

#[test]
fn the_source_of_a_type_is_one_of_the_sources_of_the_file() {
    let mut world = World::new();
    let mut ty = loaded("Demo.Gui", "class");
    set(&mut ty, "inherits", json!(OBJECT));
    set(&mut ty, "source", json!("windows-gui"));
    world.add(ty, "Demo.Gui-class.html");
    world.add_not_loaded(
        "Demo.Gone",
        json!({"kind": "class", "package": "Demo", "page": "Demo.Gone-class.html"}),
    );
    set(
        world.reflected_mut("Demo.Gone"),
        "tried",
        json!(["windows-gui"]),
    );
    let mut file: Value = serde_json::from_str(&world.reflected_text()).expect("JSON");
    let undeclared = build(&file.to_string(), &world.crawl_text());
    let why = undeclared.err().expect("an undeclared source").to_string();
    assert!(why.contains("`windows-gui`"), "{why}");
    file["sources"] = json!({"windows-gui": {"openedge": "12.8", "proversion": "12.8"}});
    let built = build(&file.to_string(), &world.crawl_text()).expect("joins");
    assert_eq!(built.report.count(Case::TypesOfAnotherSource), 1);
}
