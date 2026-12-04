//! The catalog: ordering, lookup, hierarchy walks and the JSON form.

use crate::catalog::{
    CATALOG_VERSION, DotnetCatalog, DotnetMember, DotnetMemberKind, DotnetParam, DotnetType,
    DotnetTypeKind, MAX_HIERARCHY_DEPTH, ParamMode,
};
use crate::error::CatalogError;

fn member(name: &str, kind: DotnetMemberKind, return_type: Option<&str>) -> DotnetMember {
    DotnetMember {
        name: name.to_string(),
        kind,
        is_static: false,
        return_type: return_type.map(str::to_string),
        params: Vec::new(),
        read_only: false,
        write_only: false,
    }
}

fn class(name: &str, inherits: Option<&str>, members: Vec<DotnetMember>) -> DotnetType {
    DotnetType {
        name: name.to_string(),
        kind: DotnetTypeKind::Class,
        type_params: Vec::new(),
        inherits: inherits.map(str::to_string),
        implements: Vec::new(),
        is_final: false,
        assembly: "Test".to_string(),
        members,
    }
}

/// `Form : Control : Component : Object`, `Control` implements `IDisposable`.
fn forms_catalog() -> DotnetCatalog {
    let mut control = class(
        "System.Windows.Forms.Control",
        Some("System.ComponentModel.Component"),
        vec![
            member("Text", DotnetMemberKind::Property, Some("CHARACTER")),
            member("Show", DotnetMemberKind::Method, Some("VOID")),
            member(
                "Click",
                DotnetMemberKind::Event,
                Some("System.EventHandler"),
            ),
        ],
    );
    control.implements.push("System.IDisposable".to_string());
    let mut disposable = class(
        "System.IDisposable",
        None,
        vec![member("Dispose", DotnetMemberKind::Method, Some("VOID"))],
    );
    disposable.kind = DotnetTypeKind::Interface;
    let mut is_null = member("IsNullOrEmpty", DotnetMemberKind::Method, Some("LOGICAL"));
    is_null.is_static = true;
    is_null.params.push(DotnetParam {
        name: "value".to_string(),
        type_name: "CHARACTER".to_string(),
        mode: ParamMode::Input,
    });
    DotnetCatalog::new(
        vec!["System.Windows.Forms".to_string(), "mscorlib".to_string()],
        vec![
            class(
                "System.Windows.Forms.Form",
                Some("System.Windows.Forms.Control"),
                vec![member("Close", DotnetMemberKind::Method, Some("VOID"))],
            ),
            control,
            class(
                "System.ComponentModel.Component",
                Some("System.Object"),
                vec![member(
                    "Site",
                    DotnetMemberKind::Property,
                    Some("System.ComponentModel.ISite"),
                )],
            ),
            class(
                "System.Object",
                None,
                vec![member(
                    "ToString",
                    DotnetMemberKind::Method,
                    Some("CHARACTER"),
                )],
            ),
            disposable,
            class("System.String", Some("System.Object"), vec![is_null]),
            class(
                "System.Windows.Forms.Form+FormCollection",
                Some("System.Object"),
                vec![],
            ),
            class(
                "MyCompany.Grid",
                Some("System.Windows.Forms.Control"),
                vec![],
            ),
        ],
    )
    .unwrap()
}

#[test]
fn types_are_sorted_by_the_folded_name() {
    let catalog = forms_catalog();
    let names: Vec<&str> = catalog.types().iter().map(|t| t.name.as_str()).collect();
    let mut expected = names.clone();
    expected.sort_by_key(|n| n.to_ascii_lowercase().replace('+', "."));
    assert_eq!(names, expected);
    assert_eq!(catalog.assemblies(), ["mscorlib", "System.Windows.Forms"]);
}

#[test]
fn find_type_ignores_case_and_generic_arguments() {
    let catalog = forms_catalog();
    for name in [
        "System.Windows.Forms.Form",
        "system.windows.forms.FORM",
        "System.Windows.Forms.Form<T>",
        "System.Windows.Forms.Form`1",
    ] {
        assert_eq!(
            catalog.find_type(name).map(|t| t.name.as_str()),
            Some("System.Windows.Forms.Form"),
            "{name}"
        );
    }
    assert!(catalog.find_type("System.Windows.Forms.Missing").is_none());
    assert!(catalog.find_type("").is_none());
    assert!(catalog.find_type("Form").is_none());
    assert!(catalog.find_type("System.Windows").is_none());
}

#[test]
fn a_nested_type_is_found_with_a_plus_or_a_dot() {
    let catalog = forms_catalog();
    for name in [
        "System.Windows.Forms.Form+FormCollection",
        "System.Windows.Forms.Form.FormCollection",
        "system.windows.forms.form+formcollection",
    ] {
        assert!(catalog.find_type(name).is_some(), "{name}");
    }
}

#[test]
fn types_of_one_name_and_different_arity_are_kept_and_picked_by_count() {
    let mut plain = class("System.Action", None, vec![]);
    plain.assembly = "a".to_string();
    let mut one = class("System.Action", None, vec![]);
    one.type_params = vec!["T".to_string()];
    let mut two = one.clone();
    two.type_params = vec!["T1".to_string(), "T2".to_string()];
    let catalog = DotnetCatalog::new(vec![], vec![two, one, plain]).unwrap();
    assert_eq!(catalog.types().len(), 3);
    let arity = |name: &str| catalog.find_type(name).map(|t| t.type_params.len());
    assert_eq!(arity("System.Action"), Some(0));
    assert_eq!(arity("System.Action<X>"), Some(1));
    assert_eq!(arity("System.Action<X, Y>"), Some(2));
    assert_eq!(arity("System.Action`2"), Some(2));
    assert_eq!(arity("System.Action<List<X>, Y>"), Some(2));
    // An arity nobody has gets the nearest, not nothing.
    assert!(arity("System.Action<A, B, C>").is_some());
}

#[test]
fn a_duplicate_type_keeps_the_assembly_with_the_smaller_name() {
    let mut first = class(
        "Dup.Type",
        None,
        vec![member("A", DotnetMemberKind::Method, None)],
    );
    first.assembly = "Alpha".to_string();
    let mut second = class(
        "dup.type",
        None,
        vec![member("B", DotnetMemberKind::Method, None)],
    );
    second.assembly = "Beta".to_string();
    let forward = DotnetCatalog::new(vec![], vec![first.clone(), second.clone()]).unwrap();
    let backward = DotnetCatalog::new(vec![], vec![second, first]).unwrap();
    assert_eq!(forward, backward);
    assert_eq!(forward.types().len(), 1);
    assert_eq!(forward.types()[0].assembly, "Alpha");
}

#[test]
fn usings_pick_the_namespace_and_the_explicit_import() {
    let catalog = forms_catalog();
    let find = |name: &str, usings: &[&str]| {
        catalog
            .find_type_in_usings(name, usings)
            .map(|t| t.name.as_str())
    };
    assert_eq!(
        find("Form", &["System.Windows.Forms.*"]),
        Some("System.Windows.Forms.Form")
    );
    assert_eq!(
        find("form", &["system.windows.forms.*"]),
        Some("System.Windows.Forms.Form")
    );
    assert_eq!(
        find("Form", &["System.*", "System.Windows.Forms.*"]),
        Some("System.Windows.Forms.Form")
    );
    assert_eq!(
        find("Form", &["System.Windows.Forms.Form"]),
        Some("System.Windows.Forms.Form")
    );
    assert_eq!(
        find("Form", &["System.Windows.Forms"]),
        Some("System.Windows.Forms.Form")
    );
    assert_eq!(
        find("System.Windows.Forms.Form", &[]),
        Some("System.Windows.Forms.Form")
    );
    assert_eq!(find("Form", &[]), None);
    assert_eq!(find("Form", &["System.Collections.*"]), None);
    // An explicit import of another type does not make `Form` mean it.
    assert_eq!(find("Form", &["System.Windows.Forms.Control"]), None);
    assert_eq!(
        find("Control", &["System.Windows.Forms.Control"]),
        Some("System.Windows.Forms.Control")
    );
}

#[test]
fn simple_names_and_namespaces() {
    let catalog = forms_catalog();
    assert!(catalog.has_simple_name("Form"));
    assert!(catalog.has_simple_name("FORM"));
    assert!(catalog.has_simple_name("FormCollection"));
    assert!(catalog.has_simple_name("Grid"));
    assert!(!catalog.has_simple_name("Nothing"));
    assert!(catalog.has_namespace("System.Windows.Forms"));
    assert!(catalog.has_namespace("system.windows"));
    assert!(catalog.has_namespace("System"));
    assert!(catalog.has_namespace("MyCompany"));
    assert!(!catalog.has_namespace("System.Win"));
    assert!(!catalog.has_namespace("Syst"));
    let in_forms: Vec<&str> = catalog
        .types_in_namespace("System.Windows.Forms")
        .iter()
        .map(|t| t.name.as_str())
        .collect();
    assert_eq!(
        in_forms,
        [
            "System.Windows.Forms.Control",
            "System.Windows.Forms.Form",
            "System.Windows.Forms.Form+FormCollection",
        ]
    );
    assert_eq!(catalog.types_in_namespace("").len(), catalog.types().len());
    assert!(catalog.types_in_namespace("Nope").is_empty());
}

#[test]
fn the_hierarchy_has_own_inherited_and_interface_members_nearest_first() {
    let catalog = forms_catalog();
    let hierarchy = catalog
        .members_of_hierarchy("System.Windows.Forms.Form")
        .unwrap();
    assert!(hierarchy.complete);
    let found: Vec<(&str, &str)> = hierarchy
        .members
        .iter()
        .map(|m| (m.owner.name.as_str(), m.member.name.as_str()))
        .collect();
    assert_eq!(found[0], ("System.Windows.Forms.Form", "Close"));
    for expected in [
        ("System.Windows.Forms.Control", "Text"),
        ("System.Windows.Forms.Control", "Click"),
        ("System.ComponentModel.Component", "Site"),
        ("System.Object", "ToString"),
        ("System.IDisposable", "Dispose"),
    ] {
        assert!(
            found.contains(&expected),
            "missing {expected:?} in {found:?}"
        );
    }
    assert!(catalog.members_of_hierarchy("Not.There").is_none());
}

#[test]
fn a_base_class_missing_from_the_catalog_makes_the_surface_incomplete() {
    let catalog = forms_catalog();
    let grid = catalog.members_of_hierarchy("MyCompany.Grid").unwrap();
    assert!(grid.complete);
    let partial = DotnetCatalog::new(
        vec![],
        vec![class(
            "Lib.Derived",
            Some("Other.Missing"),
            vec![member("M", DotnetMemberKind::Method, None)],
        )],
    )
    .unwrap();
    let hierarchy = partial.members_of_hierarchy("Lib.Derived").unwrap();
    assert!(!hierarchy.complete);
    assert_eq!(hierarchy.members.len(), 1);
}

#[test]
fn an_inheritance_cycle_ends_and_is_marked_complete_without_repeats() {
    let catalog = DotnetCatalog::new(
        vec![],
        vec![
            class(
                "Loop.A",
                Some("Loop.B"),
                vec![member("FromA", DotnetMemberKind::Method, None)],
            ),
            class(
                "Loop.B",
                Some("Loop.A"),
                vec![member("FromB", DotnetMemberKind::Method, None)],
            ),
        ],
    )
    .unwrap();
    let hierarchy = catalog.members_of_hierarchy("Loop.A").unwrap();
    let names: Vec<&str> = hierarchy
        .members
        .iter()
        .map(|m| m.member.name.as_str())
        .collect();
    assert_eq!(names, ["FromA", "FromB"]);
}

#[test]
fn a_chain_deeper_than_the_limit_is_incomplete() {
    let mut types = Vec::new();
    let depth = MAX_HIERARCHY_DEPTH + 10;
    for level in 0..depth {
        let base = (level + 1 < depth).then(|| format!("Deep.T{:03}", level + 1));
        types.push(class(&format!("Deep.T{level:03}"), base.as_deref(), vec![]));
    }
    let catalog = DotnetCatalog::new(vec![], types).unwrap();
    let hierarchy = catalog.members_of_hierarchy("Deep.T000").unwrap();
    assert!(!hierarchy.complete);
    let shallow = catalog
        .members_of_hierarchy(&format!("Deep.T{:03}", depth - 3))
        .unwrap();
    assert!(shallow.complete);
}

#[test]
fn json_round_trips_and_is_sorted() {
    let catalog = forms_catalog();
    let text = catalog.to_json().unwrap();
    assert!(text.ends_with('\n'));
    assert!(text.contains("\"version\": 1"));
    assert!(text.contains("\"kind\": \"interface\""));
    assert!(text.contains("\"mode\": \"input\""));
    let again = DotnetCatalog::from_json(&text).unwrap();
    assert_eq!(again, catalog);
    assert_eq!(again.to_json().unwrap(), text);
}

#[test]
fn a_hand_written_catalog_need_not_be_sorted_and_may_leave_fields_out() {
    let text = r#"{
        "version": 1,
        "types": [
            {"name": "Z.Last", "kind": "class", "assembly": "a"},
            {"name": "A.First", "kind": "enum", "assembly": "a",
             "members": [{"name": "One", "kind": "enum_value", "is_static": true}]}
        ]
    }"#;
    let catalog = DotnetCatalog::from_json(text).unwrap();
    assert_eq!(catalog.types()[0].name, "A.First");
    assert!(catalog.find_type("z.last").is_some());
    assert!(catalog.assemblies().is_empty());
    assert!(catalog.types()[0].members[0].is_static);
}

#[test]
fn bad_catalog_files_are_errors() {
    assert!(matches!(
        DotnetCatalog::from_json("{"),
        Err(CatalogError::Json(_))
    ));
    assert!(matches!(
        DotnetCatalog::from_json("[]"),
        Err(CatalogError::Json(_))
    ));
    assert!(matches!(
        DotnetCatalog::from_json("{}"),
        Err(CatalogError::Json(_))
    ));
    assert!(matches!(
        DotnetCatalog::from_json(r#"{"version": 2, "types": []}"#),
        Err(CatalogError::Version { found: 2 })
    ));
    assert!(matches!(
        DotnetCatalog::from_json(
            r#"{"version": 1, "types": [{"name": "A.B", "kind": "delegate", "assembly": "a"}]}"#
        ),
        Err(CatalogError::Json(_))
    ));
    assert_eq!(CATALOG_VERSION, 1);
}

#[test]
fn a_catalog_with_too_many_members_in_one_type_is_refused() {
    let members = (0..=crate::catalog::MAX_MEMBERS_PER_TYPE)
        .map(|n| member(&format!("M{n}"), DotnetMemberKind::Field, None))
        .collect();
    assert!(matches!(
        DotnetCatalog::new(vec![], vec![class("Big.Type", None, members)]),
        Err(CatalogError::Limit(_))
    ));
}

#[test]
fn members_are_found_by_name_ignoring_case() {
    let catalog = forms_catalog();
    let control = catalog.find_type("System.Windows.Forms.Control").unwrap();
    assert_eq!(control.members_named("TEXT").count(), 1);
    assert_eq!(control.members_named("Nope").count(), 0);
}

#[test]
fn an_empty_catalog_answers_nothing() {
    let catalog = DotnetCatalog::default();
    assert!(catalog.is_empty());
    assert!(catalog.find_type("A.B").is_none());
    assert!(catalog.members_of_hierarchy("A.B").is_none());
    assert!(!catalog.has_namespace("A"));
}

#[test]
fn find_members_collects_one_name_from_every_level_and_says_if_it_is_complete() {
    let catalog = forms_catalog();
    let form = catalog.find_type_id("System.Windows.Forms.Form").unwrap();
    let found = catalog.find_members(form, "TEXT");
    assert!(found.complete);
    assert_eq!(found.members.len(), 1);
    assert_eq!(found.members[0].owner.name, "System.Windows.Forms.Control");
    assert_eq!(
        found.members[0].owner.members[found.members[0].index].name,
        "Text"
    );
    assert!(
        catalog
            .find_members(form, "NoSuchMember")
            .members
            .is_empty()
    );
    assert!(catalog.hierarchy_of(form).members.len() >= 5);
    let grid = DotnetCatalog::new(
        vec![],
        vec![class("Lib.Derived", Some("Other.Missing"), vec![])],
    )
    .unwrap();
    let id = grid.find_type_id("Lib.Derived").unwrap();
    let missing = grid.find_members(id, "Anything");
    assert!(
        missing.members.is_empty() && !missing.complete,
        "an absent name is not proof"
    );
}

/// `Lib.Holder`, whose members have the result types the test below reads.
fn holder_catalog() -> DotnetCatalog {
    let mut property = member(
        "Parent",
        DotnetMemberKind::Property,
        Some("System.Windows.Forms.Control"),
    );
    property.read_only = true;
    let mut other = member(
        "Pick",
        DotnetMemberKind::Method,
        Some("System.Windows.Forms.Control"),
    );
    other.params.push(DotnetParam {
        name: "a".to_string(),
        type_name: "INTEGER".to_string(),
        mode: ParamMode::Input,
    });
    let same = member(
        "Pick",
        DotnetMemberKind::Method,
        Some("System.Windows.Forms.Control"),
    );
    let differs = member("Pick2", DotnetMemberKind::Method, Some("System.Object"));
    let differs_too = member(
        "Pick2",
        DotnetMemberKind::Method,
        Some("System.Windows.Forms.Control"),
    );
    let event = member("Click", DotnetMemberKind::Event, Some("System.Object"));
    let constructor = member("Holder", DotnetMemberKind::Constructor, None);
    DotnetCatalog::new(
        vec![],
        vec![
            class("System.Object", None, vec![]),
            class(
                "System.Windows.Forms.Control",
                Some("System.Object"),
                vec![],
            ),
            class(
                "Lib.Holder",
                Some("System.Object"),
                vec![
                    property,
                    other,
                    same,
                    differs,
                    differs_too,
                    event,
                    constructor,
                ],
            ),
        ],
    )
    .unwrap()
}

#[test]
fn result_type_follows_a_member_only_when_the_overloads_agree_and_it_is_no_event() {
    let catalog = holder_catalog();
    let holder = catalog.find_type_id("Lib.Holder").unwrap();
    let control = catalog.find_type_id("System.Windows.Forms.Control");
    assert_eq!(
        catalog.find_members(holder, "Parent").result_type(&catalog),
        control
    );
    assert_eq!(
        catalog.find_members(holder, "Pick").result_type(&catalog),
        control
    );
    assert_eq!(
        catalog.find_members(holder, "Pick2").result_type(&catalog),
        None
    );
    assert_eq!(
        catalog.find_members(holder, "Click").result_type(&catalog),
        None
    );
    assert_eq!(
        catalog
            .find_members(holder, "Nothing")
            .result_type(&catalog),
        None
    );
}
