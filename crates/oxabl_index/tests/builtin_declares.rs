//! `builtin_declares` matches a method of a workspace class against the
//! methods of a built-in type by name and by parameter list (number, mode,
//! type, extent; never the parameter names).

use std::path::PathBuf;

use oxabl_index::hierarchy::{
    BuiltinDeclared, Declaring, RecordNames, builtin_declares, methods_named,
};
use oxabl_index::{BatchIndex, IncludeContext, index_file};
use oxabl_preprocessor::PreprocessorConfig;
use oxabl_semantic::builtin::Catalog;
use oxabl_semantic::{IndexName, IndexedFileId, MemberDescriptor};
use oxabl_workspace::InMemoryFileSystem;

/// What `builtin_declares` gives for the methods named `method` of the class
/// that `source` declares, asked of the built-in type `ty`.
fn declared(ty: &str, source: &str, method: &str) -> Option<BuiltinDeclared> {
    declared_with(ty, source, method, &[])
}

/// [`declared`], with other files under `/src`.
fn declared_with(
    ty: &str,
    source: &str,
    method: &str,
    files: &[(&str, &str)],
) -> Option<BuiltinDeclared> {
    let predefined = PreprocessorConfig::default();
    let facts = index_file(
        IndexedFileId::new(1),
        source,
        &IncludeContext::in_file(&predefined),
    );
    let class = facts.classes.first().expect("the fixture declares a class");
    let wanted: Vec<&MemberDescriptor> = methods_named(&class.members, &IndexName::new(method));
    assert!(!wanted.is_empty(), "no method {method}");
    let mut fs = InMemoryFileSystem::new();
    for (path, text) in files {
        fs.insert(PathBuf::from(path), *text);
    }
    let paths = [PathBuf::from("/src")];
    let index = BatchIndex::new(&fs, &paths);
    let records = RecordNames::default();
    let within = Declaring::new(&class.descriptor.imports, &index, &records);
    builtin_declares(ty, &wanted, &within)
}

/// The declaring type of each match, with whether it is certain.
fn owners(found: &BuiltinDeclared) -> Vec<(String, bool)> {
    let catalog = Catalog::shipped();
    found
        .found
        .iter()
        .map(|m| {
            let member = catalog.member(m.member);
            (catalog.ty(member.owner()).name().to_owned(), m.certain)
        })
        .collect()
}

fn class_with(method: &str) -> String {
    format!("CLASS app.Fixture:\n    {method}\n    END METHOD.\nEND CLASS.\n")
}

#[test]
fn a_method_with_the_name_and_the_parameters_of_a_built_in_method_matches() {
    let found = declared(
        "Progress.Lang.Object",
        &class_with("METHOD PUBLIC OVERRIDE CHARACTER ToString():"),
        "ToString",
    )
    .expect("the type is in the table");
    assert_eq!(
        owners(&found),
        [("Progress.Lang.Object".to_owned(), true)],
        "{found:?}"
    );
    assert!(found.complete);
}

#[test]
fn a_method_of_a_type_above_matches_with_the_declaring_type() {
    // `GetMessage` is declared on `ProError`, and on the interface `Error`.
    let found = declared(
        "Progress.Lang.AppError",
        &class_with("METHOD PUBLIC OVERRIDE CHARACTER GetMessage(INPUT n AS INTEGER):"),
        "GetMessage",
    )
    .expect("the type is in the table");
    let owners = owners(&found);
    assert!(
        owners.contains(&("Progress.Lang.ProError".to_owned(), true)),
        "{owners:?}"
    );
}

#[test]
fn the_parameter_names_do_not_count() {
    let a = declared(
        "Progress.Lang.AppError",
        &class_with("METHOD PUBLIC CHARACTER GetMessage(INPUT whatever AS INTEGER):"),
        "GetMessage",
    )
    .unwrap();
    let b = declared(
        "Progress.Lang.AppError",
        &class_with("METHOD PUBLIC CHARACTER GetMessage(INPUT index AS INTEGER):"),
        "GetMessage",
    )
    .unwrap();
    assert_eq!(a, b);
    assert!(!a.found.is_empty());
}

#[test]
fn a_method_whose_parameters_differ_is_an_overload_and_matches_nothing() {
    let name = "METHOD PUBLIC CHARACTER GetMessage";
    for params in [
        // The type.
        "(INPUT n AS CHARACTER)",
        // The mode.
        "(OUTPUT n AS INTEGER)",
        // The number.
        "(INPUT n AS INTEGER, INPUT m AS INTEGER)",
        "()",
        // The extent.
        "(INPUT n AS INTEGER EXTENT)",
    ] {
        let found = declared(
            "Progress.Lang.AppError",
            &class_with(&format!("{name}{params}:")),
            "GetMessage",
        )
        .unwrap();
        assert!(found.found.is_empty(), "{params}: {found:?}");
        assert!(found.complete, "{params}");
    }
}

#[test]
fn a_class_type_is_compared_by_the_class_it_names() {
    // `Equals` takes a `Progress.Lang.Object`, however the file spells it.
    for spelling in ["Progress.Lang.Object", "Object"] {
        let source = format!(
            "USING Progress.Lang.*.\nCLASS app.Fixture:\n    \
             METHOD PUBLIC OVERRIDE LOGICAL Equals(INPUT o AS {spelling}):\n    END METHOD.\n\
             END CLASS.\n"
        );
        let found = declared("Progress.Lang.Object", &source, "Equals").unwrap();
        assert_eq!(
            owners(&found),
            [("Progress.Lang.Object".to_owned(), true)],
            "{spelling}"
        );
    }
    // Another built-in class, and a class of the workspace, are other types.
    let files = [("/src/app/Other.cls", "CLASS app.Other:\nEND CLASS.\n")];
    for other in ["Progress.Lang.Error", "app.Other"] {
        let source = class_with(&format!(
            "METHOD PUBLIC LOGICAL Equals(INPUT o AS {other}):"
        ));
        let found = declared_with("Progress.Lang.Object", &source, "Equals", &files).unwrap();
        assert!(found.found.is_empty(), "{other}: {found:?}");
    }
}

#[test]
fn a_class_that_resolves_nowhere_is_not_compared() {
    let source = class_with("METHOD PUBLIC LOGICAL Equals(INPUT o AS app.Gone):");
    let found = declared("Progress.Lang.Object", &source, "Equals").unwrap();
    assert_eq!(owners(&found), [("Progress.Lang.Object".to_owned(), false)]);
}

#[test]
fn a_static_method_and_a_name_the_type_does_not_declare_match_nothing() {
    let found = declared(
        "Progress.Lang.Object",
        &class_with("METHOD PUBLIC STATIC CHARACTER ToString():"),
        "ToString",
    )
    .unwrap();
    assert!(found.found.is_empty(), "{found:?}");
    let found = declared(
        "Progress.Lang.AppError",
        &class_with("METHOD PUBLIC CHARACTER NoSuchMethodInTheTable():"),
        "NoSuchMethodInTheTable",
    )
    .unwrap();
    assert!(found.found.is_empty() && found.complete, "{found:?}");
}

#[test]
fn an_interface_has_no_object_method_and_a_class_has() {
    let source = class_with("METHOD PUBLIC OVERRIDE CHARACTER ToString():");
    let interface = declared("Progress.Lang.Error", &source, "ToString").unwrap();
    assert!(interface.found.is_empty(), "{interface:?}");
    let class = declared("Progress.Lang.AppError", &source, "ToString").unwrap();
    assert_eq!(owners(&class), [("Progress.Lang.Object".to_owned(), true)]);
}

#[test]
fn the_nearest_class_that_declares_the_method_is_the_only_class_match() {
    // `OpenEdge.Core.String` declares `Equals(Object)` itself.
    let found = declared(
        "OpenEdge.Core.String",
        &class_with("METHOD PUBLIC OVERRIDE LOGICAL Equals(INPUT o AS Progress.Lang.Object):"),
        "Equals",
    )
    .unwrap();
    assert_eq!(
        owners(&found),
        [("OpenEdge.Core.String".to_owned(), true)],
        "{found:?}"
    );
}

#[test]
fn a_parameter_oxabl_cannot_compare_makes_the_match_not_certain() {
    let found = declared(
        "Progress.Lang.AppError",
        &class_with("METHOD PUBLIC CHARACTER GetMessage(INPUT n LIKE Customer.CustNum):"),
        "GetMessage",
    )
    .unwrap();
    let owners = owners(&found);
    assert!(
        !owners.is_empty() && owners.iter().all(|(_, certain)| !certain),
        "{owners:?}"
    );
}

#[test]
fn a_type_the_table_marks_not_complete_says_so() {
    let found = declared(
        "OpenEdge.Core.String",
        &class_with("METHOD PUBLIC CHARACTER NoSuchMethodInTheTable():"),
        "NoSuchMethodInTheTable",
    )
    .unwrap();
    assert!(!found.complete);
}

#[test]
fn a_type_the_table_does_not_know_gives_no_answer() {
    let found = declared(
        "No.Such.Type",
        &class_with("METHOD PUBLIC CHARACTER ToString():"),
        "ToString",
    );
    assert!(found.is_none());
}

#[test]
fn a_type_with_a_static_equals_still_matches_the_equals_of_the_object_once() {
    // `OpenEdge.Core.Assert` has static `Equals` overloads: its surface holds the
    // `Equals(Object)` row of `Progress.Lang.Object`, and the shared tail has it too.
    let found = declared(
        "OpenEdge.Core.Assert",
        &class_with("METHOD PUBLIC OVERRIDE LOGICAL Equals(INPUT other AS Progress.Lang.Object):"),
        "Equals",
    )
    .expect("the type is in the table");
    assert_eq!(
        owners(&found),
        [("Progress.Lang.Object".to_owned(), true)],
        "{found:?}"
    );
}
