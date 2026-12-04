//! The reader against a real assembly. Opt in: every test is `#[ignore]` and
//! fails, never skips, without `OXABL_DOTNET_TEST_DIR`, a directory of real
//! managed assemblies such as `/usr/share/dotnet/shared/Microsoft.NETCore.App/<v>`.

use std::path::PathBuf;

use oxabl_dotnet::{DotnetMemberKind, DotnetTypeKind, generate_catalog_with_report, read_assembly};

fn real_dir() -> PathBuf {
    match std::env::var_os("OXABL_DOTNET_TEST_DIR") {
        Some(dir) => PathBuf::from(dir),
        None => panic!("set OXABL_DOTNET_TEST_DIR to a directory of real .NET assemblies"),
    }
}

#[test]
#[ignore = "needs OXABL_DOTNET_TEST_DIR"]
fn reads_system_collections() {
    let bytes = std::fs::read(real_dir().join("System.Collections.dll")).unwrap();
    let assembly = read_assembly(&bytes).unwrap();
    assert_eq!(assembly.name, "System.Collections");
    let sorted_set = assembly
        .types
        .iter()
        .find(|t| t.name == "System.Collections.Generic.SortedSet")
        .expect("SortedSet is public in System.Collections");
    assert_eq!(sorted_set.kind, DotnetTypeKind::Class);
    assert_eq!(sorted_set.type_params, vec!["T".to_string()]);
    assert!(
        sorted_set
            .members
            .iter()
            .any(|m| m.name == "Add" && m.kind == DotnetMemberKind::Method)
    );
    assert!(
        sorted_set
            .members
            .iter()
            .any(|m| m.kind == DotnetMemberKind::Constructor)
    );
    assert!(
        sorted_set
            .members
            .iter()
            .any(|m| m.name == "Count" && m.kind == DotnetMemberKind::Property)
    );
}

#[test]
#[ignore = "needs OXABL_DOTNET_TEST_DIR"]
fn reads_the_core_library() {
    let report = generate_catalog_with_report(None, &[real_dir()]).unwrap();
    eprintln!(
        "types: {}, skipped: {}",
        report.catalog.types().len(),
        report.skipped.len()
    );
    let string = report
        .catalog
        .find_type("System.String")
        .expect("System.String");
    assert!(
        string
            .members
            .iter()
            .any(|m| m.name == "IsNullOrEmpty" && m.is_static)
    );
    let hierarchy = report
        .catalog
        .members_of_hierarchy("System.Text.StringBuilder")
        .unwrap();
    assert!(hierarchy.members.iter().any(|m| m.member.name == "Append"));
    assert!(
        hierarchy
            .members
            .iter()
            .any(|m| m.member.name == "ToString")
    );
    assert!(hierarchy.complete);
}
