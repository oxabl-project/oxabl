//! `generate_catalog`: assemblies.xml plus assembly files to a catalog.

use std::fs;
use std::path::{Path, PathBuf};

use crate::catalog::DotnetCatalog;
use crate::error::CatalogError;
use crate::generate::{generate_catalog, generate_catalog_with_report};
use crate::synth::{AssemblySpec, MethodSpec, SigType, TypeSpec, build};

use super::sample_bytes;

fn write(path: &Path, bytes: &[u8]) {
    fs::create_dir_all(path.parent().unwrap()).unwrap();
    fs::write(path, bytes).unwrap();
}

fn library(name: &str, namespace: &str, class: &str) -> Vec<u8> {
    build(&AssemblySpec::new(
        name,
        vec![
            TypeSpec::class(namespace, class).with_method(MethodSpec::new(
                "Go",
                SigType::Void,
                vec![],
            )),
        ],
    ))
    .bytes
}

const XML: &str = r#"<?xml version="1.0" encoding="UTF-8" standalone="no"?>
<references>
  <assembly name="Demo.Controls, Version=1.0.0.0, Culture=neutral, PublicKeyToken=null"/>
  <assembly name="Other.Lib"/>
  <assembly name="Not.Installed"/>
</references>
"#;

#[test]
fn the_references_of_an_xml_file_are_read_from_its_directory_and_the_extra_directories() {
    let dir = tempfile::tempdir().unwrap();
    let project = dir.path().join("project");
    let extra = dir.path().join("extra");
    write(&project.join("assemblies.xml"), XML.as_bytes());
    write(&project.join("demo.controls.DLL"), &sample_bytes());
    write(
        &extra.join("Other.Lib.dll"),
        &library("Other.Lib", "Other", "Thing"),
    );
    write(
        &extra.join("Unlisted.dll"),
        &library("Unlisted", "Unlisted", "Thing"),
    );

    let report = generate_catalog_with_report(
        Some(&project.join("assemblies.xml")),
        std::slice::from_ref(&extra),
    )
    .unwrap();
    assert_eq!(report.missing, ["Not.Installed"]);
    assert!(report.skipped.is_empty());
    assert_eq!(report.catalog.assemblies(), ["Demo.Controls", "Other.Lib"]);
    assert!(report.catalog.find_type("Demo.UI.Widget").is_some());
    assert!(report.catalog.find_type("Other.Thing").is_some());
    // Only what the xml names is read.
    assert!(report.catalog.find_type("Unlisted.Thing").is_none());
}

#[test]
fn with_no_xml_every_dll_below_the_directories_is_read() {
    let dir = tempfile::tempdir().unwrap();
    write(&dir.path().join("a/One.dll"), &library("One", "One", "A"));
    write(
        &dir.path().join("a/deep/er/Two.dll"),
        &library("Two", "Two", "B"),
    );
    write(&dir.path().join("a/readme.txt"), b"not an assembly");
    let catalog = generate_catalog(None, &[dir.path().to_path_buf()]).unwrap();
    assert_eq!(catalog.assemblies(), ["One", "Two"]);
    assert!(catalog.find_type("One.A").is_some() && catalog.find_type("Two.B").is_some());
}

#[test]
fn native_and_damaged_files_are_skipped_with_a_reason() {
    let dir = tempfile::tempdir().unwrap();
    write(&dir.path().join("Good.dll"), &library("Good", "Good", "G"));
    write(
        &dir.path().join("native.dll"),
        b"MZ\x90\x00 this is not managed",
    );
    write(&dir.path().join("empty.dll"), b"");
    let mut truncated = library("Cut", "Cut", "C");
    truncated.truncate(600);
    write(&dir.path().join("cut.dll"), &truncated);
    let report = generate_catalog_with_report(None, &[dir.path().to_path_buf()]).unwrap();
    assert_eq!(report.catalog.assemblies(), ["Good"]);
    let mut skipped: Vec<String> = report
        .skipped
        .iter()
        .map(|s| s.path.file_name().unwrap().to_string_lossy().into_owned())
        .collect();
    skipped.sort();
    assert_eq!(skipped, ["cut.dll", "empty.dll", "native.dll"]);
    assert!(report.skipped.iter().all(|s| !s.reason.is_empty()));
}

#[test]
fn the_result_does_not_depend_on_the_order_of_the_directories() {
    let dir = tempfile::tempdir().unwrap();
    let one = dir.path().join("one");
    let two = dir.path().join("two");
    // The same type from two assemblies: the smaller assembly name stays.
    write(&one.join("Zeta.dll"), &library("Zeta", "Shared", "Type"));
    write(&two.join("Alpha.dll"), &library("Alpha", "Shared", "Type"));
    let forward = generate_catalog(None, &[one.clone(), two.clone()]).unwrap();
    let backward = generate_catalog(None, &[two, one]).unwrap();
    assert_eq!(forward, backward);
    assert_eq!(forward.find_type("Shared.Type").unwrap().assembly, "Alpha");
    assert_eq!(forward.to_json().unwrap(), backward.to_json().unwrap());
}

#[test]
fn a_missing_or_bad_xml_file_is_an_error() {
    let dir = tempfile::tempdir().unwrap();
    assert!(matches!(
        generate_catalog(Some(&dir.path().join("none.xml")), &[]),
        Err(CatalogError::Io { .. })
    ));
    write(&dir.path().join("bad.xml"), b"<nope/>");
    assert!(matches!(
        generate_catalog(Some(&dir.path().join("bad.xml")), &[]),
        Err(CatalogError::Xml(_))
    ));
}

#[test]
fn no_inputs_give_an_empty_catalog() {
    let catalog = generate_catalog(None, &[]).unwrap();
    assert_eq!(catalog, DotnetCatalog::default());
    let absent: PathBuf = PathBuf::from("/nonexistent-oxabl-dotnet-dir");
    assert!(generate_catalog(None, &[absent]).unwrap().is_empty());
}

#[cfg(unix)]
#[test]
fn a_symbolic_link_loop_does_not_hold_the_walk() {
    let dir = tempfile::tempdir().unwrap();
    write(&dir.path().join("Real.dll"), &library("Real", "Real", "R"));
    std::os::unix::fs::symlink(dir.path(), dir.path().join("loop")).unwrap();
    let catalog = generate_catalog(None, &[dir.path().to_path_buf()]).unwrap();
    assert_eq!(catalog.assemblies(), ["Real"]);
}

#[test]
fn a_catalog_file_round_trips_through_the_disk() {
    let dir = tempfile::tempdir().unwrap();
    write(&dir.path().join("Demo.dll"), &sample_bytes());
    let catalog = generate_catalog(None, &[dir.path().to_path_buf()]).unwrap();
    let path = dir.path().join("catalog.json");
    fs::write(&path, catalog.to_json().unwrap()).unwrap();
    assert_eq!(DotnetCatalog::from_path(&path).unwrap(), catalog);
    assert!(matches!(
        DotnetCatalog::from_path(&dir.path().join("missing.json")),
        Err(CatalogError::Io { .. })
    ));
}
