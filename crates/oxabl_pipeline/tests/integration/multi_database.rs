//! A schema of two or more databases: a name that two of them give is still a
//! schema name (`docs/design/multi-database.md`, "The model").

use std::path::{Path, PathBuf};

use oxabl_common::FileId;
use oxabl_pipeline::schema_valexp::check_valexp;
use oxabl_pipeline::{LintPipeline, PipelineConfig, ReferenceMemo};
use oxabl_schema::{DatabaseFile, DatabaseFiles, Schema, SchemaLoader, fold_atom};
use oxabl_workspace::InMemoryFileSystem;

const DF: &str = "ADD TABLE \"Customer\"\nADD FIELD \"CustNum\" OF \"Customer\" AS integer\n\
                  ADD TABLE \"Other\"\nADD FIELD \"x\" OF \"Other\" AS integer\n";

/// Two databases, `dba` and `dbb`, that each have `Customer` and `Other`.
fn two_databases() -> Schema {
    let mut fs = InMemoryFileSystem::new();
    let databases: Vec<DatabaseFiles> = ["dba", "dbb"]
        .into_iter()
        .zip([FileId::new(1), FileId::new(2)])
        .map(|(name, id)| {
            let path = PathBuf::from(format!("/{name}.df"));
            fs.insert(path.clone(), DF.to_string());
            DatabaseFiles {
                name: name.to_string(),
                files: vec![DatabaseFile { id, path }],
            }
        })
        .collect();
    let (schema, diagnostics) = SchemaLoader::load_databases(&databases, &[], &fs);
    assert!(diagnostics.is_empty(), "{diagnostics:?}");
    schema
}

#[test]
fn a_valexp_may_name_a_table_of_two_databases() {
    let schema = two_databases();
    let id = schema.tables_named(&fold_atom("Customer"))[0];
    let table = schema.get_by_id(id).expect("Customer");
    assert_eq!(check_valexp(&schema, table, "AVAILABLE Other"), []);
    assert_eq!(check_valexp(&schema, table, "AVAILABLE Gone").len(), 1);
}

/// The reasons against renaming the variable of a one-variable program.
fn reasons_against(new_name: &str) -> String {
    const SOURCE: &str = "DEFINE VARIABLE iNum AS INTEGER NO-UNDO.\niNum = 1.\n";
    let file = Path::new("/proj/a.p");
    let mut fs = InMemoryFileSystem::new();
    fs.insert(file.to_path_buf(), SOURCE);
    let config = PipelineConfig {
        schema: two_databases(),
        schema_loaded: true,
        ..PipelineConfig::default()
    };
    let run = LintPipeline::new(&config, &fs);
    let handle = run.with_file(file);
    let expansion = handle.expand(SOURCE);
    let file_of = |_| None;
    let navigation = handle
        .navigation(&expansion, &file_of)
        .expect("the program preprocesses");
    let at = u32::try_from(SOURCE.find("iNum =").expect("the use")).expect("a short text");
    let subject = navigation.rename_subject(file, at).expect("a variable");
    let found = navigation.rename_references(&subject, new_name, &mut ReferenceMemo::default());
    format!("{:?}", found.gaps)
}

#[test]
fn a_variable_may_not_take_the_name_of_a_table_of_two_databases() {
    let reasons = reasons_against("Customer");
    assert!(reasons.contains("name of a database table"), "{reasons}");
    let reasons = reasons_against("iTotal");
    assert!(!reasons.contains("database"), "{reasons}");
}
