//! A schema of two or more databases: a name that two of them give is still a
//! schema name (`docs/design/multi-database.md`, "The model").

use std::path::{Path, PathBuf};
use std::sync::Arc;

use oxabl_common::FileId;
use oxabl_lint::{SchemaObject, SchemaUses};
use oxabl_pipeline::relations::{RelationOverrides, Relations};
use oxabl_pipeline::schema_valexp::check_valexp;
use oxabl_pipeline::usage::{UsageIndex, UsageUses};
use oxabl_pipeline::{LintPipeline, PipelineConfig, ReferenceMemo, ReverseGraph, Subject};
use oxabl_schema::{DatabaseFile, DatabaseFiles, Schema, SchemaLoader, fold_atom};
use oxabl_workspace::InMemoryFileSystem;

use crate::usage_multi_database::usage;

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

/// `dba` has `acct`, `wza`, `wzb` and `order`; `dbb` has `acct`, `wzc` and
/// `order-line`. Both have the sequence `seqab`.
fn graph_schema() -> Schema {
    let tables = |names: &[&str]| -> String {
        let tables: String = names
            .iter()
            .map(|name| {
                format!("ADD TABLE \"{name}\"\n\nADD FIELD \"k\" OF \"{name}\" AS integer\n\n")
            })
            .collect();
        format!("{tables}ADD SEQUENCE \"seqab\"\n\n")
    };
    let mut fs = InMemoryFileSystem::new();
    let databases: Vec<DatabaseFiles> = [
        ("dba", tables(&["acct", "wza", "wzb", "order"])),
        ("dbb", tables(&["acct", "wzc", "order-line"])),
    ]
    .into_iter()
    .zip([FileId::new(1), FileId::new(2)])
    .map(|((name, text), id)| {
        let path = PathBuf::from(format!("/{name}.df"));
        fs.insert(path.clone(), text);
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

/// The graph of `programs`, each a name and its text, against [`graph_schema`].
fn graph_of(programs: &[(&str, &str)]) -> ReverseGraph {
    let mut fs = InMemoryFileSystem::new();
    let files: Vec<PathBuf> = programs
        .iter()
        .map(|(name, text)| {
            let path = PathBuf::from(format!("/proj/{name}"));
            fs.insert(path.clone(), *text);
            path
        })
        .collect();
    let config = PipelineConfig {
        schema: graph_schema(),
        schema_loaded: true,
        include_paths: vec![PathBuf::from("/proj")],
        ..PipelineConfig::default()
    };
    let pipeline = LintPipeline::new(&config, &fs).with_known_files(&files);
    ReverseGraph::build(&pipeline, &files)
}

/// The names of the files that depend on `subject`, and the kinds of their
/// edges.
fn found(graph: &ReverseGraph, subject: &Subject) -> Vec<String> {
    graph
        .dependents(subject)
        .all()
        .iter()
        .map(|row| {
            let name = row.file.file_name().unwrap().to_string_lossy();
            format!("{name} {}", row.kind.as_str())
        })
        .collect()
}

// `dba` has two tables that `wz` abbreviates, so `wz` is `dbb.wzc` today. A
// drop of `dba.wzb` makes it ambiguous, though no edge of the file names it.
#[test]
fn a_table_has_the_files_that_a_change_of_its_name_can_reach() {
    let graph = graph_of(&[
        (
            "wz.p",
            "FIND FIRST wz.
",
        ),
        (
            "dbb.p",
            "FIND FIRST dbb.wz.
",
        ),
        (
            "other.p",
            "FIND FIRST dba.acct.
",
        ),
    ]);
    assert_eq!(
        found(&graph, &Subject::table("dbb.wzc")),
        ["dbb.p schema_table", "wz.p schema_table"]
    );
    assert_eq!(
        found(&graph, &Subject::table("dba.wzb")),
        ["wz.p schema_table"]
    );
    assert_eq!(
        graph.rebuild_set(&Subject::table("dba.wzb")),
        [PathBuf::from("/proj/wz.p")]
    );
}

#[test]
fn an_exact_name_is_no_abbreviation_of_a_longer_one() {
    let graph = graph_of(&[("order.p", "FIND FIRST order.\n")]);
    assert_eq!(
        found(&graph, &Subject::table("dbb.order-line")),
        Vec::<String>::new()
    );
    assert_eq!(
        found(&graph, &Subject::table("dba.order")),
        ["order.p schema_table"]
    );
}

#[test]
fn a_sequence_has_the_files_of_its_lookup_keys() {
    let graph = graph_of(&[
        ("new.p", "MESSAGE NEXT-VALUE(seqnew).\n"),
        ("any.p", "MESSAGE NEXT-VALUE(seqab).\n"),
        ("dba.p", "MESSAGE NEXT-VALUE(seqab, dba).\n"),
    ]);
    let files = |name: &str| -> Vec<PathBuf> {
        graph
            .sequence_dependents(name)
            .files()
            .into_iter()
            .map(Path::to_path_buf)
            .collect()
    };
    let any = PathBuf::from("/proj/any.p");
    let dba = PathBuf::from("/proj/dba.p");
    assert_eq!(files("dbb.seqab"), std::slice::from_ref(&any));
    assert_eq!(files("dba.seqab"), [any, dba]);
    // A sequence that no database has yet: only the key of the name knows.
    assert_eq!(files("dbb.seqnew"), [PathBuf::from("/proj/new.p")]);
}

#[test]
fn a_file_cut_at_the_operand_cap_depends_on_every_table() {
    let columns = "dba.order.k ".repeat(oxabl_schema::OPERANDS_MAX);
    let cut = format!("DISPLAY 1 WITH FRAME f {columns}dbb.acct.k.\n");
    let graph = graph_of(&[("cut.p", &cut)]);
    assert_eq!(
        found(&graph, &Subject::table("dbb.acct")),
        ["cut.p schema_table"]
    );
    assert_eq!(
        found(&graph, &Subject::table("dbb.wzc")),
        ["cut.p schema_table"]
    );
    let hidden: Vec<bool> = graph.degraded().iter().map(|f| f.can_hide_uses()).collect();
    assert_eq!(hidden, [true]);
}

#[test]
fn a_sequence_is_used_where_the_graph_has_an_edge_of_its_database() {
    let graph = graph_of(&[
        ("a.p", "DISPLAY NEXT-VALUE(seqab, dba).\n"),
        ("b.p", "DISPLAY NEXT-VALUE(seqab, dbb).\n"),
    ]);
    let schema = graph_schema();
    let index = UsageIndex::build(Vec::new(), Vec::new());
    let read = |_: &Path| None;
    let uses = UsageUses::new(&index, &schema, Path::new("/proj"), &read).with_graph(&graph);
    let used = |database: Option<&str>, name| {
        let object = [SchemaObject::Sequence(name)];
        let found = uses.object_uses(database, &object, 10).pop().flatten();
        found.map(|(places, _)| places)
    };
    assert_eq!(used(None, "dbb.seqab"), Some(vec!["b.p".to_string()]));
    // A `.df` document names its sequences with no database.
    assert_eq!(used(Some("dba"), "seqab"), Some(vec!["a.p".to_string()]));
    // Two databases hold the name, and no database holds the other.
    assert_eq!(used(None, "seqab"), None);
    assert_eq!(used(None, "xx.seqab"), None);
}

#[test]
fn a_drop_marks_a_sequence_name_that_two_databases_hold() {
    let source = "DISPLAY NEXT-VALUE(seqab, dba).\nDISPLAY NEXT-VALUE(seqab).\n";
    let graph = graph_of(&[("a.p", source)]);
    let schema = graph_schema();
    let index = UsageIndex::build(vec![Arc::new(usage(&schema, source))], Vec::new());
    let text = Arc::<str>::from(source);
    let read = |_: &Path| Some(Arc::clone(&text));
    let uses = UsageUses::new(&index, &schema, Path::new("/proj"), &read).with_graph(&graph);
    let object = [SchemaObject::Sequence("seqab")];
    let found = uses.object_uses(Some("dba"), &object, 10).pop().flatten();
    let (places, count) = found.expect("the sequence is known");
    assert_eq!(places, ["a.p:1", "a.p:2 (not certain)"]);
    assert_eq!(count, 2);
}

/// The graph lists a file as a user of each sequence an ambiguous name may be.
#[test]
fn a_drop_marks_a_file_that_only_has_an_ambiguous_sequence_name() {
    let source = "DISPLAY NEXT-VALUE(seqab).\n";
    let graph = graph_of(&[("a.p", source)]);
    let schema = graph_schema();
    let index = UsageIndex::build(vec![Arc::new(usage(&schema, source))], Vec::new());
    let text = Arc::<str>::from(source);
    let read = |_: &Path| Some(Arc::clone(&text));
    let uses = UsageUses::new(&index, &schema, Path::new("/proj"), &read).with_graph(&graph);
    let object = [SchemaObject::Sequence("seqab")];
    let found = uses.object_uses(Some("dba"), &object, 10).pop().flatten();
    let (places, _) = found.expect("the sequence is known");
    assert_eq!(places, ["a.p:1 (not certain)"]);
}

/// `acct` is in both databases with the unique key `k`, and `wza` of `dba` has
/// the field.
#[test]
fn two_copies_of_a_table_are_no_name_match() {
    let keyed = |name: &str| {
        format!(
            "ADD TABLE \"{name}\"\n\nADD FIELD \"k\" OF \"{name}\" AS integer\n\n\
             ADD INDEX \"k\" ON \"{name}\"\n  UNIQUE\n  PRIMARY\n  INDEX-FIELD \"k\" ASCENDING\n\n"
        )
    };
    let dba = format!(
        "{}ADD TABLE \"wza\"\n\nADD FIELD \"k\" OF \"wza\" AS integer\n\n",
        keyed("acct")
    );
    let mut fs = InMemoryFileSystem::new();
    let databases: Vec<DatabaseFiles> = [("dba", dba), ("dbb", keyed("acct"))]
        .into_iter()
        .zip([FileId::new(1), FileId::new(2)])
        .map(|((name, text), id)| {
            let path = PathBuf::from(format!("/{name}.df"));
            fs.insert(path.clone(), text);
            DatabaseFiles {
                name: name.to_string(),
                files: vec![DatabaseFile { id, path }],
            }
        })
        .collect();
    let (schema, diagnostics) = SchemaLoader::load_databases(&databases, &[], &fs);
    assert!(diagnostics.is_empty(), "{diagnostics:?}");

    let relations = Relations::infer(&schema, std::iter::empty(), &RelationOverrides::default());
    let mut found: Vec<(&str, &str)> = relations
        .all()
        .iter()
        .map(|r| (r.from.as_str(), r.to.as_str()))
        .collect();
    found.sort_unstable();
    assert_eq!(found, [("dba.wza", "dba.acct"), ("dba.wza", "dbb.acct")]);
}
