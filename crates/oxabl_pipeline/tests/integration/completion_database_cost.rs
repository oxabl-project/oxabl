//! The cost of spelling table names with two databases: one replay of the
//! bindings for a request, and a spelling only for the items of the answer.

use std::path::{Path, PathBuf};
use std::sync::Arc;

use oxabl_common::FileId;
use oxabl_pipeline::completion::{
    CompletionBase, CompletionList, CompletionRequest, FreshListing, ItemKind, REPLAYED, SPELLED,
    complete,
};
use oxabl_pipeline::{LintPipeline, PipelineConfig};
use oxabl_schema::{DatabaseFile, DatabaseFiles, Schema, SchemaLoader};
use oxabl_style::KeywordCase;
use oxabl_workspace::InMemoryFileSystem;

/// Two databases, `dba` and `dbb`, that each have the tables `T001` to
/// `T<count>`.
fn schema(count: usize) -> Schema {
    let df: String = (1..=count)
        .map(|n| format!("ADD TABLE \"T{n:03}\"\nADD FIELD \"f\" OF \"T{n:03}\" AS integer\n"))
        .collect();
    let mut fs = InMemoryFileSystem::new();
    let databases: Vec<DatabaseFiles> = ["dba", "dbb"]
        .into_iter()
        .zip([FileId::new(1), FileId::new(2)])
        .map(|(name, id)| {
            let path = PathBuf::from(format!("/{name}.df"));
            fs.insert(path.clone(), df.clone());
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

/// The answer at the `|` of `marked`, and how often the request spelled a
/// table name and replayed the bindings.
fn counted(tables: usize, label: &str, marked: &str) -> (CompletionList, usize, usize) {
    let at = marked.find('|').expect("a cursor");
    let text = marked.replacen('|', "", 1);
    let fs = InMemoryFileSystem::new();
    let config = PipelineConfig {
        schema: schema(tables),
        schema_loaded: true,
        ..PipelineConfig::default()
    };
    let path = Path::new("/ws/main.p");
    let run = LintPipeline::new(&config, &fs).with_define_record(true);
    let handle = run.with_file(path);
    let expansion = handle.expand(&text);
    let model = Arc::new(handle.navigation_model(&expansion).expect("preprocesses"));
    let none = |_| None;
    let navigation = handle
        .navigation_with(&expansion, model, &none)
        .expect("preprocesses");
    let base = CompletionBase {
        navigation: &navigation,
        text: &text,
        fragment: false,
        stale: false,
        tokens: None,
        classes: None,
        callees: None,
    };
    let request = CompletionRequest {
        text: &text,
        offset: at as u32,
        path,
        keyword_case: KeywordCase::Uppercase,
        snippets: true,
        call_arguments: Default::default(),
        trigger: None,
        config: &config,
        listing: &FreshListing(&fs),
        classes: None,
        relations: None,
    };
    let list = oxabl_common::test_tally::within(
        || label.to_string(),
        || complete(&request, Some(&base)).expect("a list"),
    );
    let counts = oxabl_common::test_tally::counts().expect("a test build counts");
    let of = |wanted: &str| {
        counts
            .iter()
            .filter(|(l, event, _)| l == label && *event == wanted)
            .map(|(_, _, n)| *n)
            .sum()
    };
    let (spelled, replayed) = (of(SPELLED), of(REPLAYED));
    (list, spelled, replayed)
}

fn table_items(list: &CompletionList) -> Vec<(&str, &str)> {
    list.items
        .iter()
        .filter(|item| item.kind == ItemKind::Struct)
        .map(|item| (item.label.as_str(), item.insert.as_str()))
        .collect()
}

/// More tables than the choice of the `find` snippet takes, and a word that
/// two of them match.
#[test]
fn a_statement_start_replays_once_and_spells_the_items_of_the_answer() {
    let (list, spelled, replayed) = counted(40, "database-cost-word", "T007|");
    let mut items = table_items(&list);
    items.sort_unstable();
    assert_eq!(items, [("T007", "dba.T007"), ("T007", "dbb.T007")]);
    assert_eq!(replayed, 1, "one place of the cursor");
    assert_eq!(spelled, items.len());
}

/// More tables than the limit of a list.
#[test]
fn only_the_items_that_the_limit_keeps_are_spelled() {
    let (list, spelled, replayed) = counted(150, "database-cost-limit", "|");
    assert!(list.incomplete, "the list is cut");
    let items = table_items(&list);
    assert!(
        items.iter().all(|(_, insert)| insert.contains(".T")),
        "{items:?}"
    );
    assert_eq!(replayed, 1);
    assert_eq!(spelled, items.len());
}

/// Few enough tables for the choice of the `find` and `foreach` snippets:
/// each table is spelled once for the choice and once for its item.
#[test]
fn the_snippets_share_one_choice_of_the_tables() {
    let (list, spelled, replayed) = counted(10, "database-cost-choice", "|");
    let items = table_items(&list);
    assert_eq!(items.len(), 20);
    assert_eq!(replayed, 1);
    assert_eq!(spelled, 40, "20 tables in the choice and 20 items");
    let find = list
        .items
        .iter()
        .find(|item| item.kind == ItemKind::Snippet && item.label == "find")
        .expect("the find snippet");
    assert!(find.insert.contains("dba.T001"), "{}", find.insert);
}
