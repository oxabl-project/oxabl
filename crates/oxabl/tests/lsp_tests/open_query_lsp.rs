//! Navigation and rename inside `OPEN QUERY`, through the real `oxabl lsp` and
//! its daemon: a variable and a buffer named in the statement answer as they do
//! in any other statement.
//!
//! `DEFINE QUERY` is not modelled, so a buffer that it names refuses a rename.
//! The source has none.

use crate::session;

use std::path::{Path, PathBuf};

use serde_json::{Value, json};
use session::{Session, file_uri};

const SOURCE: &str = "DEFINE TEMP-TABLE tt NO-UNDO\n\
    \x20   FIELD nm AS CHARACTER.\n\
    DEFINE BUFFER bItem FOR tt.\n\
    DEFINE VARIABLE cFind AS CHARACTER NO-UNDO.\n\
    cFind = \"a\".\n\
    OPEN QUERY qItem FOR EACH bItem\n\
    \x20   WHERE bItem.nm BEGINS cFind\n\
    \x20   BY bItem.nm BY cFind.\n";

/// A database name in front of a named buffer, in the statements that take one.
const QUALIFIED: &str = "DEFINE BUFFER bCust FOR app.customer.\n\
    FIND FIRST app.bCust.\n\
    MESSAGE app.bCust.name AVAILABLE app.bCust.\n\
    OPEN QUERY qCust FOR EACH bCust BY app.bCust.name.\n\
    ASSIGN app.bCust.name = \"x\".\n\
    FOR EACH app.bCust WHERE app.bCust.name = \"x\": END.\n";

struct Project {
    session: Session,
    source: &'static str,
    file: PathBuf,
    // Last, so that the server ends before its directory goes.
    _dir: tempfile::TempDir,
}

fn project() -> Project {
    project_with("", SOURCE)
}

fn project_with(config: &str, source: &'static str) -> Project {
    let dir = tempfile::tempdir().unwrap();
    let root = oxabl_common::canonical_path(dir.path()).unwrap();
    let file = root.join("main.p");
    let config = format!("[workspace]\nname = \"queries\"\n{config}");
    std::fs::write(root.join("oxabl.toml"), config).unwrap();
    for (name, table) in [("app.df", "customer"), ("stock.df", "item")] {
        let schema =
            format!("ADD TABLE \"{table}\"\n\nADD FIELD \"name\" OF \"{table}\" AS character\n\n");
        std::fs::write(root.join(name), schema).unwrap();
    }
    std::fs::write(&file, source).unwrap();
    let mut session = Session::start(&root);
    session.open(&file, source);
    Project {
        session,
        source,
        file,
        _dir: dir,
    }
}

/// The position one character into occurrence `occurrence` of `needle`.
#[track_caller]
fn position(source: &str, file: &Path, needle: &str, occurrence: usize) -> Value {
    let (at, _) = source
        .match_indices(needle)
        .nth(occurrence)
        .unwrap_or_else(|| panic!("no occurrence {occurrence} of `{needle}`"));
    let before = &source[..=at];
    let line = before.matches('\n').count();
    let character = at + 1 - before.rfind('\n').map_or(0, |n| n + 1);
    json!({
        "textDocument": {"uri": file_uri(file)},
        "position": {"line": line, "character": character}
    })
}

/// The `(line, character)` of each range start, in order.
#[track_caller]
fn starts(ranges: &[Value]) -> Vec<(u64, u64)> {
    let mut starts: Vec<(u64, u64)> = ranges
        .iter()
        .map(|found| {
            let start = &found["range"]["start"];
            (
                start["line"].as_u64().unwrap(),
                start["character"].as_u64().unwrap(),
            )
        })
        .collect();
    starts.sort_unstable();
    starts
}

/// The starts of the occurrences of `needle` in `source`.
fn occurrences(source: &str, needle: &str) -> Vec<(u64, u64)> {
    source
        .lines()
        .zip(0u64..)
        .flat_map(|(text, line)| {
            text.match_indices(needle)
                .map(move |(at, _)| (line, at as u64))
        })
        .collect()
}

#[test]
fn a_name_in_the_statement_goes_to_its_declaration() {
    let mut project = project();
    for (needle, occurrence, declared) in [("cFind", 2, "cFind"), ("bItem", 1, "bItem")] {
        let params = position(project.source, &project.file, needle, occurrence);
        let answer = project.session.request("textDocument/definition", params);
        let result = &answer["result"];
        let found = result
            .as_array()
            .map_or_else(|| vec![result.clone()], Clone::clone);
        assert_eq!(
            starts(&found),
            occurrences(SOURCE, declared)[..1],
            "{answer}"
        );
    }
    let params = position(project.source, &project.file, "cFind", 2);
    let hover = project.session.request("textDocument/hover", params);
    let shown = hover["result"]["contents"].to_string();
    assert!(shown.contains("CHARACTER"), "{hover}");
}

#[test]
fn each_use_in_the_statement_is_one_reference_and_is_renamed() {
    let mut project = project();
    for (needle, new_name) in [("cFind", "cOther"), ("bItem", "bOther")] {
        check_references_and_rename(&mut project, needle, new_name);
    }
}

#[test]
fn a_buffer_behind_a_database_name_is_renamed_after_the_database_name() {
    let one = "[workspace.schema]\nfiles = [\"app.df\"]\n";
    let two = "[workspace.schema]\nfiles = [\"app.df\", \"stock.df\"]\n\
        [workspace.preprocessor]\ndatabases = [\"app\", \"stock\"]\n";
    for config in [one, two] {
        let mut project = project_with(config, QUALIFIED);
        for occurrence in 1..occurrences(QUALIFIED, "bCust").len() {
            let params = position(project.source, &project.file, "bCust", occurrence);
            let answer = project.session.request("textDocument/definition", params);
            let result = &answer["result"];
            let found = result
                .as_array()
                .map_or_else(|| vec![result.clone()], Clone::clone);
            let declared = &occurrences(QUALIFIED, "bCust")[..1];
            assert_eq!(starts(&found), declared, "{occurrence}: {answer}");
        }
        check_references_and_rename(&mut project, "bCust", "bOther");
    }
}

#[track_caller]
fn check_references_and_rename(project: &mut Project, needle: &str, new_name: &str) {
    let mut params = position(project.source, &project.file, needle, 1);
    params["context"] = json!({"includeDeclaration": true});
    let answer = project.session.request("textDocument/references", params);
    let found = answer["result"].as_array().cloned().unwrap_or_default();
    assert_eq!(
        starts(&found),
        occurrences(project.source, needle),
        "{needle}: {answer}"
    );

    let mut params = position(project.source, &project.file, needle, 1);
    params["newName"] = json!(new_name);
    let answer = project.session.request("textDocument/rename", params);
    let uri = file_uri(&project.file);
    let edits = answer["result"]["changes"][&uri]
        .as_array()
        .cloned()
        .or_else(|| {
            answer["result"]["documentChanges"][0]["edits"]
                .as_array()
                .cloned()
        })
        .unwrap_or_else(|| panic!("{needle}: {answer}"));
    assert_eq!(
        starts(&edits),
        occurrences(project.source, needle),
        "{needle}: {answer}"
    );
    assert!(
        edits.iter().all(|edit| edit["newText"] == new_name),
        "{answer}"
    );
}
