//! `oxabl/compileView` and `oxabl/checkSyntax` through the real `oxabl lsp`,
//! with the fake AVM as the worker: the views of an unsaved buffer, the
//! messages of the compiler placed in the file they are in, and an error
//! response when no compile could run.
//!
//! All fixtures are synthetic ABL.

#![cfg(unix)]

mod common;
#[path = "lsp/session.rs"]
mod session;

use std::path::{Path, PathBuf};

use serde_json::{Value, json};
use session::{Session, file_uri};

const MAIN: &str = "DEFINE VARIABLE x AS INTEGER NO-UNDO.\n{inc.i}\nx = 1.\n";
const INCLUDE: &str = "DEFINE VARIABLE y AS INTEGER NO-UNDO.\n";

fn config(command: bool) -> String {
    let fake = common::fake_avm().to_string_lossy().into_owned();
    let workers = match command {
        true => format!(
            "[build.workers]\ncommand = [{fake:?}, \"{{program}}\", \"--env\", \"{{root}}/env.json\"]\ncount = 1\n"
        ),
        false => String::new(),
    };
    format!(
        "[workspace]\nname = \"t\"\n[workspace.preprocessor]\nproversion = \"12.8\"\n[workspace.sources]\ndirectories = [\"src\"]\ninclude_paths = [\"src\"]\n[build]\noutput = \"build/r\"\n{workers}"
    )
}

fn tree(command: bool) -> tempfile::TempDir {
    let dir = tempfile::tempdir().unwrap();
    let files = [
        ("oxabl.toml", config(command)),
        ("env.json", "{}".to_string()),
        ("src/a.p", MAIN.to_string()),
        ("src/inc.i", INCLUDE.to_string()),
    ];
    for (name, text) in files {
        let path = dir.path().join(name);
        std::fs::create_dir_all(path.parent().unwrap()).unwrap();
        std::fs::write(path, text).unwrap();
    }
    dir
}

fn canonical(path: &Path) -> PathBuf {
    std::fs::canonicalize(path).unwrap()
}

#[track_caller]
fn view(session: &mut Session, path: &Path, kind: &str) -> Value {
    let answer = session.request(
        "oxabl/compileView",
        json!({"textDocument": {"uri": file_uri(path)}, "view": kind}),
    );
    assert!(answer.get("error").is_none(), "{answer}");
    answer["result"].clone()
}

#[track_caller]
fn check(session: &mut Session, path: &Path) -> Value {
    let answer = session.request(
        "oxabl/checkSyntax",
        json!({"textDocument": {"uri": file_uri(path)}}),
    );
    assert!(answer.get("error").is_none(), "{answer}");
    answer["result"].clone()
}

#[test]
fn the_listing_is_the_text_of_the_open_buffer_and_not_the_file() {
    let dir = tree(true);
    let mut session = Session::start(dir.path());
    let a = canonical(&dir.path().join("src/a.p"));
    session.open(&a, "MESSAGE \"unsaved\".\n");

    let answer = view(&mut session, &a, "listing");

    assert_eq!(answer["view"], "listing");
    assert_eq!(answer["unit"], "src/a.p");
    assert_eq!(answer["ok"], true, "{answer}");
    let text = answer["text"].as_str().unwrap();
    assert!(text.contains("MESSAGE \"unsaved\"."), "{text}");
    assert!(!text.contains("DEFINE VARIABLE"), "{text}");
    assert!(
        text.starts_with("src/a.p "),
        "the header names the file, not the copy of the buffer: {text}"
    );
    assert_eq!(std::fs::read_to_string(&a).unwrap(), MAIN);
}

#[test]
fn a_file_that_is_not_open_is_compiled_from_disk() {
    let dir = tree(true);
    let mut session = Session::start(dir.path());
    let a = canonical(&dir.path().join("src/a.p"));

    let answer = view(&mut session, &a, "preprocess");

    assert_eq!(
        answer["text"],
        "DEFINE VARIABLE x AS INTEGER NO-UNDO.\nDEFINE VARIABLE y AS INTEGER NO-UNDO.\n \nx = 1.\n"
    );
}

#[test]
fn a_message_in_an_include_is_placed_in_the_include_file() {
    let dir = tree(true);
    std::fs::write(
        dir.path().join("src/inc.i"),
        "/* FAKE-FAIL */\nDEFINE VARIABLE y AS INTEGER.\n",
    )
    .unwrap();
    let mut session = Session::start(dir.path());
    let a = canonical(&dir.path().join("src/a.p"));
    let inc = canonical(&dir.path().join("src/inc.i"));
    session.open(&a, MAIN);

    let answer = check(&mut session, &a);

    assert_eq!(answer["ok"], false, "{answer}");
    assert_eq!(answer["text"], Value::Null);
    let messages = answer["messages"].as_array().unwrap();
    assert_eq!(messages.len(), 1, "{answer}");
    assert_eq!(messages[0]["uri"], json!(file_uri(&inc)));
    assert_eq!(messages[0]["file"], "src/inc.i");
    assert_eq!(messages[0]["severity"], "error");
    assert_eq!(messages[0]["number"], 1234);
    assert_eq!(
        messages[0]["range"]["start"],
        json!({"line": 0, "character": 0})
    );
}

#[test]
fn a_message_in_an_unsaved_buffer_is_placed_in_the_file_of_the_buffer() {
    let dir = tree(true);
    let mut session = Session::start(dir.path());
    let a = canonical(&dir.path().join("src/a.p"));
    session.open(&a, "MESSAGE \"x\".\n/* FAKE-FAIL */\n");

    let answer = check(&mut session, &a);

    let messages = answer["messages"].as_array().unwrap();
    assert_eq!(messages.len(), 1, "{answer}");
    assert_eq!(messages[0]["uri"], json!(file_uri(&a)));
    assert_eq!(messages[0]["range"]["start"]["line"], 1);
}

#[test]
fn an_xref_line_links_to_the_source_line_it_is_about() {
    let dir = tree(true);
    let mut session = Session::start(dir.path());
    let a = canonical(&dir.path().join("src/a.p"));

    let answer = view(&mut session, &a, "xref");

    let text = answer["text"].as_str().unwrap();
    let at = text
        .lines()
        .position(|line| line.contains(" INCLUDE "))
        .unwrap();
    let links = answer["links"].as_array().unwrap();
    let link = links
        .iter()
        .find(|link| link["outputLine"] == at)
        .unwrap_or_else(|| panic!("no link for line {at}: {answer}"));
    assert_eq!(link["uri"], json!(file_uri(&a)));
    assert_eq!(link["line"], 1, "the include is on line 2: 0-based 1");
}

#[test]
fn a_request_that_cannot_run_is_an_error_and_never_an_empty_answer() {
    let dir = tree(false);
    let mut session = Session::start(dir.path());
    let a = canonical(&dir.path().join("src/a.p"));

    let answer = session.request(
        "oxabl/checkSyntax",
        json!({"textDocument": {"uri": file_uri(&a)}}),
    );

    assert!(answer.get("result").is_none(), "{answer}");
    let message = answer["error"]["message"].as_str().unwrap();
    assert!(message.contains("worker command"), "{message}");
}

#[test]
fn an_unknown_view_is_an_invalid_request() {
    let dir = tree(true);
    let mut session = Session::start(dir.path());
    let a = canonical(&dir.path().join("src/a.p"));

    let unknown = session.request(
        "oxabl/compileView",
        json!({"textDocument": {"uri": file_uri(&a)}, "view": "other"}),
    );
    let none = session.request(
        "oxabl/compileView",
        json!({"textDocument": {"uri": file_uri(&a)}}),
    );

    for answer in [unknown, none] {
        assert_eq!(answer["error"]["code"], -32602, "{answer}");
    }
}

#[test]
fn an_xml_xref_of_an_open_buffer_names_the_file_exactly() {
    let dir = tree(true);
    let mut session = Session::start(dir.path());
    let a = canonical(&dir.path().join("src/a.p"));
    session.open(&a, &format!("/* unsaved */\n{MAIN}"));

    let answer = view(&mut session, &a, "xref-xml");

    let text = answer["text"].as_str().unwrap();
    assert!(text.contains("File-name=\"src/a.p\""), "{text}");
    let links = answer["links"].as_array().unwrap();
    assert!(!links.is_empty(), "{answer}");
    for link in links {
        let file = link["file"].as_str().unwrap();
        assert!(file == "src/a.p" || file == "src/inc.i", "{link}");
        let uri = link["uri"].as_str().unwrap();
        assert!(!uri.contains("%20"), "a padded name is no file: {link}");
    }
    let own = links.iter().find(|link| link["file"] == "src/a.p").unwrap();
    assert_eq!(own["uri"], json!(file_uri(&a)), "{own}");
}

#[test]
fn a_message_of_an_open_buffer_that_quotes_the_file_names_it_exactly() {
    let dir = tree(true);
    let mut session = Session::start(dir.path());
    let a = canonical(&dir.path().join("src/a.p"));
    session.open(&a, "/* FAKE-FAIL-NAMED */\n");

    let answer = check(&mut session, &a);

    assert_eq!(
        answer["messages"][0]["message"], "\"src/a.p\" was not found.",
        "{answer}"
    );
}

#[test]
fn a_workspace_reached_through_a_symlink_answers_for_its_files() {
    let dir = tree(true);
    let outer = tempfile::tempdir().unwrap();
    let link = outer.path().join("link");
    std::os::unix::fs::symlink(dir.path(), &link).unwrap();
    let mut session = Session::start(&link);
    let through_link = link.join("src/a.p");
    session.open(&through_link, &format!("/* unsaved */\n{MAIN}"));

    let answer = check(&mut session, &through_link);
    let listing = view(&mut session, &through_link, "listing");

    assert_eq!(answer["unit"], "src/a.p", "{answer}");
    assert_eq!(answer["ok"], true, "{answer}");
    assert!(
        listing["text"].as_str().unwrap().contains("/* unsaved */"),
        "{listing}"
    );
}
