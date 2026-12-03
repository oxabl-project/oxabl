//! `oxabl build --view` and `--check-syntax` on a real AVM: what the listing,
//! the debug list, the XREF and the preprocessed text hold, and where the
//! compiler places a message that is in an include file or in an unsaved
//! buffer. The printed `EVIDENCE` lines are the facts that the fake AVM models.

use std::fs;
use std::io::Write;
use std::process::{Output, Stdio};
use std::time::{Duration, SystemTime};

use serde_json::{Value, json};

use crate::common::openedge::compile::{Compile, compile_workspace};
use crate::setup;

const MAIN: &str = "DEFINE VARIABLE x AS INTEGER NO-UNDO.\n{view_inc.i}\nx = 1.\n";
const INCLUDE: &str = "DEFINE VARIABLE y AS INTEGER NO-UNDO.\n";
const BAD_MAIN: &str = "DEFINE VARIABLE x AS INTEGER NO-UNDO.\n{view_bad.i}\nx = 1.\n";
const BAD_INCLUDE: &str = "DEFINE VARIABLE z AS NOSUCHTYPE NO-UNDO.\n";

fn workspace() -> Compile {
    let target = setup();
    let workspace = compile_workspace(&target);
    workspace.write("src/view_main.p", MAIN);
    workspace.write("src/view_inc.i", INCLUDE);
    workspace.write("src/view_bad.p", BAD_MAIN);
    workspace.write("src/view_bad.i", BAD_INCLUDE);
    workspace
}

fn run(workspace: &Compile, args: &[&str], stdin: Option<&str>) -> Output {
    let mut command = workspace.oxabl(args);
    command
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped());
    let mut child = command.spawn().expect("oxabl runs");
    let mut input = child.stdin.take().unwrap();
    if let Some(text) = stdin {
        input.write_all(text.as_bytes()).unwrap();
    }
    drop(input);
    child.wait_with_output().unwrap()
}

fn json(output: &Output) -> Value {
    serde_json::from_slice(&output.stdout).unwrap_or_else(|e| {
        panic!(
            "{e}: {}\n{}",
            String::from_utf8_lossy(&output.stdout),
            String::from_utf8_lossy(&output.stderr)
        )
    })
}

fn view_of(workspace: &Compile, kind: &str, file: &str) -> Value {
    let output = run(workspace, &["--view", kind, "--json", file], None);
    let view = json(&output);
    eprintln!(
        "EVIDENCE {kind} of {file}: ok {} output {:?} messages {}",
        view["ok"], view["output"], view["messages"]
    );
    assert_eq!(view["ok"], true, "{view}");
    view
}

/// The listing, the debug list and the preprocessed text of a unit with an
/// include: each holds the include's text, and the preprocessed text no
/// longer holds the reference.
#[test]
#[ignore = "needs a real AVM; see the module docs"]
fn the_listing_the_debug_list_and_the_preprocessed_text() {
    let workspace = workspace();

    let listing = view_of(&workspace, "listing", "src/view_main.p");
    let debug = view_of(&workspace, "debug-list", "src/view_main.p");
    let preprocessed = view_of(&workspace, "preprocess", "src/view_main.p");

    let text = |view: &Value| view["output"].as_str().unwrap().to_string();
    assert!(text(&listing).contains("DEFINE VARIABLE x"), "{listing}");
    assert!(text(&debug).contains("DEFINE VARIABLE y"), "{debug}");
    assert!(
        text(&preprocessed).contains("DEFINE VARIABLE y"),
        "{preprocessed}"
    );
    assert!(
        !text(&preprocessed).contains("{view_inc.i}"),
        "{preprocessed}"
    );
    assert!(
        !workspace.exists("build/r"),
        "a view makes no r-code and no output directory"
    );
}

/// The XREF in both forms: the readers of `oxabl_effects` read the file, and
/// each link names a line of the source.
#[test]
#[ignore = "needs a real AVM; see the module docs"]
fn the_xref_in_both_forms_links_to_source_lines() {
    let workspace = workspace();

    let text = view_of(&workspace, "xref", "src/view_main.p");
    let xml = view_of(&workspace, "xref-xml", "src/view_main.p");

    let rows = oxabl_effects::xref::parse(text["output"].as_str().unwrap());
    assert!(!rows.is_empty(), "no row in {text}");
    let sources = oxabl_effects::xref_xml::source_files(xml["output"].as_str().unwrap())
        .unwrap_or_else(|e| panic!("{e}: {xml}"));
    assert!(!sources.is_empty(), "no Source in {xml}");
    for view in [&text, &xml] {
        let links = view["links"].as_array().unwrap();
        eprintln!("EVIDENCE links {}", view["links"]);
        assert!(!links.is_empty(), "no link in {view}");
        for link in links {
            assert!(link["line"].as_u64().unwrap() >= 1, "{link}");
        }
    }
}

/// A message in an include is named with the include file, as a build report
/// names it.
#[test]
#[ignore = "needs a real AVM; see the module docs"]
fn check_syntax_names_the_include_file() {
    let workspace = workspace();

    let output = run(
        &workspace,
        &["--check-syntax", "--json", "src/view_bad.p"],
        None,
    );

    assert_eq!(output.status.code(), Some(1));
    let view = json(&output);
    eprintln!("EVIDENCE check syntax of an include: {}", view["messages"]);
    let messages = view["messages"].as_array().unwrap();
    assert!(!messages.is_empty(), "{view}");
    let error = messages
        .iter()
        .find(|m| m["severity"] == "error")
        .unwrap_or_else(|| panic!("no error in {view}"));
    assert_eq!(error["file"], "src/view_bad.i", "{view}");
    assert_eq!(error["line"], 1, "{view}");
}

/// An unsaved buffer is what the compiler reads, and its messages name the
/// file of the buffer and the line of the buffer.
#[test]
#[ignore = "needs a real AVM; see the module docs"]
fn check_syntax_of_an_unsaved_buffer_names_the_file_and_the_line() {
    let workspace = workspace();
    let buffer =
        "DEFINE VARIABLE x AS INTEGER NO-UNDO.\nDEFINE VARIABLE z AS NOSUCHTYPE NO-UNDO.\n";

    let output = run(
        &workspace,
        &["--check-syntax", "--stdin", "--json", "src/view_main.p"],
        Some(buffer),
    );

    assert_eq!(output.status.code(), Some(1));
    let view = json(&output);
    eprintln!("EVIDENCE check syntax of a buffer: {}", view["messages"]);
    let error = view["messages"]
        .as_array()
        .unwrap()
        .iter()
        .find(|m| m["severity"] == "error")
        .unwrap_or_else(|| panic!("no error in {view}"))
        .clone();
    assert_eq!(error["file"], "src/view_main.p", "{view}");
    assert_eq!(error["line"], 2, "{view}");
    assert_eq!(
        workspace.read("src/view_main.p"),
        MAIN,
        "the file is not touched"
    );
}

/// Runs `--check-syntax` on `src/view_main.p` and checks that it is a full
/// compile with no message, and that the r-code at `rcode` keeps its bytes
/// and its modification time. The r-code is dated first, so a rewrite shows
/// even on a file system with coarse timestamps.
fn check_syntax_leaves_the_rcode(workspace: &Compile, rcode: &str) {
    let time = SystemTime::UNIX_EPOCH + Duration::from_secs(1_700_000_000);
    fs::File::options()
        .write(true)
        .open(workspace.path(rcode))
        .unwrap()
        .set_modified(time)
        .unwrap();
    let before = workspace.bytes(rcode);

    let output = run(
        workspace,
        &["--check-syntax", "--json", "src/view_main.p"],
        None,
    );

    assert_eq!(
        output.status.code(),
        Some(0),
        "stdout:\n{}\nstderr:\n{}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
    let view = json(&output);
    eprintln!("EVIDENCE check syntax with r-code beside the source: {view}");
    assert_eq!(view["ok"], true, "{view}");
    assert_eq!(view["messages"], json!([]), "{view}");
    assert_eq!(view["output"], Value::Null, "{view}");
    assert_eq!(workspace.bytes(rcode), before, "the r-code bytes changed");
    assert_eq!(
        fs::metadata(workspace.path(rcode))
            .unwrap()
            .modified()
            .unwrap(),
        time,
        "the r-code modification time changed"
    );
}

/// With `[build].rcode = "beside-source"`, the r-code of a built unit sits
/// beside it. A bare `COMPILE` without `SAVE` aborts with error 468 there;
/// the check must compile with `LISTING` and leave the r-code alone.
#[test]
#[ignore = "needs a real AVM; see the module docs"]
fn check_syntax_with_rcode_beside_the_source_in_beside_source_mode() {
    let workspace = workspace();
    workspace.remove("src/view_bad.p");
    workspace.remove("src/view_bad.i");
    let config = workspace.read("oxabl.toml");
    workspace.write(
        "oxabl.toml",
        &config.replace("output = \"build/r\"", "rcode = \"beside-source\""),
    );
    workspace.build(&[], 0);
    assert!(workspace.exists("src/view_main.r"));

    check_syntax_leaves_the_rcode(&workspace, "src/view_main.r");
}

/// The same with `[build].output`: a stray r-code beside the source must not
/// make the check fail, and the check must not touch it.
#[test]
#[ignore = "needs a real AVM; see the module docs"]
fn check_syntax_with_rcode_beside_the_source_in_output_mode() {
    let workspace = workspace();
    workspace.remove("src/view_bad.p");
    workspace.remove("src/view_bad.i");
    workspace.build(&[], 0);
    fs::copy(
        workspace.path("build/r/view_main.r"),
        workspace.path("src/view_main.r"),
    )
    .unwrap();

    check_syntax_leaves_the_rcode(&workspace, "src/view_main.r");
}
