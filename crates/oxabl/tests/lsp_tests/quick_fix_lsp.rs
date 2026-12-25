//! `textDocument/codeAction` with kind `quickfix`, through the real `oxabl lsp`
//! over stdio. All ABL fixtures are synthetic.

use crate::session;

use std::path::{Path, PathBuf};

use serde_json::{Value, json};
use session::{Session, file_uri};

const CONF_TX: &str =
    "[workspace]\nname = \"fixes\"\n\n[workspace.lint]\nenable = [\"strict.transactions\"]\n";
const CONF_TX_INCLUDE: &str = "[workspace]\nname = \"fixes\"\n\n[workspace.sources]\ninclude_paths = [\".\"]\n\n[workspace.lint]\nenable = [\"strict.transactions\"]\n";

const J1: &str = "DEFINE VARIABLE iCount AS INTEGER.\nDISPLAY iCount.\n";

fn caps(document_changes: bool) -> Value {
    let mut caps = json!({"textDocument": {
        "publishDiagnostics": {},
        "codeAction": {"codeActionLiteralSupport": {"codeActionKind": {"valueSet": ["quickfix"]}}}
    }});
    if document_changes {
        caps["workspace"] = json!({"workspaceEdit": {"documentChanges": true}});
    }
    caps
}

struct Fixture {
    dir: tempfile::TempDir,
    session: Session,
}

impl Fixture {
    fn new(config: &str, files: &[(&str, &str)]) -> Fixture {
        Fixture::with(config, files, caps(true), None)
    }

    fn with(
        config: &str,
        files: &[(&str, &str)],
        capabilities: Value,
        encodings: Option<Value>,
    ) -> Fixture {
        let dir = tempfile::tempdir().unwrap();
        std::fs::write(dir.path().join("oxabl.toml"), config).unwrap();
        for (name, text) in files {
            std::fs::write(dir.path().join(name), text).unwrap();
        }
        let mut capabilities = capabilities;
        if let Some(encodings) = encodings {
            capabilities["general"] = json!({"positionEncodings": encodings});
        }
        let session = Session::start_with(dir.path(), capabilities);
        Fixture { dir, session }
    }

    fn path(&self, name: &str) -> PathBuf {
        self.dir.path().join(name)
    }

    /// Open `name` with its text on disk and wait for its diagnostics.
    fn open(&mut self, name: &str) -> Vec<Value> {
        let path = self.path(name);
        let text = std::fs::read_to_string(&path).unwrap();
        self.session.open(&path, &text);
        self.diagnostics(&path, 1)
    }

    fn diagnostics(&mut self, path: &Path, version: u64) -> Vec<Value> {
        let uri = file_uri(path);
        let message = self.session.wait_for(|m| {
            m["method"] == "textDocument/publishDiagnostics"
                && m["params"]["uri"] == json!(uri)
                && m["params"]["version"] == json!(version)
        });
        message["params"]["diagnostics"]
            .as_array()
            .cloned()
            .unwrap_or_default()
    }

    fn actions(&mut self, name: &str, range: Value, only: Option<&[&str]>) -> Value {
        let mut context = json!({"diagnostics": []});
        if let Some(only) = only {
            context["only"] = json!(only);
        }
        let answer = self.session.request(
            "textDocument/codeAction",
            json!({"textDocument": {"uri": file_uri(&self.path(name))}, "range": range, "context": context}),
        );
        assert!(answer.get("error").is_none(), "{answer}");
        answer["result"].clone()
    }

    fn change(&mut self, name: &str, version: u64, text: &str) {
        self.session.send(json!({
            "jsonrpc": "2.0", "method": "textDocument/didChange",
            "params": {
                "textDocument": {"uri": file_uri(&self.path(name)), "version": version},
                "contentChanges": [{"text": text}]
            }
        }));
    }
}

fn at(line: u32, character: u32) -> Value {
    json!({"line": line, "character": character})
}

fn range(from: (u32, u32), to: (u32, u32)) -> Value {
    json!({"start": at(from.0, from.1), "end": at(to.0, to.1)})
}

fn tx006(diagnostics: &[Value]) -> Vec<&Value> {
    diagnostics
        .iter()
        .filter(|d| d["code"] == "TX006")
        .collect()
}

fn no_undo_actions(result: &Value) -> Vec<&Value> {
    result
        .as_array()
        .unwrap()
        .iter()
        .filter(|a| a["title"] == "Add NO-UNDO")
        .collect()
}

// A1
#[test]
fn a1_the_capability_lists_quickfix() {
    let fixture = Fixture::new(CONF_TX, &[]);
    assert_eq!(
        fixture.session.initialized["result"]["capabilities"]["codeActionProvider"],
        json!({"codeActionKinds": ["quickfix", "source.fixKeywordCase.oxabl", "source.expandAbbreviations.oxabl", "source.organizeImports", "source.organizeImports.oxabl", "source.stripAppBuilder.oxabl", "refactor.extract.variable.oxabl", "refactor.inline.variable.oxabl"], "resolveProvider": false})
    );
}

// A2
#[test]
fn a2_one_action_with_document_changes() {
    let mut fixture = Fixture::new(CONF_TX, &[("main.p", J1)]);
    let published = fixture.open("main.p");
    let result = fixture.actions("main.p", range((0, 16), (0, 16)), None);
    let actions = no_undo_actions(&result);
    assert_eq!(result.as_array().unwrap().len(), 1, "{result}");
    let uri = file_uri(&fixture.path("main.p"));
    let want_diagnostic = tx006(&published)[0].clone();
    assert_eq!(
        actions[0],
        &json!({
            "title": "Add NO-UNDO",
            "kind": "quickfix",
            "isPreferred": true,
            "diagnostics": [want_diagnostic],
            "edit": {"documentChanges": [{
                "textDocument": {"uri": uri, "version": 1},
                "edits": [{"range": range((0, 33), (0, 33)), "newText": " NO-UNDO"}]
            }]}
        })
    );
}

// A3
#[test]
fn a3_changes_for_a_client_without_document_changes() {
    let mut fixture = Fixture::with(CONF_TX, &[("main.p", J1)], caps(false), None);
    fixture.open("main.p");
    let result = fixture.actions("main.p", range((0, 16), (0, 16)), None);
    let uri = file_uri(&fixture.path("main.p"));
    let action = no_undo_actions(&result)[0];
    assert_eq!(
        action["edit"],
        json!({"changes": {uri: [{"range": range((0, 33), (0, 33)), "newText": " NO-UNDO"}]}})
    );
}

// A4
#[test]
fn a4_the_range_decides() {
    let mut fixture = Fixture::new(CONF_TX, &[("main.p", J1)]);
    fixture.open("main.p");
    let other_line = fixture.actions("main.p", range((1, 0), (1, 5)), None);
    assert_eq!(other_line, json!([]));
    let at_end = fixture.actions("main.p", range((0, 22), (0, 22)), None);
    assert_eq!(no_undo_actions(&at_end).len(), 1, "{at_end}");
    let whole = fixture.actions("main.p", range((0, 0), (2, 0)), None);
    assert_eq!(no_undo_actions(&whole).len(), 1, "{whole}");
}

// A5
#[test]
fn a5_only_limits_the_kinds() {
    let mut fixture = Fixture::new(CONF_TX, &[("main.p", J1)]);
    fixture.open("main.p");
    let refactor = fixture.actions("main.p", range((0, 16), (0, 16)), Some(&["refactor"]));
    assert_eq!(refactor, json!([]));
    let quickfix = fixture.actions("main.p", range((0, 16), (0, 16)), Some(&["quickfix"]));
    assert_eq!(no_undo_actions(&quickfix).len(), 1, "{quickfix}");
}

// A6
#[test]
fn a6_the_version_follows_the_text() {
    let mut fixture = Fixture::new(CONF_TX, &[("main.p", J1)]);
    fixture.open("main.p");
    fixture.change("main.p", 2, &format!("MESSAGE \"top\".\n{J1}"));
    let path = fixture.path("main.p");
    fixture.diagnostics(&path, 2);
    let result = fixture.actions("main.p", range((1, 16), (1, 16)), None);
    let action = no_undo_actions(&result)[0];
    let change = &action["edit"]["documentChanges"][0];
    assert_eq!(change["textDocument"]["version"], 2);
    assert_eq!(change["edits"][0]["range"], range((1, 33), (1, 33)));
}

// A6, on the answer before the new analysis
#[test]
fn a6b_a_request_before_the_new_findings_offers_no_stale_edit() {
    let mut fixture = Fixture::new(CONF_TX, &[("main.p", J1)]);
    fixture.open("main.p");
    fixture.change("main.p", 2, &format!("MESSAGE \"top\".\n{J1}"));
    // The findings of version 1 are for other text, and the new findings wait
    // for the debounce window: the request must not get the old edit.
    let result = fixture.actions("main.p", range((0, 0), (3, 0)), None);
    for action in no_undo_actions(&result) {
        assert_ne!(
            action["edit"]["documentChanges"][0]["textDocument"]["version"], 1,
            "{action}"
        );
    }
}

// A7
#[test]
fn a7_after_the_fix_there_is_no_action() {
    let mut fixture = Fixture::new(CONF_TX, &[("main.p", J1)]);
    fixture.open("main.p");
    fixture.change(
        "main.p",
        2,
        "DEFINE VARIABLE iCount AS INTEGER NO-UNDO.\nDISPLAY iCount.\n",
    );
    let path = fixture.path("main.p");
    let published = fixture.diagnostics(&path, 2);
    assert!(tx006(&published).is_empty(), "{published:?}");
    let result = fixture.actions("main.p", range((0, 16), (0, 16)), None);
    assert_eq!(result, json!([]));
}

// A8
#[test]
fn a8_a_document_that_is_not_open_gives_no_actions() {
    let mut fixture = Fixture::new(CONF_TX, &[("main.p", J1), ("other.p", J1)]);
    fixture.open("main.p");
    let answer = fixture.actions("other.p", range((0, 16), (0, 16)), None);
    assert!(answer.is_null() || answer == json!([]), "{answer}");
}

// A9
#[test]
fn a9_an_include_file_gets_no_fix() {
    let mut fixture = Fixture::new(
        CONF_TX_INCLUDE,
        &[
            ("defs.i", "DEFINE VARIABLE iInc AS INTEGER.\n"),
            ("main.p", "{defs.i}\nDISPLAY iInc.\n"),
        ],
    );
    fixture.open("defs.i");
    let result = fixture.actions("defs.i", range((0, 0), (0, 32)), None);
    assert_eq!(result, json!([]));
    fixture.open("main.p");
    let result = fixture.actions("main.p", range((0, 0), (2, 0)), None);
    assert!(no_undo_actions(&result).is_empty(), "{result}");
}

// A10
#[test]
fn a10_preprocessor_text_gets_no_fix() {
    for text in [
        "&SCOPED-DEFINE T INTEGER\nDEFINE VARIABLE iX AS {&T}.\nDISPLAY iX.\n",
        "&SCOPED-DEFINE VARDEF DEFINE VARIABLE iX AS INTEGER.\n{&VARDEF}\nDISPLAY iX.\n",
        "DEFINE VARIABLE iX AS INTEGER {&EXTRA}.\nDISPLAY iX.\n",
    ] {
        let mut fixture = Fixture::new(CONF_TX, &[("main.p", text)]);
        fixture.open("main.p");
        let result = fixture.actions("main.p", range((0, 0), (4, 0)), None);
        assert!(no_undo_actions(&result).is_empty(), "{text}\n{result}");
    }
}

// A11
#[test]
fn a11_positions_follow_the_negotiated_encoding() {
    let text = "/* ä */ DEFINE VARIABLE iX AS INTEGER.\nDISPLAY iX.\n";
    for (encodings, character) in [(None, 37), (Some(json!(["utf-8"])), 38)] {
        let mut fixture = Fixture::with(CONF_TX, &[("main.p", text)], caps(true), encodings);
        fixture.open("main.p");
        let result = fixture.actions("main.p", range((0, 0), (2, 0)), None);
        let action = no_undo_actions(&result)[0];
        assert_eq!(
            action["edit"]["documentChanges"][0]["edits"][0]["range"],
            range((0, character), (0, character)),
            "{action}"
        );
    }
}

// A12
#[test]
fn a12_a_parse_error_gives_no_action() {
    let mut fixture = Fixture::new(
        CONF_TX,
        &[(
            "main.p",
            "DEFINE VARIABLE iX AS INTEGER.\n@ @ @\nDISPLAY iX.\n",
        )],
    );
    fixture.open("main.p");
    let result = fixture.actions("main.p", range((0, 0), (3, 0)), None);
    assert_eq!(result, json!([]));
}

// The newest workspace pass shows that another unit includes the file.
#[test]
fn a13_a_program_that_another_unit_includes_gets_no_fix() {
    let mut fixture = Fixture::new(
        CONF_TX_INCLUDE,
        &[
            (
                "shared.p",
                "DEFINE VARIABLE iShared AS INTEGER.\nDISPLAY iShared.\n",
            ),
            ("main.p", "{shared.p}\n"),
        ],
    );
    fixture.open("main.p");
    // Before any workspace pass the file may be offered a fix.
    let published = fixture.open("shared.p");
    assert!(!tx006(&published).is_empty(), "{published:?}");
    // A workspace query makes a pass that sees the include edge.
    let symbols = fixture
        .session
        .request("workspace/symbol", json!({"query": "iShared"}));
    assert!(symbols.get("error").is_none(), "{symbols}");
    let result = fixture.actions("shared.p", range((0, 0), (2, 0)), None);
    assert!(no_undo_actions(&result).is_empty(), "{result}");
}

// The class contract rules read the other classes through the index of the server.
#[test]
fn a14_a_class_contract_finding_has_its_fix() {
    let mut fixture = Fixture::new(
        "[workspace]\nname = \"fixes\"\n\n[workspace.sources]\ninclude_paths = [\".\"]\n\n\
         [workspace.lint]\nenable = [\"strict.calls\"]\n",
        &[
            (
                "Shape.cls",
                "INTERFACE Shape:\n    METHOD PUBLIC DECIMAL Area().\nEND INTERFACE.\n",
            ),
            (
                "Square.cls",
                "CLASS Square IMPLEMENTS Shape:\n    METHOD PUBLIC CHARACTER ToString():\n        \
                 RETURN \"x\".\n    END METHOD.\nEND CLASS.\n",
            ),
        ],
    );
    let published = fixture.open("Square.cls");
    let mut codes: Vec<&str> = published
        .iter()
        .filter_map(|d| d["code"].as_str())
        .collect();
    codes.sort_unstable();
    assert_eq!(codes, ["CL008", "CL010"], "{published:?}");
    let result = fixture.actions("Square.cls", range((0, 0), (5, 0)), None);
    let edits: Vec<(&str, &str, &Value)> = result
        .as_array()
        .unwrap()
        .iter()
        .map(|action| {
            let edit = &action["edit"]["documentChanges"][0]["edits"][0];
            (
                action["title"].as_str().unwrap(),
                edit["newText"].as_str().unwrap(),
                &edit["range"]["start"],
            )
        })
        .collect();
    assert_eq!(
        edits,
        [
            (
                "Add a stub of method Area",
                "\n    METHOD PUBLIC DECIMAL Area():\n        RETURN ?.\n    END METHOD.\n",
                &at(4, 0)
            ),
            ("Add OVERRIDE", " OVERRIDE", &at(1, 17)),
        ],
        "{result}"
    );
}
