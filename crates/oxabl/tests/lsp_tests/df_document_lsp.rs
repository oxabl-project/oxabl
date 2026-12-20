//! `.df` documents through the real `oxabl lsp` (`docs/design/df-documents.md`):
//! diagnostics from the `.df` rules, the outline, the folds, the hover, the
//! completions and the semantic tokens of a schema file that is open in the
//! editor. A `.df` document is never an open buffer: the analysis of ABL code
//! keeps the schema on disk until the file is saved.
//!
//! All fixtures are synthetic.

use crate::session;

use std::path::{Path, PathBuf};

use serde_json::{Value, json};
use session::{Session, file_uri};

const CONFIG: &str = "[workspace]\nname = \"shop\"\n\
    [workspace.schema]\nfiles = [\"db/shop.df\", \"db/delta.df\"]\n";

const SHOP: &str = r#"ADD TABLE "cust"
  AREA "Data"
  VALEXP "cust-num > 0"
  VALMSG "A customer number is positive"

ADD FIELD "cust-num" OF "cust" AS integer
  FORMAT ">>>>9"
  VALEXP "cust-num < 100"
  VALMSG "Under one hundred"
  ORDER 10

ADD FIELD "name" OF "cust" AS character
  FORMAT "x(20)"
  ORDER 20

ADD INDEX "by-num" ON "cust"
  AREA "Index"
  UNIQUE
  PRIMARY
  INDEX-FIELD "cust-num" ASCENDING

ADD SEQUENCE "next-cust"
  INITIAL 1
  INCREMENT 2
  CYCLE-ON-LIMIT no

.
PSC
cpstream=UTF-8
.
0000000100
"#;

const DELTA: &str = "UPDATE FIELD \"name\" OF \"cust\"\n  FORMAT \"x(30)\"\n\n\
    ADD FIELD \"late\" OF \"cust\" AS logical\n  ORDER 30\n\n\
    ADD INDEX \"by-late\" ON \"cust\"\n  INDEX-FIELD \"late\" ASCENDING\n\n\
    UPDATE FIELD \"name\" OF \"cust\"\n  LABEL \"Customer name\"\n";

struct Workspace {
    _dir: tempfile::TempDir,
    root: PathBuf,
}

impl Workspace {
    fn new() -> Workspace {
        let dir = tempfile::tempdir().unwrap();
        let root = oxabl_common::canonical_path(dir.path()).unwrap();
        let files: &[(&str, &str)] = &[
            ("oxabl.toml", CONFIG),
            ("db/shop.df", SHOP),
            ("db/delta.df", DELTA),
            ("other/loose.df", "ADD TABLE \"loose\"\n  AREA \"Data\"\n"),
            (
                "a.p",
                "FOR EACH cust NO-LOCK:\n  DISPLAY cust.name.\nEND.\n",
            ),
        ];
        for (name, text) in files {
            let path = root.join(name);
            std::fs::create_dir_all(path.parent().unwrap()).unwrap();
            std::fs::write(path, text).unwrap();
        }
        Workspace { _dir: dir, root }
    }

    fn path(&self, name: &str) -> PathBuf {
        self.root.join(name)
    }
}

fn capabilities() -> Value {
    json!({
        "textDocument": {
            "semanticTokens": {
                "requests": {"range": true, "full": {"delta": true}},
                "tokenTypes": [], "tokenModifiers": [], "formats": ["relative"]
            },
            "documentSymbol": {"hierarchicalDocumentSymbolSupport": true}
        },
        "workspace": {"semanticTokens": {"refreshSupport": true}}
    })
}

fn open_df(session: &mut Session, path: &Path, version: i32, text: &str) -> String {
    let uri = file_uri(path);
    session.send(json!({
        "jsonrpc": "2.0", "method": "textDocument/didOpen",
        "params": {"textDocument": {"uri": uri, "languageId": "df", "version": version, "text": text}}
    }));
    uri
}

fn change(session: &mut Session, uri: &str, version: i32, text: &str) {
    session.send(json!({
        "jsonrpc": "2.0", "method": "textDocument/didChange",
        "params": {"textDocument": {"uri": uri, "version": version},
                   "contentChanges": [{"text": text}]}
    }));
}

fn close(session: &mut Session, uri: &str) {
    session.send(json!({
        "jsonrpc": "2.0", "method": "textDocument/didClose",
        "params": {"textDocument": {"uri": uri}}
    }));
}

/// The next publication for `uri` with `version` (any version when `None`).
fn published(session: &Session, uri: &str, version: Option<i32>) -> Vec<Value> {
    let message = session.wait_for(|m| {
        m["method"] == "textDocument/publishDiagnostics"
            && m["params"]["uri"] == uri
            && version.is_none_or(|v| m["params"]["version"] == json!(v))
    });
    message["params"]["diagnostics"].as_array().unwrap().clone()
}

fn codes(diagnostics: &[Value]) -> Vec<String> {
    diagnostics
        .iter()
        .map(|d| d["code"].as_str().unwrap().to_string())
        .collect()
}

#[track_caller]
fn answer(session: &mut Session, method: &str, params: Value) -> Value {
    let answer = session.request(method, params);
    assert!(answer.get("error").is_none(), "`{method}` failed: {answer}");
    answer["result"].clone()
}

fn at(uri: &str) -> Value {
    json!({"uri": uri})
}

/// The position of the `n`th occurrence of `needle` in `text`, `shift` columns in.
fn position(text: &str, needle: &str, n: usize, shift: usize) -> Value {
    let start = text
        .match_indices(needle)
        .nth(n)
        .unwrap_or_else(|| panic!("no {needle:?}"))
        .0;
    let line = text[..start].matches('\n').count();
    let column = text[..start].rsplit('\n').next().unwrap().chars().count() + shift;
    json!({"line": line, "character": column})
}

/// A waiting for the analysis of a version, so that the hover has its schema.
fn open_and_wait(session: &mut Session, path: &Path, text: &str) -> String {
    let uri = open_df(session, path, 1, text);
    published(session, &uri, Some(1));
    uri
}

#[test]
fn the_server_says_it_takes_df_documents_and_read_only_documents() {
    let ws = Workspace::new();
    let session = Session::start(&ws.root);
    let experimental = &session.initialized["result"]["capabilities"]["experimental"];
    assert_eq!(
        experimental["readOnlyDocuments"],
        json!(true),
        "{experimental}"
    );
    assert_eq!(experimental["dfDocuments"], json!(true), "{experimental}");
}

#[test]
fn an_open_df_gets_the_findings_of_the_df_rules_and_the_loader_and_the_edit_clears_them() {
    let ws = Workspace::new();
    let mut session = Session::start(&ws.root);
    let path = ws.path("db/shop.df");

    let reserved = "ADD TABLE \"for\"\n  AREA \"Data\"\n";
    let uri = open_df(&mut session, &path, 1, reserved);
    let found = published(&session, &uri, Some(1));
    assert_eq!(codes(&found), ["DF001"], "{found:#?}");
    assert_eq!(found[0]["severity"], json!(1));
    assert_eq!(
        found[0]["range"],
        json!({"start": {"line": 0, "character": 10}, "end": {"line": 0, "character": 15}}),
        "the finding sits on the quoted name"
    );

    // A text that breaks off inside a string, with a table name that is reserved.
    let cut = "ADD TABLE \"for\"\n  AREA \"Da";
    change(&mut session, &uri, 2, cut);
    let found = published(&session, &uri, Some(2));
    let found_codes = codes(&found);
    assert!(
        found_codes.contains(&"SCHEMA0001".to_string()),
        "{found:#?}"
    );
    assert!(found_codes.contains(&"DF001".to_string()), "{found:#?}");

    change(
        &mut session,
        &uri,
        3,
        "ADD TABLE \"cust\"\n  AREA \"Data\"\n",
    );
    let found = published(&session, &uri, Some(3));
    assert_eq!(found, Vec::<Value>::new(), "the fixed text has no finding");

    close(&mut session, &uri);
    let after_close = published(&session, &uri, None);
    assert_eq!(after_close, Vec::<Value>::new(), "a close empties the list");
}

#[test]
fn an_upper_case_extension_is_a_df_document_too() {
    let ws = Workspace::new();
    let mut session = Session::start(&ws.root);
    let path = ws.path("other/DB.DF");
    let uri = file_uri(&path);
    session.send(json!({
        "jsonrpc": "2.0", "method": "textDocument/didOpen",
        "params": {"textDocument": {"uri": uri, "languageId": "plaintext", "version": 1,
                                    "text": "ADD TABLE \"for\"\n"}}
    }));
    let found = published(&session, &uri, Some(1));
    assert_eq!(codes(&found), ["DF001"], "{found:#?}");
}

#[test]
fn an_unconfigured_df_is_linted_alone_and_a_configured_delta_reads_the_files_before_it() {
    let ws = Workspace::new();
    let mut session = Session::start(&ws.root);

    // The delta changes objects that `shop.df` declares: no SCHEMA0020 for them.
    let delta = open_df(&mut session, &ws.path("db/delta.df"), 1, DELTA);
    let found = published(&session, &delta, Some(1));
    assert_eq!(codes(&found), Vec::<String>::new(), "{found:#?}");

    // The same text in a file that no configuration names has no earlier file.
    let loose = open_df(&mut session, &ws.path("other/loose.df"), 1, DELTA);
    let found = published(&session, &loose, Some(1));
    assert!(
        codes(&found).contains(&"SCHEMA0020".to_string()),
        "an unconfigured delta is read alone: {found:#?}"
    );
}

#[test]
fn the_outline_has_tables_with_fields_and_indexes_sequences_updates_and_other_files_tables() {
    let ws = Workspace::new();
    let mut session = Session::start_with(&ws.root, capabilities());
    let shop = open_and_wait(&mut session, &ws.path("db/shop.df"), SHOP);
    let symbols = answer(
        &mut session,
        "textDocument/documentSymbol",
        json!({"textDocument": at(&shop)}),
    );
    let names: Vec<&str> = symbols
        .as_array()
        .unwrap()
        .iter()
        .map(|s| s["name"].as_str().unwrap())
        .collect();
    assert_eq!(names, ["cust", "next-cust"], "{symbols:#}");
    let cust = &symbols[0];
    let children: Vec<&str> = cust["children"]
        .as_array()
        .unwrap()
        .iter()
        .map(|s| s["name"].as_str().unwrap())
        .collect();
    assert_eq!(children, ["cust-num", "name", "by-num"]);
    assert_eq!(
        cust["selectionRange"]["start"],
        json!({"line": 0, "character": 10})
    );
    assert_eq!(cust["children"][0]["detail"], json!("integer"));
    assert_eq!(cust["children"][0]["range"]["start"]["line"], json!(5));

    let delta = open_and_wait(&mut session, &ws.path("db/delta.df"), DELTA);
    let symbols = answer(
        &mut session,
        "textDocument/documentSymbol",
        json!({"textDocument": at(&delta)}),
    );
    let names: Vec<&str> = symbols
        .as_array()
        .unwrap()
        .iter()
        .map(|s| s["name"].as_str().unwrap())
        .collect();
    assert_eq!(
        names,
        ["UPDATE FIELD cust.name", "cust", "UPDATE FIELD cust.name"]
    );
    assert_eq!(symbols[1]["detail"], json!("declared in another file"));
    let held: Vec<&str> = symbols[1]["children"]
        .as_array()
        .unwrap()
        .iter()
        .map(|s| s["name"].as_str().unwrap())
        .collect();
    assert_eq!(held, ["late", "by-late"]);
}

#[test]
fn a_client_with_no_symbol_tree_gets_a_list_with_container_names() {
    let ws = Workspace::new();
    let mut session = Session::start(&ws.root);
    let shop = open_and_wait(&mut session, &ws.path("db/shop.df"), SHOP);
    let symbols = answer(
        &mut session,
        "textDocument/documentSymbol",
        json!({"textDocument": at(&shop)}),
    );
    let rows = symbols.as_array().unwrap();
    assert_eq!(rows.len(), 5, "{symbols:#}");
    assert_eq!(rows[1]["name"], json!("cust-num"));
    assert_eq!(rows[1]["containerName"], json!("cust"));
    assert_eq!(rows[1]["location"]["uri"], json!(shop));
}

#[test]
fn each_directive_of_several_lines_and_the_footer_fold() {
    let ws = Workspace::new();
    let mut session = Session::start(&ws.root);
    let shop = open_and_wait(&mut session, &ws.path("db/shop.df"), SHOP);
    let folds = answer(
        &mut session,
        "textDocument/foldingRange",
        json!({"textDocument": at(&shop)}),
    );
    let ranges: Vec<(u64, u64)> = folds
        .as_array()
        .unwrap()
        .iter()
        .map(|f| {
            (
                f["startLine"].as_u64().unwrap(),
                f["endLine"].as_u64().unwrap(),
            )
        })
        .collect();
    // ADD TABLE (0-3), the two fields, the index, the sequence, and the footer.
    assert_eq!(
        ranges,
        [(0, 3), (5, 9), (11, 13), (15, 19), (21, 24), (26, 30)],
        "{folds}"
    );
}

#[test]
fn a_hover_on_a_table_and_a_field_name_gives_the_schema_text_with_the_validation() {
    let ws = Workspace::new();
    let mut session = Session::start(&ws.root);
    let shop = open_and_wait(&mut session, &ws.path("db/shop.df"), SHOP);
    let hover = |session: &mut Session, needle: &str, n: usize| {
        answer(
            session,
            "textDocument/hover",
            json!({"textDocument": at(&shop), "position": position(SHOP, needle, n, 2)}),
        )
    };
    let table = hover(&mut session, "\"cust\"", 0);
    let text = table["contents"]["value"].as_str().unwrap();
    assert!(text.contains("TABLE cust"), "{text}");
    assert!(text.contains("Validation: `cust-num > 0`"), "{text}");
    assert_eq!(table["range"]["start"], json!({"line": 0, "character": 10}));

    let field = hover(&mut session, "\"cust-num\"", 0);
    let text = field["contents"]["value"].as_str().unwrap();
    assert!(text.contains("FIELD cust.cust-num AS INTEGER"), "{text}");
    assert!(text.contains("Validation: `cust-num < 100`"), "{text}");
    assert!(text.contains("Message: `Under one hundred`"), "{text}");

    let nothing = answer(
        &mut session,
        "textDocument/hover",
        json!({"textDocument": at(&shop), "position": position(SHOP, "FORMAT", 0, 1)}),
    );
    assert_eq!(nothing, Value::Null, "an attribute has no hover");
}

#[test]
fn a_hover_in_a_delta_reads_the_files_before_it() {
    let ws = Workspace::new();
    let mut session = Session::start(&ws.root);
    let delta = open_and_wait(&mut session, &ws.path("db/delta.df"), DELTA);
    let hover = answer(
        &mut session,
        "textDocument/hover",
        json!({"textDocument": at(&delta), "position": position(DELTA, "\"name\"", 0, 2)}),
    );
    let text = hover["contents"]["value"].as_str().unwrap();
    assert!(text.contains("FIELD cust.name AS CHARACTER"), "{text}");
    assert!(
        text.contains("Label: `Customer name`"),
        "the last update wins: {text}"
    );
}

fn labels(result: &Value) -> Vec<String> {
    result["items"]
        .as_array()
        .unwrap_or_else(|| panic!("no items in {result}"))
        .iter()
        .map(|i| i["label"].as_str().unwrap().to_string())
        .collect()
}

#[test]
fn completion_offers_attributes_data_types_areas_and_yes_no() {
    let ws = Workspace::new();
    let mut session = Session::start(&ws.root);
    let text = "ADD TABLE \"a\"\n  AREA \"Data\"\n  ENCRYPTION yes\n\n\
        ADD FIELD \"f\" OF \"a\" AS integer\n  FORMAT \"9\"\n  \n\n\
        ADD FIELD \"g\" OF \"a\" AS \n\n\
        ADD TABLE \"b\"\n  AREA \n\n\
        ADD TABLE \"c\"\n  ENCRYPTION \n";
    let uri = open_and_wait(&mut session, &ws.path("other/loose.df"), text);
    let complete = |session: &mut Session, line: usize, character: usize| {
        answer(
            session,
            "textDocument/completion",
            json!({"textDocument": at(&uri),
                   "position": {"line": line, "character": character}}),
        )
    };
    let attributes = labels(&complete(&mut session, 6, 2));
    assert!(
        attributes.contains(&"MANDATORY".to_string()),
        "{attributes:?}"
    );
    assert!(
        !attributes.contains(&"FORMAT".to_string()),
        "FORMAT is there already"
    );
    let types = labels(&complete(&mut session, 8, 24));
    assert!(types.contains(&"integer".to_string()) && types.contains(&"character".to_string()));
    let areas = labels(&complete(&mut session, 11, 7));
    assert_eq!(areas, ["\"Data\""]);
    let flags = labels(&complete(&mut session, 14, 13));
    assert_eq!(flags, ["yes", "no"]);

    let item = &complete(&mut session, 11, 7)["items"][0];
    assert_eq!(item["textEdit"]["newText"], json!("\"Data\""));
    assert_eq!(
        item["textEdit"]["range"],
        json!({"start": {"line": 11, "character": 7}, "end": {"line": 11, "character": 7}})
    );
}

/// The tokens that the relative `data` holds: (line, text, type, modifiers).
fn decode(
    session: &Session,
    text: &str,
    data: &Value,
) -> Vec<(usize, String, String, Vec<String>)> {
    let legend = &session.initialized["result"]["capabilities"]["semanticTokensProvider"]["legend"];
    let word = |key: &str, at: u64| legend[key][at as usize].as_str().unwrap().to_string();
    let lines: Vec<&str> = text.split('\n').collect();
    let numbers: Vec<u64> = data
        .as_array()
        .unwrap()
        .iter()
        .map(|n| n.as_u64().unwrap())
        .collect();
    let (mut line, mut column) = (0usize, 0usize);
    numbers
        .chunks(5)
        .map(|t| {
            line += t[0] as usize;
            column = if t[0] == 0 {
                column + t[1] as usize
            } else {
                t[1] as usize
            };
            let name: String = lines[line]
                .chars()
                .skip(column)
                .take(t[2] as usize)
                .collect();
            let modifiers = (0..2)
                .filter(|bit| t[4] & (1 << bit) != 0)
                .map(|bit| word("tokenModifiers", bit))
                .collect();
            (line, name, word("tokenTypes", t[3]), modifiers)
        })
        .collect()
}

#[test]
fn the_names_have_semantic_tokens_and_an_add_declares_its_name() {
    let ws = Workspace::new();
    let mut session = Session::start_with(&ws.root, capabilities());
    let shop = open_and_wait(&mut session, &ws.path("db/shop.df"), SHOP);
    let result = answer(
        &mut session,
        "textDocument/semanticTokens/full",
        json!({"textDocument": at(&shop)}),
    );
    let tokens = decode(&session, SHOP, &result["data"]);
    let row = |line: usize, name: &str, kind: &str, declares: bool| {
        (
            line,
            name.to_string(),
            kind.to_string(),
            if declares {
                vec!["declaration".to_string()]
            } else {
                vec![]
            },
        )
    };
    assert_eq!(
        tokens,
        [
            row(0, "cust", "table", true),
            row(5, "cust-num", "databaseField", true),
            row(5, "cust", "table", false),
            row(11, "name", "databaseField", true),
            row(11, "cust", "table", false),
            row(15, "by-num", "index", true),
            row(15, "cust", "table", false),
            row(19, "cust-num", "databaseField", false),
            row(21, "next-cust", "sequence", true),
        ]
    );

    // The delta form and the range form answer with the same facts.
    let delta = answer(
        &mut session,
        "textDocument/semanticTokens/full/delta",
        json!({"textDocument": at(&shop), "previousResultId": "none"}),
    );
    assert_eq!(delta["data"], result["data"]);
    let range = answer(
        &mut session,
        "textDocument/semanticTokens/range",
        json!({"textDocument": at(&shop),
               "range": {"start": {"line": 15, "character": 0}, "end": {"line": 16, "character": 0}}}),
    );
    let in_range = decode(&session, SHOP, &range["data"]);
    assert_eq!(
        in_range,
        [
            row(15, "by-num", "index", true),
            row(15, "cust", "table", false)
        ]
    );
}

#[test]
fn a_request_that_a_df_document_does_not_serve_gets_null() {
    let ws = Workspace::new();
    let mut session = Session::start(&ws.root);
    let shop = open_and_wait(&mut session, &ws.path("db/shop.df"), SHOP);
    let position = position(SHOP, "\"cust\"", 0, 2);
    for (method, params) in [
        (
            "textDocument/definition",
            json!({"textDocument": at(&shop), "position": position}),
        ),
        (
            "textDocument/codeAction",
            json!({"textDocument": at(&shop),
                   "range": {"start": position, "end": position},
                   "context": {"diagnostics": []}}),
        ),
    ] {
        let result = answer(&mut session, method, params);
        assert_eq!(result, Value::Null, "{method}");
    }
}

#[test]
fn a_request_about_a_df_that_is_not_open_gets_null() {
    let ws = Workspace::new();
    let mut session = Session::start(&ws.root);
    let uri = file_uri(&ws.path("db/shop.df"));
    for method in [
        "textDocument/documentSymbol",
        "textDocument/foldingRange",
        "textDocument/hover",
    ] {
        let result = answer(
            &mut session,
            method,
            json!({"textDocument": at(&uri), "position": {"line": 0, "character": 0}}),
        );
        assert_eq!(result, Value::Null, "{method}");
    }
}

#[test]
fn an_unsaved_df_feeds_its_own_diagnostics_only_until_the_file_is_saved() {
    let ws = Workspace::new();
    let mut session = Session::start(&ws.root);
    let program = ws.path("a.p");
    let program_uri = file_uri(&program);
    session.open(
        &program,
        "FOR EACH cust NO-LOCK:\n  DISPLAY cust.name.\nEND.\n",
    );
    let before = published(&session, &program_uri, None);
    assert_eq!(codes(&before), Vec::<String>::new(), "{before:#?}");

    // The buffer of the schema drops the field, and is not saved.
    let shop = ws.path("db/shop.df");
    let without = SHOP.replace(
        "ADD FIELD \"name\" OF \"cust\" AS character\n  FORMAT \"x(20)\"\n  ORDER 20\n\n",
        "",
    );
    assert_ne!(without, SHOP);
    let uri = open_df(&mut session, &shop, 1, &without);
    published(&session, &uri, Some(1));
    // Its own diagnostics read the buffer, which the disk does not hold.
    change(
        &mut session,
        &uri,
        2,
        &format!("ADD TABLE \"for\"\n\n{without}"),
    );
    let own = published(&session, &uri, Some(2));
    assert_eq!(
        codes(&own),
        ["DF001"],
        "the findings are those of the buffer: {own:#?}"
    );
    // Any edit of the program shows what the analysis reads: the schema of the disk.
    session.send(json!({
        "jsonrpc": "2.0", "method": "textDocument/didChange",
        "params": {"textDocument": {"uri": program_uri, "version": 2},
                   "contentChanges": [{"text": "FOR EACH cust NO-LOCK:\n  DISPLAY cust.name.\nEND.\n\n"}]}
    }));
    let after_edit = published(&session, &program_uri, Some(2));
    assert_eq!(
        codes(&after_edit),
        Vec::<String>::new(),
        "the unsaved schema buffer changed nothing for the program"
    );

    // Saved: the file changes on disk and the client says so.
    std::fs::write(&shop, &without).unwrap();
    session.send(json!({
        "jsonrpc": "2.0", "method": "workspace/didChangeWatchedFiles",
        "params": {"changes": [{"uri": file_uri(&shop), "type": 2}]}
    }));
    let saved = session.wait_for(|m| {
        m["method"] == "textDocument/publishDiagnostics"
            && m["params"]["uri"] == program_uri
            && m["params"]["diagnostics"]
                .as_array()
                .is_some_and(|d| !d.is_empty())
    });
    let saved = saved["params"]["diagnostics"].as_array().unwrap().clone();
    assert!(
        codes(&saved).contains(&"LINT0003".to_string()),
        "{saved:#?}"
    );
}

#[test]
fn a_save_of_the_schema_lints_the_open_deltas_again() {
    let ws = Workspace::new();
    let mut session = Session::start(&ws.root);
    let delta = open_df(&mut session, &ws.path("db/delta.df"), 1, DELTA);
    assert_eq!(
        codes(&published(&session, &delta, Some(1))),
        Vec::<String>::new()
    );

    // `shop.df` loses the field that the delta updates.
    let shop = ws.path("db/shop.df");
    let without = SHOP.replace(
        "ADD FIELD \"name\" OF \"cust\" AS character\n  FORMAT \"x(20)\"\n  ORDER 20\n\n",
        "",
    );
    std::fs::write(&shop, without).unwrap();
    session.send(json!({
        "jsonrpc": "2.0", "method": "workspace/didChangeWatchedFiles",
        "params": {"changes": [{"uri": file_uri(&shop), "type": 2}]}
    }));
    let again = published(&session, &delta, None);
    assert!(
        codes(&again).contains(&"SCHEMA0020".to_string()),
        "{again:#?}"
    );
}

/// The answer of the `outline` tool for `path`, as text.
fn outline_tool(session: &mut Session, path: &str) -> String {
    let answer = answer(
        session,
        "oxabl/tool",
        json!({"tool": "outline", "path": path}),
    );
    answer.to_string()
}

#[test]
fn a_df_document_is_never_an_open_buffer() {
    let ws = Workspace::new();
    let mut session = Session::start(&ws.root);
    let probe = "PROCEDURE dfprobe:\nEND PROCEDURE.\n";

    // A control: the tools read the unsaved text of an open ABL buffer, so a
    // buffer that holds `probe` is seen. Without this the test below could not fail.
    std::fs::write(ws.path("b.p"), "MESSAGE \"disk\".\n").unwrap();
    session.open(&ws.path("b.p"), probe);
    let control = outline_tool(&mut session, "b.p");
    assert!(
        control.contains("dfprobe"),
        "the tools read an open ABL buffer: {control}"
    );

    // The text of the `.df` document is unsaved and is never a buffer: the tools
    // read the file on disk.
    let path = ws.path("db/shop.df");
    let uri = open_df(&mut session, &path, 1, probe);
    published(&session, &uri, Some(1));
    let outline = outline_tool(&mut session, "db/shop.df");
    assert!(
        !outline.contains("dfprobe"),
        "the unsaved text of a .df document reached the tools: {outline}"
    );
}

#[test]
fn the_server_serves_at_most_256_df_documents_and_the_oldest_stops() {
    let ws = Workspace::new();
    let mut session = Session::start(&ws.root);
    let mut first = String::new();
    for n in 0..257 {
        let path = ws.path(&format!("many/f{n}.df"));
        let uri = open_df(&mut session, &path, 1, "ADD TABLE \"t\"\n  AREA \"Data\"\n");
        if n == 0 {
            first = uri;
        }
    }
    let result = answer(
        &mut session,
        "textDocument/documentSymbol",
        json!({"textDocument": at(&first)}),
    );
    assert_eq!(
        result,
        Value::Null,
        "the oldest document is no longer served"
    );
    let last = file_uri(&ws.path("many/f256.df"));
    let result = answer(
        &mut session,
        "textDocument/documentSymbol",
        json!({"textDocument": at(&last)}),
    );
    assert_eq!(result.as_array().map(Vec::len), Some(1), "{result}");
}

#[test]
fn a_change_of_a_schema_file_with_an_upper_case_extension_reaches_the_analysis() {
    let ws = Workspace::new();
    let config = "[workspace]\nname = \"shop\"\n[workspace.schema]\nfiles = [\"db/SHOP.DF\"]\n";
    std::fs::write(ws.path("oxabl.toml"), config).unwrap();
    std::fs::write(ws.path("db/SHOP.DF"), SHOP).unwrap();
    let mut session = Session::start(&ws.root);
    let program = ws.path("a.p");
    let program_uri = file_uri(&program);
    session.open(
        &program,
        "FOR EACH cust NO-LOCK:\n  DISPLAY cust.name.\nEND.\n",
    );
    assert_eq!(
        codes(&published(&session, &program_uri, None)),
        Vec::<String>::new()
    );

    let without = SHOP.replace(
        "ADD FIELD \"name\" OF \"cust\" AS character\n  FORMAT \"x(20)\"\n  ORDER 20\n\n",
        "",
    );
    std::fs::write(ws.path("db/SHOP.DF"), without).unwrap();
    session.send(json!({
        "jsonrpc": "2.0", "method": "workspace/didChangeWatchedFiles",
        "params": {"changes": [{"uri": file_uri(&ws.path("db/SHOP.DF")), "type": 2}]}
    }));
    let saved = session.wait_for(|m| {
        m["method"] == "textDocument/publishDiagnostics"
            && m["params"]["uri"] == program_uri
            && m["params"]["diagnostics"]
                .as_array()
                .is_some_and(|d| !d.is_empty())
    });
    assert!(
        codes(saved["params"]["diagnostics"].as_array().unwrap()).contains(&"LINT0003".to_string()),
        "{saved:#}"
    );
}

// The workers: at most one lint for each document, two lints at a time, a fold
// that is kept, and a parse that never runs on the main loop. A text carries the
// test markers of a worker (`OXABL-TEST-HOLD`, `OXABL-TEST-COUNT` and
// `OXABL-TEST-PANIC` at `lsp.df-lint` and `lsp.df-parse`, test builds only).

const LINT_COUNT: &str = "OXABL-TEST-COUNT:lsp.df-lint";
const STARTED: &str = "oxabl-test: df lint started";
const DONE: &str = "oxabl-test: df lint done";
const PARSE_HELD: &str = "oxabl-test: df parse held";
const PARSE_MADE: &str = "oxabl-test: df parse made";

/// A table whose description holds `markers`, and `tag`, so that each version of a
/// document has its own text.
fn marked(markers: &str, tag: usize) -> String {
    format!("ADD TABLE \"cust\"\n  AREA \"Data\"\n  DESCRIPTION \"{markers} v{tag}\"\n")
}

fn log_lines(session: &Session, needle: &str) -> Vec<String> {
    session
        .stderr()
        .lines()
        .filter(|line| line.contains(needle))
        .map(str::to_string)
        .collect()
}

/// Wait until the server has logged `count` lines with `needle`.
#[track_caller]
fn wait_for_lines(session: &Session, needle: &str, count: usize) {
    let end = std::time::Instant::now() + std::time::Duration::from_secs(60);
    while log_lines(session, needle).len() < count {
        assert!(
            std::time::Instant::now() < end,
            "the server logged {} of {count} lines `{needle}`: {}",
            log_lines(session, needle).len(),
            session.stderr()
        );
        std::thread::sleep(std::time::Duration::from_millis(25));
    }
}

/// The versions of every publication for `uri` that arrive within `quiet` of the
/// last one, after `until` has been seen.
fn publications_until(session: &Session, uri: &str, until: i32) -> Vec<i64> {
    let mut seen = Vec::new();
    loop {
        let message = session.wait_for(|m| {
            m["method"] == "textDocument/publishDiagnostics" && m["params"]["uri"] == uri
        });
        let version = message["params"]["version"].as_i64().unwrap();
        seen.push(version);
        if version == i64::from(until) {
            return seen;
        }
    }
}

#[test]
fn many_edits_during_a_held_lint_start_at_most_one_more_lint_for_the_document() {
    let ws = Workspace::new();
    let mut session = Session::start(&ws.root);
    let path = ws.path("other/held.df");
    let held = marked(&format!("{LINT_COUNT} OXABL-TEST-HOLD:lsp.df-lint@3000"), 1);
    let uri = open_df(&mut session, &path, 1, &held);
    wait_for_lines(&session, STARTED, 1);

    // Each edit is later than the debounce window of the buffers (200 ms), so each
    // one makes its lint due while the first lint holds.
    for version in 2..=6 {
        std::thread::sleep(std::time::Duration::from_millis(300));
        change(
            &mut session,
            &uri,
            version,
            &marked(LINT_COUNT, version as usize),
        );
    }
    let seen = publications_until(&session, &uri, 6);
    assert_eq!(seen, [6], "only the newest version is published: {seen:?}");
    let started = log_lines(&session, STARTED);
    assert_eq!(
        started.len(),
        2,
        "the held lint and one more for the newest text: {started:#?}"
    );
    assert!(started[1].contains("version 6"), "{started:#?}");
}

#[test]
fn a_lint_of_an_old_version_is_never_published_after_a_newer_one() {
    let ws = Workspace::new();
    let mut session = Session::start(&ws.root);
    let path = ws.path("other/stale.df");
    let held = marked(&format!("{LINT_COUNT} OXABL-TEST-HOLD:lsp.df-lint@1500"), 1);
    let uri = open_df(&mut session, &path, 1, &held);
    wait_for_lines(&session, STARTED, 1);
    change(&mut session, &uri, 2, &marked(LINT_COUNT, 2));

    let seen = publications_until(&session, &uri, 2);
    assert_eq!(seen, [2], "the held lint of version 1 is dropped: {seen:?}");
    // Nothing of version 1 comes after.
    while let Some(message) = session.try_next(std::time::Duration::from_millis(500)) {
        if message["method"] == "textDocument/publishDiagnostics" && message["params"]["uri"] == uri
        {
            assert_eq!(message["params"]["version"], json!(2), "{message}");
        }
    }
}

#[test]
fn at_most_two_lints_run_at_a_time_for_all_documents() {
    let ws = Workspace::new();
    let mut session = Session::start(&ws.root);
    let held = format!("{LINT_COUNT} OXABL-TEST-HOLD:lsp.df-lint@2500");
    let uris: Vec<String> = (0..4)
        .map(|n| {
            open_df(
                &mut session,
                &ws.path(&format!("other/c{n}.df")),
                1,
                &marked(&held, n),
            )
        })
        .collect();
    wait_for_lines(&session, STARTED, 2);
    std::thread::sleep(std::time::Duration::from_millis(800));
    assert_eq!(
        log_lines(&session, STARTED).len(),
        2,
        "two lints hold, two wait: {}",
        session.stderr()
    );
    // The four lints end in some order: wait for all four publications.
    let mut waiting: std::collections::HashSet<&String> = uris.iter().collect();
    while !waiting.is_empty() {
        let message = session.wait_for(|m| {
            m["method"] == "textDocument/publishDiagnostics"
                && uris.iter().any(|uri| m["params"]["uri"] == *uri)
        });
        waiting.retain(|uri| message["params"]["uri"] != **uri);
    }
    assert_eq!(log_lines(&session, STARTED).len(), 4);
}

#[test]
fn the_fold_of_the_files_before_a_delta_is_made_once_until_one_of_them_changes() {
    let ws = Workspace::new();
    let mut session = Session::start(&ws.root);
    let delta = ws.path("db/delta.df");
    let with = |tag: usize| format!("{DELTA}\n{}", marked(LINT_COUNT, tag));

    let uri = open_df(&mut session, &delta, 1, &with(1));
    published(&session, &uri, Some(1));
    change(&mut session, &uri, 2, &with(2));
    published(&session, &uri, Some(2));

    // `shop.df` changes on disk and the client says so.
    let shop = ws.path("db/shop.df");
    std::fs::write(&shop, format!("{SHOP}\n")).unwrap();
    session.send(json!({
        "jsonrpc": "2.0", "method": "workspace/didChangeWatchedFiles",
        "params": {"changes": [{"uri": file_uri(&shop), "type": 2}]}
    }));
    wait_for_lines(&session, DONE, 3);

    let folded: Vec<String> = log_lines(&session, DONE)
        .iter()
        .map(|line| line.rsplit(" folded ").next().unwrap().to_string())
        .collect();
    assert_eq!(
        folded,
        ["1 files", "0 files", "1 files"],
        "the second lint reads the fold of the first, the third reads the changed file: {}",
        session.stderr()
    );
}

#[test]
fn a_lint_that_panics_publishes_an_empty_list_with_its_version_and_says_so() {
    let ws = Workspace::new();
    let mut session = Session::start(&ws.root);
    let path = ws.path("other/panic.df");
    let uri = open_df(
        &mut session,
        &path,
        1,
        "ADD TABLE \"for\"\n  AREA \"Data\"\n",
    );
    assert_eq!(codes(&published(&session, &uri, Some(1))), ["DF001"]);

    change(
        &mut session,
        &uri,
        2,
        &marked("OXABL-TEST-PANIC:lsp.df-lint", 2),
    );
    let after = published(&session, &uri, Some(2));
    assert_eq!(
        after,
        Vec::<Value>::new(),
        "the findings of version 1 are gone"
    );
    assert!(
        session.stderr().contains("the .df lint of") && session.stderr().contains("panicked"),
        "{}",
        session.stderr()
    );
}

#[test]
fn a_request_for_an_abl_document_is_answered_while_a_df_parse_is_held() {
    let ws = Workspace::new();
    let mut session = Session::start_with(&ws.root, capabilities());
    let hold = "OXABL-TEST-HOLD:lsp.df-parse@4000 OXABL-TEST-COUNT:lsp.df-parse";
    let uri = open_df(&mut session, &ws.path("other/big.df"), 1, &marked(hold, 1));
    wait_for_lines(&session, PARSE_HELD, 1);

    // The document has no parse yet: its request waits for it.
    let waiting = session.next_request_id();
    session.send(
        json!({"jsonrpc": "2.0", "id": waiting, "method": "textDocument/documentSymbol",
                        "params": {"textDocument": at(&uri)}}),
    );

    let program = ws.path("a.p");
    session.open(&program, "PROCEDURE p:\nEND PROCEDURE.\n");
    let started = std::time::Instant::now();
    let symbols = answer(
        &mut session,
        "textDocument/documentSymbol",
        json!({"textDocument": at(&file_uri(&program))}),
    );
    assert!(
        started.elapsed() < std::time::Duration::from_millis(2500),
        "the request waited for the parse: {:?}",
        started.elapsed()
    );
    assert!(symbols.is_array(), "{symbols}");

    // When the parse ends, the waiting request is answered with the outline.
    let late = session.wait_for(|m| m["id"] == json!(waiting));
    let late = late["result"].as_array().unwrap();
    assert_eq!(late[0]["name"], json!("cust"), "{late:?}");
}

#[test]
fn while_a_new_text_is_parsed_a_request_is_answered_from_the_last_parsed_text() {
    let ws = Workspace::new();
    let mut session = Session::start_with(&ws.root, capabilities());
    let path = ws.path("other/edit.df");
    let uri = open_df(
        &mut session,
        &path,
        1,
        "ADD TABLE \"before\"\n  AREA \"Data\"\n",
    );
    let first = answer(
        &mut session,
        "textDocument/documentSymbol",
        json!({"textDocument": at(&uri)}),
    );
    assert_eq!(first[0]["name"], json!("before"), "{first}");

    let hold = "OXABL-TEST-HOLD:lsp.df-parse@4000 OXABL-TEST-COUNT:lsp.df-parse";
    change(&mut session, &uri, 2, &marked(hold, 2));
    wait_for_lines(&session, PARSE_HELD, 1);
    let started = std::time::Instant::now();
    let stale = answer(
        &mut session,
        "textDocument/documentSymbol",
        json!({"textDocument": at(&uri)}),
    );
    assert_eq!(
        stale[0]["name"],
        json!("before"),
        "the last parsed text: {stale}"
    );
    let tokens = answer(
        &mut session,
        "textDocument/semanticTokens/full",
        json!({"textDocument": at(&uri)}),
    );
    assert!(tokens["data"].is_array(), "{tokens}");
    assert!(
        started.elapsed() < std::time::Duration::from_millis(2500),
        "a request waited for the parse: {:?}",
        started.elapsed()
    );

    // The tokens that the client was given are of the old text: it must ask again.
    session.wait_for(|m| m["method"] == "workspace/semanticTokens/refresh");
    let now = answer(
        &mut session,
        "textDocument/documentSymbol",
        json!({"textDocument": at(&uri)}),
    );
    assert_eq!(now[0]["name"], json!("cust"), "{now}");
}

#[test]
fn the_parse_models_of_the_oldest_documents_go_and_a_request_parses_them_again() {
    let ws = Workspace::new();
    let mut session = Session::start_with(&ws.root, capabilities());
    // Ten documents, each with a request that waits for its first parse: the first
    // two lose their model for the bound of eight.
    let count = "OXABL-TEST-COUNT:lsp.df-parse";
    let uris: Vec<String> = (0..10)
        .map(|n| {
            let text = format!("ADD TABLE \"t{n}\"\n  AREA \"Data\"\n  DESCRIPTION \"{count}\"\n");
            let uri = open_df(&mut session, &ws.path(&format!("other/m{n}.df")), 1, &text);
            let symbols = answer(
                &mut session,
                "textDocument/documentSymbol",
                json!({"textDocument": at(&uri)}),
            );
            assert_eq!(symbols[0]["name"], json!(format!("t{n}")), "{symbols}");
            uri
        })
        .collect();
    assert_eq!(log_lines(&session, PARSE_MADE).len(), 10);

    // The newest document keeps its model: no parse.
    let newest = answer(
        &mut session,
        "textDocument/documentSymbol",
        json!({"textDocument": at(&uris[9])}),
    );
    assert_eq!(newest[0]["name"], json!("t9"), "{newest}");
    assert_eq!(log_lines(&session, PARSE_MADE).len(), 10);

    // The oldest has none: its request waits for a parse, and gets its answer.
    let oldest = answer(
        &mut session,
        "textDocument/documentSymbol",
        json!({"textDocument": at(&uris[0])}),
    );
    assert_eq!(oldest[0]["name"], json!("t0"), "{oldest}");
    let made = log_lines(&session, PARSE_MADE);
    assert_eq!(made.len(), 11, "{made:#?}");
    assert!(made[10].contains("m0.df"), "{made:#?}");

    // It is the newest model now, so asking again parses nothing.
    answer(
        &mut session,
        "textDocument/foldingRange",
        json!({"textDocument": at(&uris[0])}),
    );
    assert_eq!(log_lines(&session, PARSE_MADE).len(), 11);
}

/// Ask for the outline of the document `m<n>` and say which table it names.
fn outline_name(session: &mut Session, uri: &str) -> Value {
    let symbols = answer(
        session,
        "textDocument/documentSymbol",
        json!({"textDocument": at(uri)}),
    );
    symbols[0]["name"].clone()
}

/// The models go in the order of their last use, not in the order that they were
/// made: only a request can keep the oldest one.
#[test]
fn a_request_keeps_the_model_of_a_document_that_the_bound_would_drop() {
    let ws = Workspace::new();
    let mut session = Session::start_with(&ws.root, capabilities());
    let count = "OXABL-TEST-COUNT:lsp.df-parse";
    let open_counted = |session: &mut Session, n: usize| {
        let text = format!("ADD TABLE \"t{n}\"\n  AREA \"Data\"\n  DESCRIPTION \"{count}\"\n");
        let uri = open_df(session, &ws.path(&format!("other/m{n}.df")), 1, &text);
        assert_eq!(outline_name(session, &uri), json!(format!("t{n}")));
        uri
    };
    // Eight documents fill the bound. `m0` was made first, then it is used again.
    let uris: Vec<String> = (0..8).map(|n| open_counted(&mut session, n)).collect();
    assert_eq!(log_lines(&session, PARSE_MADE).len(), 8);
    assert_eq!(outline_name(&mut session, &uris[0]), json!("t0"));
    assert_eq!(log_lines(&session, PARSE_MADE).len(), 8, "m0 had a model");

    // A ninth model drops the one that was used the longest time ago: `m1`.
    open_counted(&mut session, 8);
    assert_eq!(log_lines(&session, PARSE_MADE).len(), 9);
    assert_eq!(outline_name(&mut session, &uris[0]), json!("t0"));
    assert_eq!(
        log_lines(&session, PARSE_MADE).len(),
        9,
        "m0 kept its model, as it was used after m1"
    );
    assert_eq!(outline_name(&mut session, &uris[1]), json!("t1"));
    let made = log_lines(&session, PARSE_MADE);
    assert_eq!(made.len(), 10, "m1 lost its model: {made:#?}");
    assert!(made[9].contains("m1.df"), "{made:#?}");
}

/// A parse that fails while the text changes leaves the waiting request to the
/// parse of the new text, which is already on its way.
#[test]
fn a_failed_parse_of_an_old_text_does_not_answer_null_when_a_newer_text_is_parsing() {
    let ws = Workspace::new();
    let mut session = Session::start_with(&ws.root, capabilities());
    let marks = "OXABL-TEST-HOLD:lsp.df-parse@1500 OXABL-TEST-PANIC:lsp.df-parse \
                 OXABL-TEST-COUNT:lsp.df-parse";
    let uri = open_df(
        &mut session,
        &ws.path("other/stale.df"),
        1,
        &marked(marks, 1),
    );
    wait_for_lines(&session, PARSE_HELD, 1);
    let waiting = session.next_request_id();
    session.send(
        json!({"jsonrpc": "2.0", "id": waiting, "method": "textDocument/documentSymbol",
               "params": {"textDocument": at(&uri)}}),
    );
    // The text that panics is gone, and the parse of the new one waits for the place.
    change(&mut session, &uri, 2, &marked("", 2));
    let late = session.wait_for(|m| m["id"] == json!(waiting));
    assert_eq!(late["result"][0]["name"], json!("cust"), "{late}");
}

/// A model that the bound drops while a parse of newer text runs: the tokens that
/// the client was given are of the old text, and the new parse refreshes them.
#[test]
fn the_tokens_of_a_document_that_lost_its_model_are_refreshed_when_its_parse_ends() {
    let ws = Workspace::new();
    let mut session = Session::start_with(&ws.root, capabilities());
    let uri = open_df(&mut session, &ws.path("other/a.df"), 1, &marked("", 1));
    assert_eq!(outline_name(&mut session, &uri), json!("cust"));
    let hold = "OXABL-TEST-HOLD:lsp.df-parse@2500 OXABL-TEST-COUNT:lsp.df-parse";
    change(&mut session, &uri, 2, &marked(hold, 2));
    wait_for_lines(&session, PARSE_HELD, 1);
    let tokens = answer(
        &mut session,
        "textDocument/semanticTokens/full",
        json!({"textDocument": at(&uri)}),
    );
    assert!(tokens["data"].is_array(), "{tokens}");

    // Eight other documents push the model of `a.df` out while its parse is held.
    for n in 0..8 {
        let other = open_df(
            &mut session,
            &ws.path(&format!("other/b{n}.df")),
            1,
            &marked("", n),
        );
        assert_eq!(outline_name(&mut session, &other), json!("cust"));
    }
    session.wait_for(|m| m["method"] == "workspace/semanticTokens/refresh");
    assert_eq!(outline_name(&mut session, &uri), json!("cust"));
}

/// The folds of a `.df` stop at the `rangeLimit` of the client, as those of an ABL
/// file do, and the first ones stay.
#[test]
fn the_folds_of_a_df_stop_at_the_range_limit_of_the_client() {
    let ws = Workspace::new();
    let text: String = (0..6)
        .map(|n| format!("ADD TABLE \"t{n}\"\n  AREA \"Data\"\n  DUMP-NAME \"t{n}\"\n\n"))
        .collect();
    let folds_of = |capabilities: Value| {
        let mut session = Session::start_with(&ws.root, capabilities);
        let uri = open_df(&mut session, &ws.path("other/folds.df"), 1, &text);
        answer(
            &mut session,
            "textDocument/foldingRange",
            json!({"textDocument": at(&uri)}),
        )
    };
    let all = folds_of(capabilities());
    let all = all.as_array().unwrap();
    assert_eq!(all.len(), 6, "{all:?}");

    let mut limited = capabilities();
    limited["textDocument"]["foldingRange"] = json!({"rangeLimit": 4});
    let limited = folds_of(limited);
    assert_eq!(limited.as_array().unwrap(), &all[..4], "{limited}");
}

#[test]
fn a_request_that_waits_for_a_parse_that_panics_gets_null_and_the_server_says_so() {
    let ws = Workspace::new();
    let mut session = Session::start_with(&ws.root, capabilities());
    let marks = "OXABL-TEST-HOLD:lsp.df-parse@1500 OXABL-TEST-PANIC:lsp.df-parse \
                 OXABL-TEST-COUNT:lsp.df-parse";
    let uri = open_df(&mut session, &ws.path("other/bad.df"), 1, &marked(marks, 1));
    wait_for_lines(&session, PARSE_HELD, 1);

    // The document has no model and its parse is held: the request waits, and the
    // parse then panics.
    let symbols = answer(
        &mut session,
        "textDocument/documentSymbol",
        json!({"textDocument": at(&uri)}),
    );
    assert_eq!(symbols, Value::Null);
    assert!(
        session.stderr().contains("the parse of the .df document"),
        "{}",
        session.stderr()
    );

    // The server still serves the others.
    let other = open_df(&mut session, &ws.path("other/good.df"), 1, &marked("", 1));
    let symbols = answer(
        &mut session,
        "textDocument/documentSymbol",
        json!({"textDocument": at(&other)}),
    );
    assert_eq!(symbols[0]["name"], json!("cust"), "{symbols}");
}

const WORKER_PANIC: &str = "OXABL-TEST-PANIC:lsp.df-worker";

#[test]
fn a_lint_worker_that_panics_outside_the_guard_still_frees_its_place() {
    let ws = Workspace::new();
    let mut session = Session::start(&ws.root);
    // Two workers die at their start, where `catch_panic` does not reach. Each
    // held a place of the two that lints may use.
    for n in 0..2 {
        let path = ws.path(&format!("other/dead{n}.df"));
        let uri = open_df(&mut session, &path, 1, &marked(WORKER_PANIC, n));
        assert_eq!(published(&session, &uri, Some(1)), Vec::<Value>::new());
    }
    let uri = open_df(
        &mut session,
        &ws.path("other/alive.df"),
        1,
        "ADD TABLE \"for\"\n  AREA \"Data\"\n",
    );
    assert_eq!(codes(&published(&session, &uri, Some(1))), ["DF001"]);
}

#[test]
fn a_parse_worker_that_panics_outside_the_guard_still_frees_its_place() {
    let ws = Workspace::new();
    let mut session = Session::start_with(&ws.root, capabilities());
    for n in 0..2 {
        let path = ws.path(&format!("other/dead{n}.df"));
        let uri = open_df(&mut session, &path, 1, &marked(WORKER_PANIC, n));
        let symbols = answer(
            &mut session,
            "textDocument/documentSymbol",
            json!({"textDocument": at(&uri)}),
        );
        assert_eq!(symbols, Value::Null);
    }
    let uri = open_df(&mut session, &ws.path("other/alive.df"), 1, &marked("", 1));
    let symbols = answer(
        &mut session,
        "textDocument/documentSymbol",
        json!({"textDocument": at(&uri)}),
    );
    assert_eq!(symbols[0]["name"], json!("cust"), "{symbols}");
}

#[test]
fn a_document_that_the_bound_drops_is_no_longer_a_df_document() {
    let ws = Workspace::new();
    let mut session = Session::start(&ws.root);
    // Its URI does not end in `.df`: only its language makes it one.
    let first = "untitled:Untitled-1";
    session.send(json!({
        "jsonrpc": "2.0", "method": "textDocument/didOpen",
        "params": {"textDocument": {"uri": first, "languageId": "df", "version": 1,
                                    "text": "add table \"t\"\n"}}
    }));
    let options = json!({"tabSize": 2, "insertSpaces": true});
    let before = answer(
        &mut session,
        "textDocument/formatting",
        json!({"textDocument": at(first), "options": options}),
    );
    assert_eq!(
        before[0]["newText"],
        json!("ADD TABLE \"t\"\n\n"),
        "an open df document is formatted as a df"
    );

    for n in 0..256 {
        open_df(
            &mut session,
            &ws.path(&format!("many/g{n}.df")),
            1,
            "ADD TABLE \"t\"\n",
        );
    }
    // The one that the bound dropped is a stranger to the server: an ABL request
    // about a document that is not open gets the empty list of edits.
    let after = answer(
        &mut session,
        "textDocument/formatting",
        json!({"textDocument": at(first), "options": options}),
    );
    assert_eq!(after, json!([]), "the dropped document left the df set");
}

/// A session whose client takes the dynamic registration of the file watch and,
/// when `accept`, answers it as an editor does.
fn start_watching(ws: &Workspace, accept: bool) -> Session {
    let params = json!({"capabilities": {
        "workspace": {"didChangeWatchedFiles": {"dynamicRegistration": accept}}
    }});
    let (mut session, early) = Session::start_with_params(&ws.root, params);
    if accept {
        let request = early
            .into_iter()
            .find(|m| m["method"] == json!("client/registerCapability"))
            .unwrap_or_else(|| {
                session.wait_for(|m| m["method"] == json!("client/registerCapability"))
            });
        session.send(json!({"jsonrpc": "2.0", "id": request["id"], "result": null}));
    }
    session
}

fn save(session: &mut Session, uri: &str) {
    session.send(json!({
        "jsonrpc": "2.0", "method": "textDocument/didSave",
        "params": {"textDocument": {"uri": uri}}
    }));
}

#[test]
fn a_save_lints_again_only_for_a_client_that_does_not_watch_the_files() {
    // A client with no watch: the save is the only sign, so it lints again.
    let ws = Workspace::new();
    let mut session = start_watching(&ws, false);
    let uri = open_df(
        &mut session,
        &ws.path("other/s.df"),
        1,
        &marked(LINT_COUNT, 1),
    );
    published(&session, &uri, Some(1));
    save(&mut session, &uri);
    wait_for_lines(&session, STARTED, 2);

    // A client that watches the files sends the event of the file itself, and the
    // save adds nothing: the text is the one that the last lint read.
    let ws = Workspace::new();
    let mut session = start_watching(&ws, true);
    let uri = open_df(
        &mut session,
        &ws.path("other/s.df"),
        1,
        &marked(LINT_COUNT, 1),
    );
    published(&session, &uri, Some(1));
    save(&mut session, &uri);
    std::thread::sleep(std::time::Duration::from_millis(800));
    assert_eq!(
        log_lines(&session, STARTED).len(),
        1,
        "{}",
        session.stderr()
    );
    // The server is alive and lints an edit.
    change(&mut session, &uri, 2, &marked(LINT_COUNT, 2));
    published(&session, &uri, Some(2));
    assert_eq!(log_lines(&session, STARTED).len(), 2);
}

#[test]
fn a_lint_of_an_earlier_open_of_the_same_document_is_dropped() {
    let ws = Workspace::new();
    let mut session = Session::start(&ws.root);
    let path = ws.path("other/again.df");
    // The first open has a finding and a lint that holds. The editor closes the
    // document and opens it again at the same version with another text.
    let old = format!(
        "ADD TABLE \"for\"\n  DESCRIPTION \"{LINT_COUNT} OXABL-TEST-HOLD:lsp.df-lint@1500\"\n"
    );
    let uri = open_df(&mut session, &path, 1, &old);
    wait_for_lines(&session, STARTED, 1);
    close(&mut session, &uri);
    open_df(&mut session, &path, 1, &marked(LINT_COUNT, 1));

    // The job table runs one lint of a document at a time, so the new open waits
    // for the held lint. That lint ends first, and its result is dropped for its
    // open number. The first publication of version 1 is that of the new text,
    // which is clean.
    let found = published(&session, &uri, Some(1));
    assert_eq!(found, Vec::<Value>::new(), "the new text has no finding");
    // Nothing of the first open is published after that.
    wait_for_lines(&session, DONE, 2);
    while let Some(message) = session.try_next(std::time::Duration::from_millis(500)) {
        if message["method"] == "textDocument/publishDiagnostics" && message["params"]["uri"] == uri
        {
            assert_eq!(message["params"]["diagnostics"], json!([]), "{message}");
        }
    }
}

// The rules that say what the workspace does with a name read the last
// workspace pass, and only when a client asked for usage.

const USAGE_CONFIG: &str = "[workspace]\nname = \"shop\"\n\
    [workspace.schema]\nfiles = [\"db/shop.df\"]\n\
    [workspace.lint]\nenable = [\"schema\"]\n";

const CUSTOMERS: &str = "ADD TABLE \"customer\"\n  AREA \"Data\"\n\n\
    ADD FIELD \"CustNum\" OF \"customer\" AS integer\n  ORDER 10\n\n\
    ADD FIELD \"CustName\" OF \"customer\" AS character\n  ORDER 20\n\n\
    ADD FIELD \"Region\" OF \"customer\" AS character\n  ORDER 30\n\n\
    ADD INDEX \"CustNum\" ON \"customer\"\n  AREA \"Data\"\n  UNIQUE\n  PRIMARY\n  \
    INDEX-FIELD \"CustNum\" ASCENDING\n\n";

const REDUNDANT: &str = "ADD INDEX \"Region\" ON \"customer\"\n  AREA \"Data\"\n  \
    INDEX-FIELD \"Region\" ASCENDING\n\n\
    ADD INDEX \"RegionNum\" ON \"customer\"\n  AREA \"Data\"\n  \
    INDEX-FIELD \"Region\" ASCENDING\n  INDEX-FIELD \"CustNum\" ASCENDING\n\n.\n";

fn usage_workspace(schema: &str, programs: &[(&str, &str)]) -> Workspace {
    let dir = tempfile::tempdir().unwrap();
    let root = oxabl_common::canonical_path(dir.path()).unwrap();
    let mut files: Vec<(&str, &str)> = vec![("oxabl.toml", USAGE_CONFIG), ("db/shop.df", schema)];
    files.extend_from_slice(programs);
    for (name, text) in files {
        let path = root.join(name);
        std::fs::create_dir_all(path.parent().unwrap()).unwrap();
        std::fs::write(path, text).unwrap();
    }
    Workspace { _dir: dir, root }
}

fn ask_usage(session: &mut Session) {
    answer(session, "oxabl/tableUsage", json!({"table": "customer"}));
}

/// The messages of the findings of `code` that the lint of `text` published.
fn messages(session: &mut Session, path: &Path, text: &str, code: &str) -> Vec<String> {
    let uri = open_df(session, path, 1, text);
    published(session, &uri, Some(1))
        .iter()
        .filter(|d| d["code"] == json!(code))
        .map(|d| d["message"].as_str().unwrap().to_string())
        .collect()
}

#[test]
fn a_new_name_that_an_abbreviation_in_the_workspace_means_names_the_place_of_the_use() {
    let base = format!("{CUSTOMERS}.\n");
    let ws = usage_workspace(
        &base,
        &[(
            "a.p",
            "FIND FIRST customer NO-LOCK.\nDISPLAY customer.CustNum.\nDISPLAY customer.CustNa.\n",
        )],
    );
    let edited =
        format!("{CUSTOMERS}ADD FIELD \"CustNa\" OF \"customer\" AS character\n  ORDER 40\n\n.\n");
    let mut session = Session::start(&ws.root);
    // With no usage asked for, the message is the plain one.
    let plain = messages(&mut session, &ws.path("db/shop.df"), &edited, "DF012");
    assert_eq!(plain.len(), 1, "{plain:?}");
    assert!(!plain[0].contains("would break"), "{plain:?}");

    ask_usage(&mut session);
    let uri = file_uri(&ws.path("db/shop.df"));
    change(&mut session, &uri, 2, &edited);
    let found = published(&session, &uri, Some(2));
    let message = found
        .iter()
        .find(|d| d["code"] == json!("DF012"))
        .map(|d| d["message"].as_str().unwrap().to_string())
        .unwrap_or_else(|| panic!("{found:#?}"));
    assert!(
        message.ends_with("; 1 use would break, such as a.p:3"),
        "{message}"
    );
}

#[test]
fn a_redundant_index_says_whether_a_search_of_the_workspace_chooses_it() {
    let schema = format!("{CUSTOMERS}{REDUNDANT}");
    for (program, ending) in [
        (
            "FOR EACH customer NO-LOCK BY customer.Region:\nEND.\n",
            "; a search of the workspace chooses it, so check the access before you drop it",
        ),
        (
            "FIND FIRST customer WHERE customer.CustNum = 1 NO-LOCK.\n",
            ", and no search of the workspace chooses it",
        ),
    ] {
        let ws = usage_workspace(&schema, &[("a.p", program)]);
        let mut session = Session::start(&ws.root);
        let plain = messages(&mut session, &ws.path("db/shop.df"), &schema, "DF008");
        assert_eq!(plain.len(), 1, "{plain:?}");
        assert!(
            plain[0].ends_with("so `Region` adds no access path"),
            "{plain:?}"
        );

        ask_usage(&mut session);
        let uri = file_uri(&ws.path("db/shop.df"));
        change(&mut session, &uri, 2, &schema);
        let found = published(&session, &uri, Some(2));
        let message = found
            .iter()
            .find(|d| d["code"] == json!("DF008"))
            .map(|d| d["message"].as_str().unwrap().to_string())
            .unwrap_or_else(|| panic!("{found:#?}"));
        assert!(message.ends_with(ending), "{message}");
    }
}

#[test]
fn a_dynamic_query_hides_the_claim_that_no_search_chooses_an_index() {
    let schema = format!("{CUSTOMERS}{REDUNDANT}");
    let dynamic = "DEFINE VARIABLE h AS HANDLE NO-UNDO.\nCREATE QUERY h.\n\
                   h:QUERY-PREPARE(\"FOR EACH customer\").\n";
    let ws = usage_workspace(&schema, &[("a.p", dynamic)]);
    let mut session = Session::start(&ws.root);
    ask_usage(&mut session);
    let found = messages(&mut session, &ws.path("db/shop.df"), &schema, "DF008");
    assert_eq!(found.len(), 1, "{found:?}");
    assert!(
        found[0].ends_with("so `Region` adds no access path"),
        "{found:?}"
    );
}

#[test]
fn a_drop_of_an_object_that_the_code_uses_names_the_place_once_a_pass_has_run() {
    // The pass reads the schema on disk; the document holds the delta that
    // drops what the pass saw.
    let base = format!("{CUSTOMERS}ADD SEQUENCE \"NextCust\"\n  INITIAL 0\n\n.\n");
    let program = "DEFINE VARIABLE i AS INT64 NO-UNDO.\n\
                   FIND FIRST customer NO-LOCK.\n\
                   DISPLAY customer.Region.\n\
                   i = NEXT-VALUE(NextCust).\n";
    let ws = usage_workspace(&base, &[("a.p", program)]);
    let edited = format!(
        "{CUSTOMERS}ADD SEQUENCE \"NextCust\"\n  INITIAL 0\n\n\
         DROP FIELD \"Region\" OF \"customer\"\n\n\
         DROP FIELD \"CustName\" OF \"customer\"\n\n\
         DROP SEQUENCE \"NextCust\"\n\n.\n"
    );
    let mut session = Session::start(&ws.root);
    // Before any pass the rule has no uses to read and is silent.
    let silent = messages(&mut session, &ws.path("db/shop.df"), &edited, "DF013");
    assert!(silent.is_empty(), "{silent:?}");

    ask_usage(&mut session);
    let uri = file_uri(&ws.path("db/shop.df"));
    change(&mut session, &uri, 2, &edited);
    let found = published(&session, &uri, Some(2));
    let messages: Vec<String> = found
        .iter()
        .filter(|d| d["code"] == json!("DF013"))
        .map(|d| d["message"].as_str().unwrap().to_string())
        .collect();
    // The field and the sequence are used; `CustName` is not, so it gives no
    // finding.
    assert_eq!(messages.len(), 2, "{found:#?}");
    assert!(
        messages[0].starts_with(
            "`DROP FIELD \"Region\" OF \"customer\"` drops a field that 1 place of the code uses, \
             such as a.p:3"
        ),
        "{messages:?}"
    );
    assert!(
        messages[1].starts_with(
            "`DROP SEQUENCE \"NextCust\"` drops a sequence that 1 place of the code uses, such as \
             a.p:4"
        ),
        "{messages:?}"
    );
}

#[test]
fn a_saved_delta_that_is_configured_no_longer_names_its_uses() {
    // The documented limit: the uses are those of the last pass, and once the
    // pass has loaded the saved delta, the dropped object is no longer in its
    // schema, so the rule is silent. `oxabl db check --against` gives the uses.
    let program = "FIND FIRST customer NO-LOCK.\nDISPLAY customer.Region.\n";
    let base = format!("{CUSTOMERS}.\n");
    let ws = usage_workspace(&base, &[("a.p", program)]);
    let config = USAGE_CONFIG.replace("\"db/shop.df\"", "\"db/shop.df\", \"db/delta.df\"");
    std::fs::write(ws.path("oxabl.toml"), config).unwrap();
    std::fs::write(ws.path("db/delta.df"), ".\n").unwrap();
    let delta = "DROP FIELD \"Region\" OF \"customer\"\n\n.\n";
    let mut session = Session::start(&ws.root);
    let path = ws.path("db/delta.df");
    let uri = open_df(&mut session, &path, 1, delta);
    published(&session, &uri, Some(1));
    ask_usage(&mut session);
    change(&mut session, &uri, 2, delta);
    let unsaved = published(&session, &uri, Some(2));
    assert_eq!(
        codes(&unsaved).iter().filter(|c| *c == "DF013").count(),
        1,
        "{unsaved:#?}"
    );

    // The person saves the delta.
    std::fs::write(&path, delta).unwrap();
    session.send(json!({
        "jsonrpc": "2.0", "method": "workspace/didChangeWatchedFiles",
        "params": {"changes": [{"uri": uri, "type": 2}]}
    }));
    // The pass has loaded the delta when the field is no longer in its schema.
    let deadline = std::time::Instant::now() + std::time::Duration::from_secs(30);
    loop {
        let usage = answer(
            &mut session,
            "oxabl/fieldUsage",
            json!({"table": "customer", "field": "Region"}),
        );
        if usage["field"].is_null() {
            break;
        }
        assert!(
            std::time::Instant::now() < deadline,
            "the pass did not load the delta: {usage}"
        );
        std::thread::sleep(std::time::Duration::from_millis(50));
    }
    change(&mut session, &uri, 3, delta);
    let saved = published(&session, &uri, Some(3));
    assert_eq!(
        codes(&saved).iter().filter(|c| *c == "DF013").count(),
        0,
        "{saved:#?}"
    );
}
