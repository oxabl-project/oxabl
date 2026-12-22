//! A project with one database gives the same answers through `oxabl lsp`, in
//! each way of configuring it: the hover, navigation, completion, lenses, usage,
//! schema, tool and impact answers, and the published diagnostics.
//!
//! See `common/parity.rs` for the fixture and `OXABL_PARITY_BLESS`.

use std::collections::BTreeMap;
use std::io::BufReader;
use std::path::Path;
use std::time::{Duration, Instant};

use oxabl_daemon_protocol::{Registration, method};
use serde_json::{Value, json};

use crate::common::parity::{
    Config, MULTI_DATABASE, ONE_NAME, Project, SOURCES, TWO_FILES, TWO_NAMES_ONE_FILE,
    TWO_NAMES_TWO_STEMS, stable,
};
use crate::daemon_cli_smoke::{connect, send_handshake, try_read_frame, write_frame};
use crate::session::{Launch, Session, file_uri};

const SCHEMA_FILES: &[&str] = &["schema/base.df", "schema/changes.df"];

/// The tables that the usage requests and tools ask about.
const TABLES: &[&str] = &[
    "customer",
    "ledger.customer",
    "audit.customer",
    "cust",
    "inv",
    "invline",
    "warehouse",
    "_file",
    "dictdb._file",
    "absent",
];

/// Where hover, definition and references are asked: the file, the line, the text
/// on that line and the offset of the cursor in that text.
const PLACES: &[(&str, usize, &str, usize)] = &[
    ("src/names.p", 2, "inc/defs.i", 0),
    ("src/names.p", 6, "customer", 0),
    ("src/names.p", 7, "ledger.customer", 0),
    ("src/names.p", 7, "ledger.customer", 7),
    ("src/names.p", 9, "Region", 0),
    ("src/names.p", 10, "other.customer", 0),
    ("src/names.p", 10, "other.customer", 6),
    ("src/names.p", 13, "dictdb._file", 0),
    ("src/names.p", 13, "dictdb._file", 7),
    ("src/names.p", 13, "_file-name", 0),
    ("src/names.p", 17, "cust", 0),
    ("src/names.p", 17, "Reg ", 0),
    ("src/names.p", 18, "CustNam", 0),
    ("src/names.p", 21, "inv", 0),
    ("src/names.p", 22, "amount", 0),
    ("src/names.p", 24, "total", 0),
    ("src/names.p", 26, "zzz", 0),
    ("src/names.p", 28, "seqcust", 0),
    ("src/names.p", 29, "seqinv", 0),
    ("src/names.p", 29, "ledger", 0),
    ("src/names.p", 30, "seqcust", 0),
    ("src/names.p", 32, "cust", 0),
    ("src/names.p", 34, "ledger.cust", 7),
    ("src/names.p", 37, "Phone", 0),
    ("src/post.p", 3, "CustName", 0),
    ("src/post.p", 6, "Balance", 0),
    ("src/post.p", 18, "amount", 0),
    ("src/post.p", 20, "OF invoice", 3),
    ("src/post.p", 22, "qty", 0),
    ("src/post.p", 31, "seqinv", 0),
    ("src/post.p", 32, "src/report.p", 0),
    ("src/report.p", 3, "invline", 0),
    ("src/report.p", 22, "Region", 0),
    ("src/report.p", 25, "WhCode", 0),
    ("app/Orders.cls", 6, "src/post.p", 0),
    ("app/Orders.cls", 13, "CustNum", 0),
    ("inc/defs.i", 1, "invoice", 0),
    ("inc/defs.i", 2, "customer", 0),
    ("schema/base.df", 6, "customer", 0),
    ("schema/base.df", 1, "seqcust", 0),
];

/// Completion at the end of each text, in a document that is not on disk.
const TYPED: &[&str] = &[
    "FIND FIRST ",
    "FIND FIRST ledger.",
    "FIND FIRST ledger.cu",
    "FIND FIRST dictdb._",
    "FIND FIRST other.",
    "DISPLAY customer.",
    "DISPLAY ledger.customer.",
    "DISPLAY cust.",
    "DISPLAY inv.",
    "DISPLAY other.customer.",
    "DISPLAY dictdb._file.",
    "DEFINE VARIABLE x LIKE ",
    "MESSAGE NEXT-VALUE(",
    "MESSAGE NEXT-VALUE(seqcust, ",
    "FOR EACH invoice, FIRST customer OF ",
];

/// One editor session over a project, and the diagnostics it was sent.
pub(crate) struct Editor {
    session: Session,
    pub(crate) diagnostics: BTreeMap<String, Value>,
}

impl Editor {
    pub(crate) fn open(root: &Path, multi_database: bool) -> Editor {
        let capabilities = json!({
            "general": {"positionEncodings": ["utf-16"]},
            "textDocument": {
                "codeLens": {"dynamicRegistration": false},
                "inlayHint": {},
                "codeAction": {"codeActionLiteralSupport": {
                    "codeActionKind": {"valueSet": ["quickfix", "source"]}
                }},
                "completion": {"completionItem": {
                    "snippetSupport": true,
                    "insertReplaceSupport": true,
                    "labelDetailsSupport": true
                }},
                "rename": {"prepareSupport": true}
            }
        });
        // No installation of the person's machine may add names to an answer.
        let gate = if multi_database { "1" } else { "" };
        let launch = Launch {
            env: &[("DLC", ""), ("PROPATH", ""), (MULTI_DATABASE, gate)],
            ..Launch::default()
        };
        let params = json!({
            "capabilities": capabilities,
            "initializationOptions": {
                "referenceLenses": {"enable": true},
                "inlayHints": {"parameters": true}
            }
        });
        let session = Session::launch_with(root, params, launch, |_| {});
        Editor {
            session: session.await_initialize().0,
            diagnostics: BTreeMap::new(),
        }
    }

    /// Keep the diagnostics of `message`, when it holds them.
    fn note(diagnostics: &mut BTreeMap<String, Value>, message: &Value) {
        if message["method"] == "textDocument/publishDiagnostics" {
            let uri = message["params"]["uri"]
                .as_str()
                .expect("a URI")
                .to_string();
            diagnostics.insert(uri, message["params"]["diagnostics"].clone());
        }
    }

    /// The result or the error that `method` answers with.
    pub(crate) fn ask(&mut self, method: &str, params: Value) -> Value {
        let id = self.session.next_request_id();
        self.session
            .send(json!({"jsonrpc": "2.0", "id": id, "method": method, "params": params}));
        let Editor {
            session,
            diagnostics,
        } = self;
        let answer = session.wait_for(|message| {
            Editor::note(diagnostics, message);
            message["id"] == json!(id) && message.get("method").is_none()
        });
        match answer.get("error") {
            Some(error) => json!({"error": error}),
            None => answer["result"].clone(),
        }
    }

    pub(crate) fn notify(&mut self, method: &str, params: Value) {
        self.session
            .send(json!({"jsonrpc": "2.0", "method": method, "params": params}));
    }

    /// Open `path` with `text` and wait for its diagnostics.
    pub(crate) fn show(&mut self, path: &Path, text: &str) {
        let uri = file_uri(path);
        let language = if uri.ends_with(".df") { "df" } else { "abl" };
        self.notify(
            "textDocument/didOpen",
            json!({"textDocument": {
                "uri": uri, "languageId": language, "version": 1, "text": text
            }}),
        );
        let Editor {
            session,
            diagnostics,
        } = self;
        session.wait_for(|message| {
            Editor::note(diagnostics, message);
            message["method"] == "textDocument/publishDiagnostics"
                && message["params"]["uri"] == json!(uri)
        });
    }

    /// Read what the server still sends, until it is quiet.
    pub(crate) fn drain(&mut self) {
        while let Some(message) = self.session.try_next(Duration::from_secs(1)) {
            Editor::note(&mut self.diagnostics, &message);
        }
    }

    /// The answers of the daemon to `oxabl/impact`, which `oxabl lsp` does not
    /// forward.
    pub(crate) fn impacts(&self, root: &Path, subjects: &[Value]) -> String {
        let bytes = std::fs::read(self.session.registration_path()).expect("a registration");
        let registration: Registration = serde_json::from_slice(&bytes).expect("a registration");
        let mut stream = connect(&registration).expect("connect to the daemon");
        stream
            .set_read_timeout(Some(Duration::from_secs(60)))
            .expect("set a bounded read");
        send_handshake(&mut stream, 0, root);
        let mut reader = BufReader::new(stream);
        let answer_to = |reader: &mut BufReader<_>, id: usize| -> Value {
            loop {
                let frame = try_read_frame(reader).expect("an answer of the daemon");
                let message: Value = serde_json::from_str(&frame).expect("JSON");
                if message["id"] == json!(id) && message.get("method").is_none() {
                    return message;
                }
            }
        };
        answer_to(&mut reader, 0);
        let mut transcript = String::new();
        for (index, subject) in subjects.iter().enumerate() {
            let request = json!({
                "jsonrpc": "2.0", "id": index + 1, "method": method::IMPACT,
                "params": {"subject": subject}
            });
            write_frame(reader.get_mut(), &request.to_string());
            let answer = answer_to(&mut reader, index + 1);
            entry(&mut transcript, &subject.to_string(), &answer);
        }
        transcript
    }
}

/// One labelled answer of a golden.
pub(crate) fn entry(transcript: &mut String, label: &str, answer: &Value) {
    let pretty = serde_json::to_string_pretty(&stable(answer)).expect("JSON");
    transcript.push_str(&format!("## {label}\n{pretty}\n"));
}

/// The position `shift` characters into `needle` on line `line` (from 1).
pub(crate) fn position(text: &str, line: usize, needle: &str, shift: usize) -> Value {
    let content = text.lines().nth(line - 1).expect("the line exists");
    let column = content
        .find(needle)
        .unwrap_or_else(|| panic!("no `{needle}` on line {line}: {content}"));
    json!({"line": line - 1, "character": column + shift})
}

/// The range of the whole of `text`.
pub(crate) fn whole(text: &str) -> Value {
    json!({
        "start": {"line": 0, "character": 0},
        "end": {"line": text.lines().count(), "character": 0}
    })
}

fn usage(editor: &mut Editor, project: &mut Project) {
    let mut transcript = String::new();
    for table in TABLES {
        for method in ["oxabl/tableUsage", "oxabl/indexUsage"] {
            let answer = editor.ask(method, json!({"table": table}));
            entry(&mut transcript, &format!("{method} {table}"), &answer);
        }
    }
    for (table, field) in [
        ("customer", "Region"),
        ("ledger.customer", "Region"),
        ("cust", "Reg"),
        ("customer", "CustNam"),
        ("invline", "amount"),
        ("dictdb._file", "_file-name"),
    ] {
        let answer = editor.ask("oxabl/fieldUsage", json!({"table": table, "field": field}));
        entry(
            &mut transcript,
            &format!("oxabl/fieldUsage {table} {field}"),
            &answer,
        );
    }
    for table in TABLES {
        for tool in ["effects", "table_usage", "index_usage", "field_usage"] {
            let mut arguments = json!({"tool": tool, "table": table});
            if tool == "field_usage" {
                arguments["field"] = json!("CustNum");
            }
            let answer = editor.ask("oxabl/tool", arguments);
            entry(
                &mut transcript,
                &format!("oxabl/tool {tool} {table}"),
                &answer,
            );
        }
    }
    project.golden("lsp-usage.txt", &transcript);
}

/// The code lenses of `uri`, resolved, once every usage is known.
pub(crate) fn lenses(editor: &mut Editor, uri: &str) -> Value {
    let deadline = Instant::now() + Duration::from_secs(60);
    loop {
        let listed = editor.ask(
            "textDocument/codeLens",
            json!({"textDocument": {"uri": uri}}),
        );
        let resolved: Vec<Value> = listed
            .as_array()
            .map(|lenses| {
                lenses
                    .iter()
                    .map(|lens| editor.ask("codeLens/resolve", lens.clone()))
                    .collect()
            })
            .unwrap_or_default();
        let resolved = Value::Array(resolved);
        if !resolved.to_string().contains("usage not known yet") {
            return resolved;
        }
        assert!(
            Instant::now() < deadline,
            "the usage never became known: {resolved}"
        );
        std::thread::sleep(Duration::from_millis(100));
    }
}

fn documents(editor: &mut Editor, project: &mut Project) {
    let mut transcript = String::new();
    for name in SOURCES.iter().chain(SCHEMA_FILES) {
        let text = project.read(name);
        let uri = file_uri(&project.path(name));
        let document = json!({"uri": uri});
        let answer = lenses(editor, &uri);
        entry(&mut transcript, &format!("codeLens {name}"), &answer);
        let answer = editor.ask(
            "textDocument/inlayHint",
            json!({"textDocument": document, "range": whole(&text)}),
        );
        entry(&mut transcript, &format!("inlayHint {name}"), &answer);
        let answer = editor.ask(
            "textDocument/semanticTokens/full",
            json!({"textDocument": document}),
        );
        transcript.push_str(&format!("## semanticTokens {name}\n{}\n", answer["data"]));
    }
    project.golden("lsp-documents.txt", &transcript);
}

fn navigation(editor: &mut Editor, project: &mut Project) {
    let mut transcript = String::new();
    for &(name, line, needle, shift) in PLACES {
        let params = json!({
            "textDocument": {"uri": file_uri(&project.path(name))},
            "position": position(&project.read(name), line, needle, shift),
            "context": {"includeDeclaration": true}
        });
        for method in ["hover", "definition", "references"] {
            let answer = editor.ask(&format!("textDocument/{method}"), params.clone());
            let label = format!("{method} {name}:{line} `{needle}`+{shift}");
            entry(&mut transcript, &label, &answer);
        }
    }
    for query in ["", "cust", "inv", "seq", "ledger"] {
        let answer = editor.ask("workspace/symbol", json!({"query": query}));
        entry(
            &mut transcript,
            &format!("workspace/symbol `{query}`"),
            &answer,
        );
    }
    project.golden("lsp-navigation.txt", &transcript);
}

fn edits(editor: &mut Editor, project: &mut Project) {
    let mut transcript = String::new();
    for &(name, line, needle) in &[
        ("src/rename.p", 1, "iCount"),
        ("src/names.p", 6, "customer"),
        ("src/names.p", 9, "Region"),
        ("src/names.p", 28, "seqcust"),
    ] {
        let target = json!({
            "textDocument": {"uri": file_uri(&project.path(name))},
            "position": position(&project.read(name), line, needle, 0),
        });
        let answer = editor.ask("textDocument/prepareRename", target.clone());
        entry(&mut transcript, &format!("prepareRename {needle}"), &answer);
        for new_name in ["cust", "inv", "customer", "iTotal"] {
            let mut params = target.clone();
            params["newName"] = json!(new_name);
            let answer = editor.ask("textDocument/rename", params);
            entry(
                &mut transcript,
                &format!("rename {needle} {new_name}"),
                &answer,
            );
        }
    }
    for name in SOURCES.iter().chain(SCHEMA_FILES) {
        let uri = file_uri(&project.path(name));
        let context = json!({
            "diagnostics": editor.diagnostics.get(&uri).cloned().unwrap_or_else(|| json!([]))
        });
        let answer = editor.ask(
            "textDocument/codeAction",
            json!({
                "textDocument": {"uri": uri},
                "range": whole(&project.read(name)),
                "context": context
            }),
        );
        entry(&mut transcript, &format!("codeAction {name}"), &answer);
    }
    project.golden("lsp-edits.txt", &transcript);
}

fn schema(editor: &mut Editor, project: &mut Project) {
    let mut transcript = String::new();
    let tree = editor.ask("oxabl/schema", json!({}));
    entry(&mut transcript, "oxabl/schema", &tree);
    let answer = editor.ask("oxabl/schema", json!({"attributes": true}));
    entry(&mut transcript, "oxabl/schema with attributes", &answer);
    let databases = tree["answer"]["databases"]
        .as_array()
        .or_else(|| tree["databases"].as_array())
        .unwrap_or_else(|| panic!("no databases: {tree}"));
    for database in databases {
        for table in ["customer", "cust", "invline", "absent"] {
            let answer = editor.ask(
                "oxabl/schemaTable",
                json!({"database": database["uri"], "table": table}),
            );
            let label = format!("oxabl/schemaTable {} {table}", database["name"]);
            entry(&mut transcript, &label, &answer);
        }
    }
    let changed = project.config.files.last().expect("a schema file");
    for (label, proposal) in [
        ("delta", json!({"delta": project.delta()})),
        (
            "files",
            json!({"files": [{
                "path": project.path(changed).to_string_lossy(),
                "text": format!("{}\n{}", project.read(changed), project.delta())
            }]}),
        ),
    ] {
        let answer = editor.ask("oxabl/whatIf", proposal);
        entry(&mut transcript, &format!("oxabl/whatIf {label}"), &answer);
    }
    project.golden("lsp-schema.txt", &transcript);
}

fn completion(editor: &mut Editor, project: &mut Project) {
    let mut transcript = String::new();
    let uri = file_uri(&project.path("src/typing.p"));
    editor.show(&project.path("src/typing.p"), "");
    for (index, typed) in TYPED.iter().enumerate() {
        editor.notify(
            "textDocument/didChange",
            json!({
                "textDocument": {"uri": uri, "version": index + 2},
                "contentChanges": [{"text": typed}]
            }),
        );
        let answer = editor.ask(
            "textDocument/completion",
            json!({
                "textDocument": {"uri": uri},
                "position": {"line": 0, "character": typed.len()}
            }),
        );
        assert!(answer.get("error").is_none(), "`{typed}`: {answer}");
        let Some(items) = answer["items"].as_array() else {
            transcript.push_str(&format!("## completion `{typed}`\n{answer}\n"));
            continue;
        };
        transcript.push_str(&format!(
            "## completion `{typed}` incomplete={}\n",
            answer["isIncomplete"]
        ));
        for item in items {
            let mut item = stable(item);
            // The id of the snapshot that the list came from: how many the server
            // made before it depends on timing.
            if let Some(base) = item.pointer_mut("/data/base") {
                *base = json!("{volatile}");
            }
            transcript.push_str(&format!("{item}\n"));
        }
    }
    project.golden("lsp-completion.txt", &transcript);
}

fn impact(editor: &mut Editor, project: &mut Project) {
    let tables = TABLES
        .iter()
        .map(|name| json!({"kind": "table", "name": name}));
    let sequences = ["seqcust", "seqinv", "ledger.seqinv"]
        .map(|name| json!({"kind": "sequence", "name": name}));
    let files = ["src/report.p", "src/post.p", "inc/defs.i", "schema/base.df"]
        .map(|name| json!({"kind": "file", "path": project.path(name).to_string_lossy()}));
    let subjects: Vec<Value> = tables.chain(sequences).chain(files).collect();
    let transcript = editor.impacts(project.root(), &subjects);
    project.golden("lsp-impact.txt", &transcript);
}

fn check(config: Config) {
    let mut project = Project::new(config);
    let mut editor = Editor::open(project.root(), project.config.multi_database);
    // The first usage request waits for the workspace pass, so every later answer
    // comes from a whole pass.
    usage(&mut editor, &mut project);
    for name in SOURCES.iter().chain(SCHEMA_FILES) {
        let text = project.read(name);
        editor.show(&project.path(name), &text);
    }
    documents(&mut editor, &mut project);
    navigation(&mut editor, &mut project);
    edits(&mut editor, &mut project);
    schema(&mut editor, &mut project);
    impact(&mut editor, &mut project);
    editor.drain();
    let mut transcript = String::new();
    for (uri, diagnostics) in &editor.diagnostics {
        entry(&mut transcript, uri, diagnostics);
    }
    project.golden("lsp-diagnostics.txt", &transcript);
    completion(&mut editor, &mut project);
    project.finish();
}

#[test]
fn two_schema_files_and_no_database_name() {
    check(TWO_FILES);
}

#[test]
fn one_database_name_and_its_file() {
    check(ONE_NAME);
}

#[test]
fn two_database_names_and_the_file_of_one() {
    check(TWO_NAMES_ONE_FILE);
}

#[test]
fn two_database_names_and_two_files_that_name_neither() {
    check(TWO_NAMES_TWO_STEMS);
}

#[test]
fn two_schema_files_and_no_database_name_with_the_mode_allowed() {
    check(TWO_FILES.with_multi_database());
}

#[test]
fn one_database_name_and_its_file_with_the_mode_allowed() {
    check(ONE_NAME.with_multi_database());
}

#[test]
fn two_database_names_and_the_file_of_one_with_the_mode_allowed() {
    check(TWO_NAMES_ONE_FILE.with_multi_database());
}

#[test]
fn two_database_names_and_two_files_that_name_neither_with_the_mode_allowed() {
    check(TWO_NAMES_TWO_STEMS.with_multi_database());
}
