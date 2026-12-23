//! The answers of `oxabl lsp` for a project with two databases. Each one is
//! there, names a table with its database where the code uses one, and reaches
//! no lookup of one database (the test build panics on one, and the server
//! answers that request with an error). The fixture is
//! `common/two_databases.rs`.

use serde_json::{Value, json};

use crate::common::two_databases::{SCHEMA_FILES, SOURCES, TwoDatabases};
use crate::one_database_parity_lsp::{Editor, lenses, position, whole};
use crate::session::file_uri;

struct Server {
    project: TwoDatabases,
    editor: Editor,
}

impl Server {
    fn start() -> Server {
        let project = TwoDatabases::new();
        let editor = Editor::open(project.root());
        Server { project, editor }
    }

    /// The answer to `method`, a result or a refusal, never a failed analysis.
    #[track_caller]
    fn ask(&mut self, method: &str, params: Value) -> Value {
        let answer = self.editor.ask(method, params);
        not_failed(method, &answer);
        answer
    }

    fn open_all(&mut self) {
        for name in SOURCES.iter().chain(SCHEMA_FILES) {
            let text = self.project.read(name);
            self.editor.show(&self.project.path(name), &text);
        }
    }

    fn uri(&self, name: &str) -> String {
        file_uri(&self.project.path(name))
    }

    fn at(&self, name: &str, line: usize, needle: &str, shift: usize) -> Value {
        json!({
            "textDocument": {"uri": self.uri(name)},
            "position": position(&self.project.read(name), line, needle, shift),
            "context": {"includeDeclaration": true}
        })
    }
}

#[track_caller]
fn not_failed(label: &str, answer: &Value) {
    let text = answer.to_string();
    for sign in ["panicked", "lookup of one database", "internal error"] {
        assert!(!text.contains(sign), "{label}: {text}");
    }
}

#[track_caller]
fn contains(answer: &Value, wanted: &str) {
    let text = answer.to_string();
    assert!(text.contains(wanted), "no {wanted:?} in: {text}");
}

#[test]
fn the_usage_requests_and_tools_answer_for_each_database() {
    let mut server = Server::start();
    for table in ["dba.acct", "dbb.acct"] {
        for method in ["oxabl/tableUsage", "oxabl/indexUsage"] {
            let answer = server.ask(method, json!({"table": table}));
            assert_eq!(answer["table"], table, "{method}: {answer}");
            contains(&answer, "src/read.p");
        }
        for tool in ["effects", "table_usage", "index_usage", "field_usage"] {
            let mut arguments = json!({"tool": tool, "table": table});
            if tool == "field_usage" {
                arguments["field"] = json!("ka");
            }
            let answer = server.ask("oxabl/tool", arguments);
            contains(&answer, table);
        }
    }
    for tool in ["effects", "table_usage", "index_usage", "field_usage"] {
        let mut arguments = json!({"tool": tool, "table": "acct"});
        if tool == "field_usage" {
            arguments["field"] = json!("ka");
        }
        let answer = server.ask("oxabl/tool", arguments);
        contains(&answer, "Ask with one of: `dba.acct`, `dbb.acct`");
    }
    let field = server.ask(
        "oxabl/fieldUsage",
        json!({"table": "dbb.acct", "field": "kb"}),
    );
    contains(&field, "inc/defs.i");
}

#[test]
fn navigation_goes_to_the_declaration_of_its_database() {
    let mut server = Server::start();
    server.open_all();
    for (name, line, needle, shift, database) in [
        ("src/read.p", 5, "dba.acct", 4, "dba"),
        ("src/read.p", 7, "dbb.acct", 4, "dbb"),
        ("src/read.p", 8, "kb", 0, "dbb"),
        ("inc/defs.i", 2, "acct", 0, "dbb"),
        ("src/read.p", 11, "seqa", 0, "dba"),
        ("src/read.p", 11, "seqb", 0, "dbb"),
    ] {
        let params = server.at(name, line, needle, shift);
        let file = format!("schema/{database}.df");
        let definition = server.ask("textDocument/definition", params.clone());
        assert_eq!(
            definition[0]["uri"],
            server.uri(&file),
            "{needle}: {definition}"
        );
        let references = server.ask("textDocument/references", params.clone());
        contains(&references, &server.uri(&file));
        contains(&references, &server.uri(name));
        let hover = server.ask("textDocument/hover", params.clone());
        if !needle.starts_with("seq") {
            contains(&hover, &format!("{database}."));
        }
        server.ask("textDocument/prepareRename", params.clone());
        let mut rename = params;
        rename["newName"] = json!("zzz");
        server.ask("textDocument/rename", rename);
    }

    // A plain name of a table that both databases hold means either.
    let params = server.at("src/names.p", 1, "acct", 0);
    let definition = server.ask("textDocument/definition", params.clone());
    contains(&definition, &server.uri("schema/dba.df"));
    contains(&definition, &server.uri("schema/dbb.df"));
    let hover = server.ask("textDocument/hover", params);
    contains(&hover, "dba.acct");
    contains(&hover, "dbb.acct");

    let in_df = server.at("schema/dbb.df", 5, "acct", 0);
    contains(&server.ask("textDocument/hover", in_df.clone()), "kbidx");
    let references = server.ask("textDocument/references", in_df);
    contains(&references, &server.uri("src/read.p"));
    for query in ["", "acct", "seq"] {
        server.ask("workspace/symbol", json!({"query": query}));
    }
}

#[test]
fn every_document_has_its_answers_and_findings() {
    let mut server = Server::start();
    server.open_all();
    let mut used = String::new();
    for name in SOURCES.iter().chain(SCHEMA_FILES) {
        let text = server.project.read(name);
        let uri = server.uri(name);
        let document = json!({"uri": uri});
        let lens = lenses(&mut server.editor, &uri);
        not_failed(name, &lens);
        used.push_str(&lens.to_string());
        server.ask(
            "textDocument/inlayHint",
            json!({"textDocument": document, "range": whole(&text)}),
        );
        let tokens = server.ask(
            "textDocument/semanticTokens/full",
            json!({"textDocument": document}),
        );
        assert!(tokens["data"].is_array(), "{name}: {tokens}");
        let diagnostics = server.editor.diagnostics.get(&uri).cloned();
        server.ask(
            "textDocument/codeAction",
            json!({
                "textDocument": document,
                "range": whole(&text),
                "context": {"diagnostics": diagnostics.unwrap_or_else(|| json!([]))}
            }),
        );
    }
    // The lenses of the `.df` files count the uses of their objects.
    assert!(used.contains("1 reference"), "{used}");
    server.editor.drain();
    let diagnostics = json!(server.editor.diagnostics);
    not_failed("diagnostics", &diagnostics);
    contains(
        &diagnostics,
        "`acct` is ambiguous: it is a table of database dba and dbb",
    );
    contains(&diagnostics, "`dbb.acct` with EXCLUSIVE-LOCK");
}

#[test]
fn the_transaction_view_names_the_buffer_of_each_database() {
    let mut server = Server::start();
    server.open_all();
    let document = json!({"uri": server.uri("src/write.p")});
    let view = server.ask("oxabl/transactionBlocks", json!({"textDocument": document}));
    contains(&view, r#""buffer":"dbb.acct""#);
    contains(&view, r#""table":"dbb.acct""#);
    let text = view.to_string();
    assert!(!text.contains(r#""buffer":"acct""#), "{text}");
}

/// An include that does not expand leaves the scope of each buffer unknown.
#[test]
fn the_transaction_view_names_an_unknown_scope_of_each_database() {
    let mut server = Server::start();
    server.open_all();
    let path = server.project.path("src/unsure.p");
    let source = "{nothere.i}\nFIND FIRST dba.acct NO-LOCK.\nFIND FIRST dbb.acct NO-LOCK.\n";
    std::fs::write(&path, source).expect("write the source");
    server.editor.show(&path, source);
    let document = json!({"uri": server.uri("src/unsure.p")});
    let view = server.ask("oxabl/transactionBlocks", json!({"textDocument": document}));
    let unknown = view["unknownScopes"].as_array().expect("unknown scopes");
    let mut buffers: Vec<&str> = unknown
        .iter()
        .filter_map(|s| s["buffer"].as_str())
        .collect();
    buffers.sort_unstable();
    assert_eq!(buffers, ["dba.acct", "dbb.acct"], "{view}");
}

#[test]
fn the_schema_what_if_and_impact_requests_name_the_databases() {
    let mut server = Server::start();
    let tree = server.ask("oxabl/schema", json!({"attributes": true}));
    let databases = tree["answer"]["databases"]
        .as_array()
        .or_else(|| tree["databases"].as_array())
        .unwrap_or_else(|| panic!("no databases: {tree}"));
    let mut seen = Vec::new();
    for database in databases {
        let answer = server.ask(
            "oxabl/schemaTable",
            json!({"database": database["uri"], "table": "acct"}),
        );
        if !answer.is_null() {
            seen.push(answer["database"]["logicalName"].clone());
        }
    }
    assert_eq!(seen, [json!("dba"), json!("dbb")]);

    let drop = "DROP TABLE \"acct\"\n";
    let later = server.project.path("schema/later.df");
    for proposal in [
        json!({"delta": drop, "deltaDatabases": ["dba"]}),
        json!({"files": [{"path": later.to_string_lossy(), "text": format!("{drop}\n.\n")}]}),
    ] {
        let answer = server.ask("oxabl/whatIf", proposal);
        contains(&answer, "\"name\":\"dba.acct\"");
        assert_eq!(answer["affected"], 4, "{answer}");
    }

    let table = |database: &str| json!({"kind": "table", "name": "acct", "database": database});
    let file = json!({
        "kind": "file",
        "path": server.project.path("inc/defs.i").to_string_lossy()
    });
    let subjects = [
        table("dba"),
        table("dbb"),
        json!({"kind": "table", "name": "acct"}),
        json!({"kind": "sequence", "name": "seqb"}),
        file,
    ];
    let impacts = server.editor.impacts(server.project.root(), &subjects);
    for sign in ["lookup of one database", "internal error"] {
        assert!(!impacts.contains(sign), "{impacts}");
    }
    let answers: Vec<&str> = impacts.split("## ").skip(1).collect();
    assert_eq!(answers.len(), subjects.len(), "{impacts}");
    for at in [0, 1, 3, 4] {
        assert!(answers[at].contains("src/read.p"), "{}", answers[at]);
    }
    assert!(
        answers[2].contains("more than one database: dba.acct, dbb.acct"),
        "{}",
        answers[2]
    );
}

#[test]
fn completion_offers_the_tables_and_fields_of_each_database() {
    let mut server = Server::start();
    let path = server.project.path("src/typing.p");
    server.editor.show(&path, "");
    let uri = file_uri(&path);
    let typed: [(&str, &[&str]); 6] = [
        ("FIND FIRST ", &["dba.acct", "dbb.acct", "onlya", "onlyb"]),
        ("FIND FIRST dba.", &["acct", "onlya"]),
        ("DISPLAY dbb.acct.", &["ka", "kb"]),
        ("MESSAGE NEXT-VALUE(seqa, ", &[]),
        // A member after a dotted name asks first whether it starts with a table.
        ("MESSAGE onlya.oa:", &[]),
        ("MESSAGE acct.ka:", &[]),
    ];
    for (version, (text, wanted)) in typed.into_iter().enumerate() {
        server.editor.notify(
            "textDocument/didChange",
            json!({
                "textDocument": {"uri": uri, "version": version + 2},
                "contentChanges": [{"text": text}]
            }),
        );
        let answer = server.ask(
            "textDocument/completion",
            json!({
                "textDocument": {"uri": uri},
                "position": {"line": 0, "character": text.len()}
            }),
        );
        // A field has no members: the answer is empty, and no error.
        if text.ends_with(':') {
            assert!(answer.is_null(), "`{text}`: {answer}");
            continue;
        }
        let items = answer["items"]
            .as_array()
            .unwrap_or_else(|| panic!("`{text}`: {answer}"));
        let inserted: Vec<&str> = items
            .iter()
            .filter_map(|item| item["textEdit"]["newText"].as_str())
            .collect();
        for name in wanted {
            assert!(
                inserted.contains(name),
                "`{text}`: no {name} in {inserted:?}"
            );
        }
    }
}
