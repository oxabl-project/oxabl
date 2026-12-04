//! Hover, go to definition, highlights, semantic tokens and every position of a program that uses
//! built-in classes, through `oxabl lsp`. Filled by step 6 of
//! `docs/design/builtin-classes-steps.md`. It uses the helpers of `common/builtin_classes_ws.rs`.

use std::path::Path;

use serde_json::{Value, json};

use crate::common::builtin_classes_ws::{
    CONFIG, CONFIG_STRICT, Workspace, errors_program, members_program, types_program,
};
use crate::session::{Session, file_uri};

/// The byte of the `nth` (0-based) occurrence of `needle` in `text`.
#[track_caller]
fn nth(text: &str, needle: &str, nth: usize) -> usize {
    text.match_indices(needle)
        .nth(nth)
        .unwrap_or_else(|| panic!("no occurrence {nth} of `{needle}`"))
        .0
}

/// The byte one character into `word`, as it stands in the first `context` of `text`.
#[track_caller]
fn in_context(text: &str, context: &str, word: &str) -> usize {
    nth(text, context, 0) + context.rfind(word).unwrap() + 1
}

/// The UTF-16 `(line, character)` of byte `at` in `text`.
fn utf16_at(text: &str, at: usize) -> (u64, u64) {
    let line_start = text[..at].rfind('\n').map_or(0, |n| n + 1);
    let line = text[..at].matches('\n').count();
    let character = text[line_start..at].encode_utf16().count();
    (line as u64, character as u64)
}

fn params_at(file: &Path, text: &str, at: usize) -> Value {
    let (line, character) = utf16_at(text, at);
    json!({
        "textDocument": {"uri": file_uri(file)},
        "position": {"line": line, "character": character}
    })
}

/// The `result` of `method` with `params`; fails on an error.
#[track_caller]
fn ask(session: &mut Session, method: &str, params: Value) -> Value {
    let answer = session.request(method, params);
    assert!(
        answer.get("error").is_none(),
        "`{method}` gave an error: {}",
        answer["error"]
    );
    answer["result"].clone()
}

/// The text of a single-line `range` of `text` (UTF-16 columns).
fn slice(text: &str, range: &Value) -> String {
    let line = range["start"]["line"].as_u64().unwrap() as usize;
    assert_eq!(range["end"]["line"].as_u64().unwrap() as usize, line);
    let units: Vec<u16> = text.split('\n').nth(line).unwrap().encode_utf16().collect();
    let from = range["start"]["character"].as_u64().unwrap() as usize;
    let to = range["end"]["character"].as_u64().unwrap() as usize;
    String::from_utf16(&units[from..to]).unwrap()
}

// ---------------------------------------------------------------------------
// Hover, definition and references
// ---------------------------------------------------------------------------

const HOVER: &str = r#"DEFINE VARIABLE oErr AS Progress.Lang.AppError NO-UNDO.
DEFINE VARIABLE oStr AS OpenEdge.Core.String NO-UNDO.
DEFINE VARIABLE oJson AS Progress.Json.ObjectModel.JsonObject NO-UNDO.
DEFINE VARIABLE oArr AS Progress.Json.ObjectModel.JsonArray NO-UNDO.
DEFINE VARIABLE oThing AS app.Thing NO-UNDO.
DEFINE VARIABLE oNamed AS app.Named NO-UNDO.
DEFINE VARIABLE oClass AS Progress.Lang.Class NO-UNDO.
DEFINE VARIABLE oKind AS Progress.ApplicationServer.AdapterTypes NO-UNDO.
DEFINE VARIABLE c AS CHARACTER NO-UNDO.
DEFINE VARIABLE cList AS CHARACTER EXTENT NO-UNDO.
DEFINE VARIABLE lc AS LONGCHAR NO-UNDO.
DEFINE VARIABLE i AS INTEGER NO-UNDO.
DEFINE VARIABLE l AS LOGICAL NO-UNDO.
c = oErr:GetMessage(1).
i = oErr:NumMessages.
lc = oJson:GetLongchar("a").
cList = oJson:GetNames().
l = oArr:Write(OUTPUT c).
l = oClass:HasAnnotation("x").
MESSAGE oJson:Add("k", "v").
MESSAGE OpenEdge.Core.String:IsQuoted(lc).
i = Progress.Json.ObjectModel.JsonDataType:NUMBER.
MESSAGE Progress.ApplicationServer.AdapterTypes:SOAP.
c = oThing:ToString().
c = oNamed:ToString().
DO ON ERROR UNDO, LEAVE:
    i = 1.
    CATCH e AS Progress.Lang.Error:
        c = e:GetMessage(1).
    END CATCH.
END.
MESSAGE oErr oStr oJson oArr oThing oNamed oClass oKind c cList lc i l.
"#;

fn code(text: &str) -> String {
    format!("```abl\n{text}\n```")
}

const DOCS: &str = "https://docs-be.progress.com/bundle/abl-reference/page";
const API_DOCS: &str = "https://docs-be.progress.com/bundle/openedge-abl-api-reference-128/page";

fn open_hover_program() -> (Workspace, Session) {
    let ws = Workspace::new(Some(CONFIG));
    ws.write("hover.p", HOVER);
    let mut session = Session::start(&ws.root);
    session.open(&ws.path("hover.p"), HOVER);
    (ws, session)
}

/// The markdown of the hover with the cursor one character into `word` as it stands in the first
/// `context`; fails when there is none.
#[track_caller]
fn hover_markdown(session: &mut Session, ws: &Workspace, context: &str, word: &str) -> String {
    let file = ws.path("hover.p");
    let at = in_context(HOVER, context, word);
    let result = ask(session, "textDocument/hover", params_at(&file, HOVER, at));
    assert!(!result.is_null(), "no hover on `{word}` in `{context}`");
    assert_eq!(
        result["contents"]["kind"],
        json!("markdown"),
        "hover on `{word}` in `{context}`: {result}"
    );
    result["contents"]["value"]
        .as_str()
        .unwrap_or_else(|| panic!("hover on `{word}` has no text: {result}"))
        .to_string()
}

#[track_caller]
fn assert_hover(session: &mut Session, ws: &Workspace, context: &str, word: &str, want: String) {
    let got = hover_markdown(session, ws, context, word);
    assert_eq!(got, want, "hover on `{word}` in `{context}`");
    assert!(
        !got.contains("Database effects"),
        "the hover on `{word}` names database effects:\n{got}"
    );
}

#[test]
fn hover_of_a_built_in_type() {
    let (ws, mut session) = open_hover_program();
    assert_hover(
        &mut session,
        &ws,
        "oErr AS Progress.Lang.AppError",
        "Progress.Lang.AppError",
        code(
            "CLASS Progress.Lang.AppError INHERITS Progress.Lang.ProError IMPLEMENTS Progress.Lang.Error",
        ) + &format!(
            "\n\nBuilt-in class of OpenEdge 12.8. [Progress documentation]({DOCS}/Progress.Lang.AppError-class.html)"
        ),
    );
    let got = hover_markdown(
        &mut session,
        &ws,
        "oStr AS OpenEdge.Core.String",
        "OpenEdge.Core.String",
    );
    assert!(
        got.starts_with(
            "```abl\nCLASS OpenEdge.Core.String INHERITS Progress.Lang.Object IMPLEMENTS "
        ),
        "{got}"
    );
    assert!(
        got.contains("IMPLEMENTS Ccs.Common.Support.ILongcharHolder"),
        "{got}"
    );
    assert!(
        got.ends_with(&format!(
            "\n\nBuilt-in class of OpenEdge 12.8. [Progress documentation]({API_DOCS}/OpenEdge.Core.String.html)"
        )),
        "{got}"
    );
    assert_hover(
        &mut session,
        &ws,
        "CATCH e AS Progress.Lang.Error",
        "Progress.Lang.Error",
        code("INTERFACE Progress.Lang.Error")
            + &format!(
                "\n\nBuilt-in interface of OpenEdge 12.8. [Progress documentation]({DOCS}/Progress.Lang.Error-interface.html)"
            ),
    );
    assert_hover(
        &mut session,
        &ws,
        "oKind AS Progress.ApplicationServer.AdapterTypes",
        "Progress.ApplicationServer.AdapterTypes",
        code("ENUM Progress.ApplicationServer.AdapterTypes")
            + &format!(
                "\n\nBuilt-in enum of OpenEdge 12.8. [Progress documentation]({DOCS}/Progress.ApplicationServer.AdapterTypes-enumeration.html)"
            ),
    );
}

fn declared(owner: &str, kind: &str, docs: &str, page: &str) -> String {
    format!(
        "\n\nDeclared in built-in {kind} `{owner}` (OpenEdge 12.8). [Progress documentation]({docs}/{page})"
    )
}

#[test]
fn hover_of_a_built_in_member() {
    let (ws, mut session) = open_hover_program();
    let session = &mut session;
    let ws = &ws;
    let pro_error = declared(
        "Progress.Lang.ProError",
        "class",
        DOCS,
        "Progress.Lang.ProError-class.html",
    );
    let json_object = declared(
        "Progress.Json.ObjectModel.JsonObject",
        "class",
        DOCS,
        "Progress.Json.ObjectModel.JsonObject-class.html",
    );

    // The class and the interface that it implements both list `GetMessage`: one block, at the
    // nearer level.
    assert_hover(
        session,
        ws,
        "c = oErr:GetMessage(1)",
        "GetMessage",
        code("METHOD GetMessage(INPUT index AS INTEGER) AS CHARACTER") + &pro_error,
    );
    assert_hover(
        session,
        ws,
        "c = e:GetMessage(1)",
        "GetMessage",
        code("METHOD GetMessage(INPUT index AS INTEGER) AS CHARACTER")
            + &declared(
                "Progress.Lang.Error",
                "interface",
                DOCS,
                "Progress.Lang.Error-interface.html",
            ),
    );
    assert_hover(
        session,
        ws,
        "i = oErr:NumMessages",
        "NumMessages",
        code("PROPERTY NumMessages AS INTEGER") + &pro_error,
    );
    assert_hover(
        session,
        ws,
        "lc = oJson:GetLongchar",
        "GetLongchar",
        code("METHOD GetLongchar(INPUT propertyName AS CHARACTER) AS LONGCHAR")
            + "\n\n"
            + &code(
                "METHOD GetLongchar(INPUT propertyName AS CHARACTER, INPUT codepage AS CHARACTER) AS LONGCHAR",
            )
            + &json_object,
    );
    assert_hover(
        session,
        ws,
        "OpenEdge.Core.String:IsQuoted",
        "IsQuoted",
        code("METHOD STATIC IsQuoted(INPUT pcValue AS LONGCHAR) AS LOGICAL")
            + "\n\n"
            + &code(
                "METHOD STATIC IsQuoted(INPUT pcValue AS LONGCHAR, INPUT pcQuote AS CHARACTER) AS LOGICAL",
            )
            + &declared(
                "OpenEdge.Core.String",
                "class",
                API_DOCS,
                "OpenEdge.Core.String.html",
            ),
    );
    assert_hover(
        session,
        ws,
        "JsonDataType:NUMBER",
        "NUMBER",
        code("PROPERTY STATIC Number AS INTEGER")
            + &declared(
                "Progress.Json.ObjectModel.JsonDataType",
                "class",
                DOCS,
                "Progress.Json.ObjectModel.JsonDataType-class.html",
            ),
    );
    assert_hover(
        session,
        ws,
        "AdapterTypes:SOAP",
        "SOAP",
        code("Progress.ApplicationServer.AdapterTypes:SOAP")
            + &format!(
                "\n\nMember of built-in enum `Progress.ApplicationServer.AdapterTypes` (OpenEdge 12.8). [Progress documentation]({DOCS}/Progress.ApplicationServer.AdapterTypes-enumeration.html)"
            ),
    );
    assert_hover(
        session,
        ws,
        "c = oThing:ToString()",
        "ToString",
        code("METHOD ToString() AS CHARACTER")
            + &declared(
                "Progress.Lang.Object",
                "class",
                DOCS,
                "Progress.Lang.Object-class.html",
            ),
    );
    assert_hover(
        session,
        ws,
        "cList = oJson:GetNames()",
        "GetNames",
        code("METHOD GetNames() AS CHARACTER EXTENT") + &json_object,
    );
}

#[test]
fn hover_writes_the_modes_of_the_parameters() {
    let (ws, mut session) = open_hover_program();
    let got = hover_markdown(&mut session, &ws, "l = oArr:Write(OUTPUT c)", "Write");
    for line in [
        "METHOD Write(OUTPUT target AS CHARACTER) AS LOGICAL",
        "METHOD Write(OUTPUT target AS CHARACTER, INPUT formatted AS LOGICAL) AS LOGICAL",
        "METHOD Write(INPUT-OUTPUT target AS LONGCHAR) AS LOGICAL",
        "METHOD Write(INPUT streamHdl AS HANDLE) AS LOGICAL",
    ] {
        assert!(got.contains(&code(line)), "no `{line}` in:\n{got}");
    }
    assert!(!got.contains("Parameter modes are not known"), "{got}");
}

#[test]
fn hover_of_a_row_that_only_the_documentation_lists_has_its_note() {
    let (ws, mut session) = open_hover_program();
    let got = hover_markdown(
        &mut session,
        &ws,
        "l = oClass:HasAnnotation",
        "HasAnnotation",
    );
    let note = "From the documentation only: oxabl has no runtime signature for it.";
    assert!(got.starts_with("```abl\nMETHOD HasAnnotation("), "{got}");
    assert!(
        got.contains(&format!(
            "\n```\n\n{note}\n\nDeclared in built-in class `Progress.Lang.Class` (OpenEdge 12.8). [Progress documentation]({DOCS}/Progress.Lang.Class-class.html)"
        )),
        "{got}"
    );
    // A row of the runtime has no note.
    let got = hover_markdown(&mut session, &ws, "c = oErr:GetMessage(1)", "GetMessage");
    assert!(!got.contains(note), "{got}");
}

#[test]
fn hover_of_an_overload_set_shows_ten_signatures_and_the_count_of_the_rest() {
    let (ws, mut session) = open_hover_program();
    let got = hover_markdown(&mut session, &ws, "MESSAGE oJson:Add(", "Add");
    let first =
        code("METHOD Add(INPUT propertyName AS CHARACTER, INPUT value AS CHARACTER) AS LOGICAL");
    let tail = format!(
        "\n\n7 more overloads.\n\nDeclared in built-in class `Progress.Json.ObjectModel.JsonObject` (OpenEdge 12.8). [Progress documentation]({DOCS}/Progress.Json.ObjectModel.JsonObject-class.html)"
    );
    assert_eq!(got.matches("```abl").count(), 10, "{got}");
    assert!(got.starts_with(&first), "{got}");
    assert!(got.ends_with(&tail), "{got}");
    assert!(
        got[..got.len() - tail.len()].ends_with("\n```"),
        "the 10th code block must end the signatures:\n{got}"
    );
    assert!(!got.contains("Database effects"), "{got}");
}

#[test]
fn hover_of_a_protected_member_writes_its_access() {
    let ws = Workspace::new(Some(CONFIG));
    let class = "CLASS app.Runner INHERITS OpenEdge.ABLUnit.Runner.ABLRunner:\n\
        \x20   METHOD PUBLIC CHARACTER Find():\n\
        \x20       RETURN THIS-OBJECT:GetXRefFile(\"a\", \"b\").\n\
        \x20   END METHOD.\n\
        END CLASS.\n";
    ws.write("app/Runner.cls", class);
    let file = ws.path("app/Runner.cls");
    let mut session = Session::start(&ws.root);
    session.open(&file, class);
    let at = in_context(class, "THIS-OBJECT:GetXRefFile", "GetXRefFile");
    let result = ask(
        &mut session,
        "textDocument/hover",
        params_at(&file, class, at),
    );
    let got = result["contents"]["value"].as_str().unwrap_or_default();
    assert!(
        got.starts_with(&code(
            "METHOD PROTECTED GetXRefFile(INPUT pcTestCase AS CHARACTER, INPUT pcTestType AS CHARACTER) AS CHARACTER"
        )),
        "{result}"
    );
    assert!(
        got.contains("Declared in built-in class `OpenEdge.ABLUnit.Runner.ABLRunner`"),
        "{result}"
    );
}

#[test]
fn hover_of_a_workspace_override_names_the_workspace_class() {
    let (ws, mut session) = open_hover_program();
    let got = hover_markdown(&mut session, &ws, "c = oNamed:ToString()", "ToString");
    let first = code("METHOD PUBLIC OVERRIDE CHARACTER ToString ()");
    assert!(got.starts_with(&first), "{got}");
    assert!(got.contains("Declared in `app.Named`."), "{got}");
    assert!(!got.contains("Progress.Lang.Object"), "{got}");
}

#[test]
fn definition_and_references_of_built_in_names_have_no_location() {
    let (ws, mut session) = open_hover_program();
    let file = ws.path("hover.p");
    let spots = [
        ("oErr AS Progress.Lang.AppError", "Progress.Lang.AppError"),
        ("c = oErr:GetMessage(1)", "GetMessage"),
        ("i = oErr:NumMessages", "NumMessages"),
        ("AdapterTypes:SOAP", "SOAP"),
    ];
    for (context, word) in spots {
        let at = in_context(HOVER, context, word);
        let result = ask(
            &mut session,
            "textDocument/definition",
            params_at(&file, HOVER, at),
        );
        assert!(
            result.is_null() || result == json!([]),
            "definition of `{word}` gave {result}"
        );
    }
    for (context, word) in spots {
        for include in [true, false] {
            let at = in_context(HOVER, context, word);
            let mut params = params_at(&file, HOVER, at);
            params["context"] = json!({"includeDeclaration": include});
            let result = ask(&mut session, "textDocument/references", params);
            assert!(
                result.is_null() || result == json!([]),
                "references of `{word}` (includeDeclaration {include}) gave {result}"
            );
        }
    }
}

// ---------------------------------------------------------------------------
// Highlights
// ---------------------------------------------------------------------------

const HL: &str = "DEFINE VARIABLE oErr AS Progress.Lang.AppError NO-UNDO.\n\
    DEFINE VARIABLE oOther AS Progress.Lang.AppError NO-UNDO.\n\
    DEFINE VARIABLE e2 AS Progress.Lang.ProError NO-UNDO.\n\
    DEFINE VARIABLE eI AS Progress.Lang.Error NO-UNDO.\n\
    DEFINE VARIABLE c AS CHARACTER NO-UNDO.\n\
    c = oErr:GetMessage(1).\n\
    c = oErr:GetMessage(2).\n\
    c = oOther:GetMessage(1).\n\
    c = e2:GetMessage(1).\n\
    c = eI:GetMessage(1).\n\
    oErr:ReturnValue = \"x\".\n\
    c = oErr:ReturnValue.\n\
    MESSAGE c.\n";

/// What the highlights of the name under the cursor show: line (0-based), text and the kind (2
/// Read, 3 Write).
#[track_caller]
fn highlights(session: &mut Session, file: &Path, at: usize) -> Vec<(u64, String, u64)> {
    let result = ask(
        session,
        "textDocument/documentHighlight",
        params_at(file, HL, at),
    );
    let mut found: Vec<_> = result
        .as_array()
        .unwrap_or_else(|| panic!("no highlights: {result}"))
        .iter()
        .map(|h| {
            (
                h["range"]["start"]["line"].as_u64().unwrap(),
                slice(HL, &h["range"]),
                h["kind"].as_u64().unwrap(),
            )
        })
        .collect();
    found.sort();
    found
}

#[test]
fn highlights_of_a_built_in_member() {
    let ws = Workspace::new(Some(CONFIG));
    ws.write("hl.p", HL);
    let file = ws.path("hl.p");
    let mut session = Session::start(&ws.root);
    session.open(&file, HL);

    // The uses through other receivers that reach the same declaration are one name. The
    // interface declares its own `GetMessage`: a use through it is another name.
    assert_eq!(
        highlights(&mut session, &file, nth(HL, ":GetMessage", 0) + 2),
        vec![
            (5, "GetMessage".to_string(), 2),
            (6, "GetMessage".to_string(), 2),
            (7, "GetMessage".to_string(), 2),
            (8, "GetMessage".to_string(), 2),
        ]
    );
    assert_eq!(
        highlights(&mut session, &file, nth(HL, ":ReturnValue", 0) + 2),
        vec![
            (10, "ReturnValue".to_string(), 3),
            (11, "ReturnValue".to_string(), 2)
        ]
    );
    assert_eq!(
        highlights(&mut session, &file, nth(HL, "eI:GetMessage", 0) + 4),
        vec![(9, "GetMessage".to_string(), 2)]
    );
}

#[test]
fn highlights_of_a_built_in_type() {
    let ws = Workspace::new(Some(CONFIG));
    ws.write("hl.p", HL);
    let file = ws.path("hl.p");
    let mut session = Session::start(&ws.root);
    session.open(&file, HL);

    assert_eq!(
        highlights(
            &mut session,
            &file,
            nth(HL, "Progress.Lang.AppError", 0) + 2
        ),
        vec![
            (0, "Progress.Lang.AppError".to_string(), 2),
            (1, "Progress.Lang.AppError".to_string(), 2),
        ]
    );
}

// ---------------------------------------------------------------------------
// Semantic tokens
// ---------------------------------------------------------------------------

const TOKENS: &str = "DEFINE VARIABLE oErr AS Progress.Lang.AppError NO-UNDO.\n\
    DEFINE VARIABLE oOE AS app.OrderError NO-UNDO.\n\
    DEFINE VARIABLE c AS CHARACTER NO-UNDO.\n\
    DEFINE VARIABLE i AS INTEGER NO-UNDO.\n\
    c = oErr:GetMessage(1).\n\
    c = oOE:Describe().\n\
    i = oErr:NumMessages.\n\
    i = oOE:OrderNum.\n\
    MESSAGE Progress.ApplicationServer.AdapterTypes:SOAP.\n\
    MESSAGE OpenEdge.Core.String:IsQuoted(\"x\").\n\
    DO ON ERROR UNDO, LEAVE:\n\
    \x20   i = 1.\n\
    \x20   CATCH e AS Progress.Lang.Error:\n\
    \x20       c = e:GetMessage(1).\n\
    \x20   END CATCH.\n\
    END.\n\
    MESSAGE oErr oOE c i.\n";

fn legend(session: &Session, key: &str) -> Vec<String> {
    session.initialized["result"]["capabilities"]["semanticTokensProvider"]["legend"][key]
        .as_array()
        .unwrap_or_else(|| {
            panic!(
                "the server has no semantic token legend: {}",
                session.initialized
            )
        })
        .iter()
        .map(|name| name.as_str().unwrap().to_string())
        .collect()
}

/// The `(line, text, type)` of each token that the relative `data` holds, and the modifiers.
fn decode(session: &Session, text: &str, data: &Value) -> Vec<(u64, String, String, Vec<String>)> {
    let types = legend(session, "tokenTypes");
    let modifiers = legend(session, "tokenModifiers");
    let numbers: Vec<u64> = data
        .as_array()
        .expect("the data is an array")
        .iter()
        .map(|n| n.as_u64().expect("the data holds integers"))
        .collect();
    assert_eq!(numbers.len() % 5, 0, "five integers for each token");
    let lines: Vec<&str> = text.split('\n').collect();
    let (mut line, mut column) = (0, 0);
    numbers
        .chunks(5)
        .map(|token| {
            line += token[0];
            column = if token[0] == 0 {
                column + token[1]
            } else {
                token[1]
            };
            let units: Vec<u16> = lines[line as usize].encode_utf16().collect();
            let word =
                String::from_utf16(&units[column as usize..(column + token[2]) as usize]).unwrap();
            let set = modifiers
                .iter()
                .enumerate()
                .filter(|(bit, _)| token[4] & (1 << bit) != 0)
                .map(|(_, name)| name.clone())
                .collect();
            (line, word, types[token[3] as usize].clone(), set)
        })
        .collect()
}

#[test]
fn semantic_tokens_of_built_in_names() {
    let ws = Workspace::new(Some(CONFIG));
    ws.write("tokens.p", TOKENS);
    let file = ws.path("tokens.p");
    let capabilities = json!({
        "textDocument": {"semanticTokens": {
            "requests": {"range": true, "full": {"delta": true}},
            "tokenTypes": [], "tokenModifiers": [], "formats": ["relative"]
        }},
        "workspace": {"semanticTokens": {"refreshSupport": true}}
    });
    let mut session = Session::start_with(&ws.root, capabilities);
    session.open(&file, TOKENS);
    let result = ask(
        &mut session,
        "textDocument/semanticTokens/full",
        json!({"textDocument": {"uri": file_uri(&file)}}),
    );
    let tokens = decode(&session, TOKENS, &result["data"]);
    let found = |line: u64, text: &str| {
        tokens
            .iter()
            .find(|(l, t, _, _)| *l == line && t == text)
            .unwrap_or_else(|| panic!("no token `{text}` on line {line}; tokens: {tokens:?}"))
            .clone()
    };
    let kind = |line: u64, text: &str| found(line, text).2;

    assert_eq!(kind(1, "app.OrderError"), "class");
    assert_eq!(kind(0, "Progress.Lang.AppError"), "class");
    assert_eq!(kind(12, "Progress.Lang.Error"), "interface");
    assert_eq!(kind(5, "Describe"), "method");
    assert_eq!(kind(4, "GetMessage"), "method");
    assert_eq!(kind(7, "OrderNum"), "property");
    assert_eq!(kind(6, "NumMessages"), "property");
    assert_eq!(kind(8, "SOAP"), "property");
    assert_eq!(kind(9, "IsQuoted"), "method");
    assert!(
        found(9, "IsQuoted").3.contains(&"static".to_string()),
        "a static built-in method has the modifier static: {:?}",
        found(9, "IsQuoted")
    );
    assert!(
        found(4, "GetMessage").3.is_empty(),
        "an instance method has no modifier: {:?}",
        found(4, "GetMessage")
    );
}

// ---------------------------------------------------------------------------
// Every position answers
// ---------------------------------------------------------------------------

/// Each `(line, UTF-16 character)` of `text` with a character there, plus the end of each line.
fn positions(text: &str) -> Vec<(usize, usize)> {
    let mut all = Vec::new();
    for (line, content) in text.split('\n').enumerate() {
        let width = content.encode_utf16().count();
        all.extend((0..=width).map(|character| (line, character)));
    }
    all
}

#[track_caller]
fn sweep(session: &mut Session, file: &Path, text: &str) {
    let params: Vec<Value> = positions(text)
        .into_iter()
        .map(|(line, character)| {
            json!({
                "textDocument": {"uri": file_uri(file)},
                "position": {"line": line, "character": character}
            })
        })
        .collect();
    // The server answers one hover and one highlight at a time and cancels an older request.
    for method in ["textDocument/hover", "textDocument/documentHighlight"] {
        for params in &params {
            let answer = session.request(method, params.clone());
            assert!(
                answer.get("error").is_none(),
                "`{method}` at {} gave an error: {}",
                params["position"],
                answer["error"]
            );
        }
    }
    for chunk in params.chunks(200) {
        let answers = session.request_all("textDocument/definition", chunk.to_vec());
        for (answer, params) in answers.iter().zip(chunk) {
            assert!(
                answer.get("error").is_none(),
                "`textDocument/definition` at {} gave an error: {}",
                params["position"],
                answer["error"]
            );
        }
    }
}

#[test]
fn every_position_of_a_built_in_program_answers() {
    let ws = Workspace::new(Some(CONFIG_STRICT));
    let mut session = Session::start(&ws.root);
    for (name, text) in [
        ("types.p", types_program()),
        ("members.p", members_program()),
        ("errors.p", errors_program()),
        ("hover.p", HOVER.to_string()),
    ] {
        ws.write(name, &text);
        let file = ws.path(name);
        session.open(&file, &text);
        sweep(&mut session, &file, &text);
    }
}
