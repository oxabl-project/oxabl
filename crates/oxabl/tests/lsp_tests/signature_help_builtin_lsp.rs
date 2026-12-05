//! Signature help and parameter-name hints of built-in methods, constructors and `SUPER(`,
//! through `oxabl lsp`. Filled by step 7 of `docs/design/builtin-classes-steps.md`. It uses the
//! helpers of `common/builtin_classes_ws.rs`.
//!
//! Each case is a small synthetic program with `‸` where the cursor is. The labels are the text
//! that the catalog writes for a row (`MemberView::write_signature`).

use serde_json::{Value, json};

use crate::common::builtin_classes_ws::{CONFIG, Workspace};
use crate::session::{Session, file_uri};

const CURSOR: char = '‸';

/// The head of each case program: variables of built-in classes.
const PRELUDE: &str = r#"DEFINE VARIABLE oErr AS Progress.Lang.AppError NO-UNDO.
DEFINE VARIABLE oOrder AS app.OrderError NO-UNDO.
DEFINE VARIABLE oUri AS OpenEdge.Net.URI NO-UNDO.
DEFINE VARIABLE oJson AS Progress.Json.ObjectModel.JsonObject NO-UNDO.
DEFINE VARIABLE oStr AS OpenEdge.Core.String NO-UNDO.
DEFINE VARIABLE oClass AS Progress.Lang.Class NO-UNDO.
DEFINE VARIABLE cMsg AS CHARACTER NO-UNDO.
DEFINE VARIABLE cText AS CHARACTER NO-UNDO.
DEFINE VARIABLE cArr AS CHARACTER EXTENT 3 NO-UNDO.
DEFINE VARIABLE cSegs AS CHARACTER EXTENT NO-UNDO.
DEFINE VARIABLE lOk AS LOGICAL NO-UNDO.
DEFINE VARIABLE iNum AS INTEGER NO-UNDO.
"#;

struct Cases {
    ws: Workspace,
    count: usize,
}

struct Case {
    file: std::path::PathBuf,
    text: String,
    at: usize,
}

impl Cases {
    fn new() -> Cases {
        Cases {
            ws: Workspace::new(Some(CONFIG)),
            count: 0,
        }
    }

    /// Write `marked` as an open `.p` file after `PRELUDE`.
    fn program(&mut self, session: &mut Session, marked: &str) -> Case {
        self.open(session, &format!("{PRELUDE}{marked}"))
    }

    fn open(&mut self, session: &mut Session, marked: &str) -> Case {
        self.count += 1;
        let name = format!("case{}.p", self.count);
        let at = marked.find(CURSOR).expect("a cursor in the case");
        let text = marked.replacen(CURSOR, "", 1);
        self.ws.write(&name, &text);
        let file = self.ws.path(&name);
        session.open(&file, &text);
        Case { file, text, at }
    }
}

fn session_for(cases: &Cases) -> Session {
    Session::start_with_options(
        &cases.ws.root,
        json!({"textDocument": {"inlayHint": {}, "signatureHelp": {}}}),
        json!({"inlayHints": {"parameters": true}}),
    )
}

fn position(text: &str, at: usize) -> Value {
    let line_start = text[..at].rfind('\n').map_or(0, |n| n + 1);
    json!({
        "line": text[..at].matches('\n').count(),
        "character": text[line_start..at].encode_utf16().count(),
    })
}

/// The answer to `textDocument/signatureHelp` at the cursor of `case`.
#[track_caller]
fn help(session: &mut Session, case: &Case) -> Value {
    let answer = session.request(
        "textDocument/signatureHelp",
        json!({
            "textDocument": {"uri": file_uri(&case.file)},
            "position": position(&case.text, case.at),
        }),
    );
    assert!(answer.get("error").is_none(), "{answer}");
    answer["result"].clone()
}

#[track_caller]
fn labels(help: &Value) -> Vec<String> {
    help["signatures"]
        .as_array()
        .unwrap_or_else(|| panic!("no signatures in {help}"))
        .iter()
        .map(|s| s["label"].as_str().unwrap().to_string())
        .collect()
}

/// The text of parameter `at` of signature `signature`.
fn parameter_text(help: &Value, signature: usize, at: usize) -> String {
    let sig = &help["signatures"][signature];
    let label = sig["label"].as_str().unwrap();
    let range = &sig["parameters"][at]["label"];
    let (start, end) = (
        range[0].as_u64().unwrap() as usize,
        range[1].as_u64().unwrap() as usize,
    );
    label[start..end].to_string()
}

fn no_active_signature(help: &Value) -> bool {
    help.get("activeSignature").is_none() || help["activeSignature"].is_null()
}

/// The parameter-name hints of the whole file as `(label, the text after the hint)`.
fn hints(session: &mut Session, case: &Case) -> Vec<(String, String)> {
    let answer = session.request(
        "textDocument/inlayHint",
        json!({
            "textDocument": {"uri": file_uri(&case.file)},
            "range": {
                "start": position(&case.text, 0),
                "end": position(&case.text, case.text.len()),
            },
        }),
    );
    assert!(answer.get("error").is_none(), "{answer}");
    answer["result"]
        .as_array()
        .unwrap()
        .iter()
        .filter(|hint| hint["kind"] == 2)
        .map(|hint| {
            let line = hint["position"]["line"].as_u64().unwrap() as usize;
            let column = hint["position"]["character"].as_u64().unwrap() as usize;
            let source_line = case.text.lines().nth(line).unwrap();
            let at: usize = source_line.chars().take(column).map(char::len_utf8).sum();
            (
                hint["label"].as_str().unwrap().to_string(),
                source_line[at..].to_string(),
            )
        })
        .collect()
}

// ---------------------------------------------------------------------------
// A method
// ---------------------------------------------------------------------------

#[test]
fn a_method_of_a_built_in_class_shows_its_signature_and_the_active_parameter() {
    let mut cases = Cases::new();
    let mut session = session_for(&cases);
    let case = cases.program(&mut session, "cMsg = oErr:GetMessage(‸1).\n");
    let answer = help(&mut session, &case);
    // The class overrides the method of its parent: one label.
    assert_eq!(
        labels(&answer),
        ["METHOD GetMessage(INPUT index AS INTEGER) AS CHARACTER"],
        "{answer}"
    );
    assert_eq!(answer["activeSignature"], 0, "{answer}");
    assert_eq!(answer["signatures"][0]["activeParameter"], 0, "{answer}");
    assert_eq!(parameter_text(&answer, 0, 0), "INPUT index AS INTEGER");
    let documentation = answer["signatures"][0]["documentation"]["value"]
        .as_str()
        .unwrap();
    assert!(
        documentation.starts_with("Declared in Progress.Lang."),
        "{answer}"
    );
}

#[test]
fn an_overloaded_built_in_method_shows_every_overload_and_the_one_the_arguments_pick() {
    let mut cases = Cases::new();
    let mut session = session_for(&cases);
    let all = [
        "METHOD GetJsonText() AS LONGCHAR",
        "METHOD GetJsonText(INPUT propertyName AS CHARACTER) AS LONGCHAR",
    ];
    // No argument yet: both overloads, none active.
    let case = cases.program(&mut session, "cText = oJson:GetJsonText(‸).\n");
    let answer = help(&mut session, &case);
    assert_eq!(labels(&answer), all, "{answer}");
    assert_eq!(answer["signatures"][0]["activeParameter"], Value::Null);
    assert_eq!(answer["signatures"][1]["activeParameter"], 0, "{answer}");

    // One argument picks the second, which comes first.
    let case = cases.program(&mut session, "cText = oJson:GetJsonText(\"p\"‸).\n");
    let answer = help(&mut session, &case);
    assert_eq!(labels(&answer), [all[1], all[0]], "{answer}");
    assert_eq!(answer["activeSignature"], 0, "{answer}");
    assert_eq!(answer["signatures"][0]["activeParameter"], 0, "{answer}");
}

#[test]
fn the_arguments_pick_among_overloads_that_differ_in_the_type_of_a_parameter() {
    let mut cases = Cases::new();
    let mut session = session_for(&cases);
    let case = cases.program(&mut session, "lOk = oJson:Add(\"n\", ‸oJson).\n");
    let answer = help(&mut session, &case);
    assert_eq!(
        labels(&answer)[0],
        "METHOD Add(INPUT propertyName AS CHARACTER, INPUT objectRef AS Progress.Json.ObjectModel.JsonObject) AS LOGICAL",
        "the JsonObject overload is the only one that fits: {answer}"
    );
    assert_eq!(answer["activeSignature"], 0, "{answer}");
    assert_eq!(answer["signatures"][0]["activeParameter"], 1, "{answer}");
    assert_eq!(
        parameter_text(&answer, 0, 1),
        "INPUT objectRef AS Progress.Json.ObjectModel.JsonObject"
    );
}

#[test]
fn a_built_in_method_that_a_workspace_class_inherits_shows_its_signature() {
    let mut cases = Cases::new();
    let mut session = session_for(&cases);
    let case = cases.program(&mut session, "cMsg = oOrder:GetMessage(‸1).\n");
    let answer = help(&mut session, &case);
    assert_eq!(
        labels(&answer),
        ["METHOD GetMessage(INPUT index AS INTEGER) AS CHARACTER"],
        "{answer}"
    );
}

#[test]
fn a_call_through_the_result_of_a_built_in_call_shows_its_signature() {
    let mut cases = Cases::new();
    let mut session = session_for(&cases);
    // The result of `GetJsonObject` is a built-in class that the set of the method is whole in.
    let case = cases.program(
        &mut session,
        "cText = oJson:GetJsonObject(\"a\"):GetJsonText(‸).\n",
    );
    let answer = help(&mut session, &case);
    assert_eq!(
        labels(&answer),
        [
            "METHOD GetJsonText() AS LONGCHAR",
            "METHOD GetJsonText(INPUT propertyName AS CHARACTER) AS LONGCHAR"
        ],
        "{answer}"
    );
}

// ---------------------------------------------------------------------------
// A static call
// ---------------------------------------------------------------------------

#[test]
fn a_static_call_shows_the_static_overloads_only() {
    let mut cases = Cases::new();
    let mut session = session_for(&cases);
    // `OpenEdge.Net.URI` has an instance `Decode()` and two static `Decode(...)`.
    let case = cases.program(&mut session, "cText = OpenEdge.Net.URI:Decode(\"a\"‸).\n");
    let answer = help(&mut session, &case);
    assert_eq!(
        labels(&answer),
        [
            "METHOD STATIC Decode(INPUT pcEncodedString AS CHARACTER) AS CHARACTER",
            "METHOD STATIC Decode(INPUT pString AS OpenEdge.Core.String) AS CHARACTER",
        ],
        "{answer}"
    );
    assert_eq!(answer["activeSignature"], 0, "{answer}");
    assert_eq!(answer["signatures"][0]["activeParameter"], 0, "{answer}");
    assert_eq!(
        parameter_text(&answer, 1, 0),
        "INPUT pString AS OpenEdge.Core.String"
    );

    let case = cases.program(&mut session, "cText = OpenEdge.Net.URI:Decode(‸).\n");
    let answer = help(&mut session, &case);
    assert_eq!(labels(&answer).len(), 2, "{answer}");
    assert!(no_active_signature(&answer), "{answer}");
}

#[test]
fn a_call_through_an_object_shows_the_instance_overloads_only() {
    let mut cases = Cases::new();
    let mut session = session_for(&cases);
    let case = cases.program(&mut session, "cText = oUri:Decode(‸).\n");
    let answer = help(&mut session, &case);
    assert_eq!(
        labels(&answer),
        ["METHOD Decode() AS CHARACTER"],
        "{answer}"
    );
}

#[test]
fn a_type_with_a_member_named_like_an_object_member_still_shows_the_object_overload() {
    let mut cases = Cases::new();
    let mut session = session_for(&cases);
    // `OpenEdge.Core.IOModeHelper` has a static `ToString` of 2 parameters, and `Progress.Lang.Class`
    // a static `GetClass(CHARACTER)`: the instance `ToString()` and `GetClass()` of
    // `Progress.Lang.Object` are still the overloads of an instance.
    let case = cases.program(
        &mut session,
        "DEFINE VARIABLE oMode AS OpenEdge.Core.IOModeHelper NO-UNDO.\n\
         cText = oMode:ToString(‸).\n",
    );
    let answer = help(&mut session, &case);
    assert_eq!(
        labels(&answer),
        ["METHOD ToString() AS CHARACTER"],
        "{answer}"
    );
    let case = cases.program(&mut session, "oClass = oClass:GetClass(‸).\n");
    let answer = help(&mut session, &case);
    assert_eq!(
        labels(&answer),
        ["METHOD GetClass() AS Progress.Lang.Class"],
        "{answer}"
    );
}

// ---------------------------------------------------------------------------
// A constructor and SUPER(
// ---------------------------------------------------------------------------

const ALL_APP_ERROR_CONSTRUCTORS: [&str; 3] = [
    "CONSTRUCTOR AppError()",
    "CONSTRUCTOR AppError(INPUT returnValue AS CHARACTER)",
    "CONSTRUCTOR AppError(INPUT errorMessage AS CHARACTER, INPUT messageNum AS INTEGER)",
];

#[test]
fn new_shows_the_constructors_of_a_built_in_class() {
    let mut cases = Cases::new();
    let mut session = session_for(&cases);
    // No argument: the three constructors, the one with no parameter is picked.
    let case = cases.program(&mut session, "oErr = NEW Progress.Lang.AppError(‸).\n");
    let answer = help(&mut session, &case);
    assert_eq!(
        labels(&answer)[0],
        ALL_APP_ERROR_CONSTRUCTORS[0],
        "{answer}"
    );
    let mut shown = labels(&answer);
    shown.sort();
    let mut wanted = ALL_APP_ERROR_CONSTRUCTORS.map(String::from).to_vec();
    wanted.sort();
    assert_eq!(shown, wanted, "{answer}");
    assert_eq!(answer["activeSignature"], 0, "{answer}");

    // Two arguments pick the third, and the cursor is in its second parameter.
    let case = cases.program(
        &mut session,
        "oErr = NEW Progress.Lang.AppError(\"m\", ‸2).\n",
    );
    let answer = help(&mut session, &case);
    assert_eq!(
        labels(&answer)[0],
        ALL_APP_ERROR_CONSTRUCTORS[2],
        "{answer}"
    );
    assert_eq!(answer["activeSignature"], 0, "{answer}");
    assert_eq!(answer["signatures"][0]["activeParameter"], 1, "{answer}");
    assert_eq!(parameter_text(&answer, 0, 1), "INPUT messageNum AS INTEGER");
}

#[test]
fn new_of_a_class_that_cannot_be_made_has_no_signature() {
    let mut cases = Cases::new();
    let mut session = session_for(&cases);
    // `Progress.Lang.Error` is abstract.
    let case = cases.program(&mut session, "oErr = NEW Progress.Lang.Error(‸).\n");
    assert_eq!(help(&mut session, &case), Value::Null);
}

#[test]
fn super_in_a_class_that_inherits_a_built_in_class_shows_its_constructors() {
    let mut cases = Cases::new();
    let mut session = session_for(&cases);
    let case = cases.open(
        &mut session,
        r#"CLASS app.MyError INHERITS Progress.Lang.AppError:
    CONSTRUCTOR PUBLIC MyError(INPUT pcMsg AS CHARACTER):
        SUPER(pcMsg, ‸1).
    END CONSTRUCTOR.
END CLASS.
"#,
    );
    let answer = help(&mut session, &case);
    assert_eq!(
        labels(&answer)[0],
        ALL_APP_ERROR_CONSTRUCTORS[2],
        "{answer}"
    );
    assert_eq!(labels(&answer).len(), 3, "{answer}");
    assert_eq!(answer["activeSignature"], 0, "{answer}");
    assert_eq!(answer["signatures"][0]["activeParameter"], 1, "{answer}");
}

#[test]
fn super_reaches_the_protected_constructor_of_an_abstract_parent() {
    let mut cases = Cases::new();
    let mut session = session_for(&cases);
    // `HttpMessage` is abstract and has one `PROTECTED` constructor.
    let case = cases.open(
        &mut session,
        r#"CLASS app.MyMessage INHERITS OpenEdge.Net.HTTP.HttpMessage:
    CONSTRUCTOR PUBLIC MyMessage():
        SUPER(‸).
    END CONSTRUCTOR.
END CLASS.
"#,
    );
    let answer = help(&mut session, &case);
    assert_eq!(
        labels(&answer),
        ["CONSTRUCTOR PROTECTED HttpMessage()"],
        "{answer}"
    );
}

// ---------------------------------------------------------------------------
// A type that the catalog does not give whole, and a documentation-only row
// ---------------------------------------------------------------------------

#[test]
fn a_member_of_a_type_that_is_not_complete_still_shows_its_signatures_and_picks_none() {
    let mut cases = Cases::new();
    let mut session = session_for(&cases);
    // `OpenEdge.Core.String` is not complete: another `Join` may exist.
    let case = cases.program(
        &mut session,
        "oStr = OpenEdge.Core.String:Join(cArr‸, \",\").\n",
    );
    let answer = help(&mut session, &case);
    assert_eq!(
        labels(&answer)
            .iter()
            .filter(|label| label.starts_with("METHOD STATIC Join("))
            .count(),
        3,
        "{answer}"
    );
    assert!(
        no_active_signature(&answer),
        "no overload is picked in an open set: {answer}"
    );
    assert_eq!(answer["signatures"][0]["activeParameter"], 0, "{answer}");

    // The constructors of the type, with no active one either.
    let case = cases.program(&mut session, "oStr = NEW OpenEdge.Core.String(\"a\"‸).\n");
    let answer = help(&mut session, &case);
    assert_eq!(labels(&answer).len(), 3, "{answer}");
    assert!(no_active_signature(&answer), "{answer}");
}

#[test]
fn a_documentation_only_row_is_shown_and_gets_no_hint() {
    let mut cases = Cases::new();
    let mut session = session_for(&cases);
    let case = cases.program(&mut session, "lOk = oClass:HasAnnotation(\"x\"‸).\n");
    let answer = help(&mut session, &case);
    assert_eq!(
        labels(&answer),
        ["METHOD HasAnnotation(INPUT arg1 AS ?) AS LOGICAL"],
        "{answer}"
    );
    assert!(no_active_signature(&answer), "{answer}");
    assert!(
        answer["signatures"][0]["documentation"]["value"]
            .as_str()
            .unwrap()
            .contains("From the documentation only"),
        "{answer}"
    );
    assert_eq!(hints(&mut session, &case), []);
}

// ---------------------------------------------------------------------------
// Parameter-name hints
// ---------------------------------------------------------------------------

#[test]
fn a_call_with_one_known_built_in_target_gets_parameter_name_hints_with_the_mode() {
    let mut cases = Cases::new();
    let mut session = session_for(&cases);
    let marked = "cMsg = oErr:GetMessage(2).\n\
                  cText = oUri:GetQueryValue(\"a\").\n\
                  iNum = oUri:GetPathSegments(cSegs).\n\
                  cText = oJson:GetJsonText(\"p\").\n\
                  lOk = oJson:Add(\"n\", oJson).\n\
                  oErr = NEW Progress.Lang.AppError(\"m\", 2).\n\
                  cArr = OpenEdge.Net.URI:SplitUri(\"u\").‸\n";
    let case = cases.program(&mut session, marked);
    let found = hints(&mut session, &case);
    let hint = |label: &str, rest: &str| (label.to_string(), rest.to_string());
    assert_eq!(
        found,
        [
            hint("index:", "2)."),
            hint("pcName:", "\"a\")."),
            // The call does not write the mode of an `OUTPUT` parameter, so the hint does.
            hint("OUTPUT pSegments:", "cSegs)."),
            hint("propertyName:", "\"p\")."),
            hint("propertyName:", "\"n\", oJson)."),
            hint("objectRef:", "oJson)."),
            hint("errorMessage:", "\"m\", 2)."),
            hint("messageNum:", "2)."),
            hint("pData:", "\"u\")."),
        ],
        "{found:?}"
    );
}

#[test]
fn a_built_in_call_that_the_arguments_leave_with_several_overloads_gets_no_hint() {
    let mut cases = Cases::new();
    let mut session = session_for(&cases);
    // `Write` has overloads with `OUTPUT`, `INPUT` and `INPUT-OUTPUT` at the first position;
    // `Add("n", ?)` fits every `Add` overload; `?` fits both constructors of `URI` with two
    // parameters.
    let marked = "lOk = oJson:Write(cText).\n\
                  lOk = oJson:Add(\"n\", ?).\n\
                  oUri = NEW OpenEdge.Net.URI(?, \"h\").‸\n";
    let case = cases.program(&mut session, marked);
    assert_eq!(hints(&mut session, &case), []);
}

#[test]
fn a_built_in_call_of_a_type_that_is_not_complete_gets_no_hint() {
    let mut cases = Cases::new();
    let mut session = session_for(&cases);
    // `Trim("x")` has one overload with one parameter, but the type is open.
    let case = cases.program(&mut session, "oStr:Trim(\"x\").‸\n");
    assert_eq!(hints(&mut session, &case), []);
}
