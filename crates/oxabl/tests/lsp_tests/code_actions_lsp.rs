//! `textDocument/codeAction`: the source actions that fix keyword case and
//! expand keyword abbreviations, through the real `oxabl lsp` over stdio. All ABL
//! fixtures are synthetic.

use crate::session;

use std::path::Path;

use serde_json::{Value, json};
use session::{Session, file_uri};

const CASE_KIND: &str = "source.fixKeywordCase.oxabl";
const EXPAND_KIND: &str = "source.expandAbbreviations.oxabl";
const ORGANIZE_PARENT: &str = "source.organizeImports";
const ORGANIZE_KIND: &str = "source.organizeImports.oxabl";
const STRIP_KIND: &str = "source.stripAppBuilder.oxabl";

/// Abbreviated keywords in lower case, a macro and an include, and text that is
/// not a keyword: a string, a comment, a name that abbreviates a keyword, a
/// function, and the text of directives.
const SOURCE: &str = "\
def var term as char no-undo.
def var n as int no-undo.
{inc.i &kind=def}
term = \"def var in a string\". /* def var in a comment */
&SCOPED-DEFINE body def var x as int.
&IF DEFINED(opt) &THEN
def var y as int no-undo.
&ENDIF
if n eq 1 then n = int(term) + log(10).
message \"😀\" view-as alert-box. def var after as int.
";

/// [`SOURCE`] after the case action under `keyword_case = "Uppercase"`.
const CASED: &str = "\
DEF VAR term AS CHAR NO-UNDO.
DEF VAR n AS INT NO-UNDO.
{inc.i &kind=def}
term = \"def var in a string\". /* def var in a comment */
&SCOPED-DEFINE body def var x as int.
&IF DEFINED(opt) &THEN
DEF VAR y AS INT NO-UNDO.
&ENDIF
IF n EQ 1 THEN n = INT(term) + LOG(10).
MESSAGE \"😀\" VIEW-AS alert-box. DEF VAR after AS INT.
";

/// [`SOURCE`] after the expand action under `keyword_case = "Uppercase"`: each
/// word that the action writes in full is in upper case, other words stay.
const EXPANDED: &str = "\
DEFINE VARIABLE term as CHARACTER no-undo.
DEFINE VARIABLE n as INTEGER no-undo.
{inc.i &kind=def}
term = \"def var in a string\". /* def var in a comment */
&SCOPED-DEFINE body def var x as int.
&IF DEFINED(opt) &THEN
DEFINE VARIABLE y as INTEGER no-undo.
&ENDIF
if n eq 1 then n = int(term) + log(10).
message \"😀\" view-as alert-box. DEFINE VARIABLE after as INTEGER.
";

fn project(style: &str) -> tempfile::TempDir {
    let dir = tempfile::tempdir().unwrap();
    std::fs::write(
        dir.path().join("oxabl.toml"),
        format!("[workspace]\nname = \"actions\"\n{style}"),
    )
    .unwrap();
    std::fs::write(dir.path().join("inc.i"), "def var fromInclude as int.\n").unwrap();
    dir
}

const UPPER: &str = "[workspace.style]\nkeyword_case = \"Uppercase\"\n";

/// The client capabilities of an editor that takes `CodeAction` literals.
fn literal_support() -> Value {
    json!({"textDocument": {"codeAction": {"codeActionLiteralSupport": {
        "codeActionKind": {"valueSet": ["source"]}
    }}}})
}

fn open(style: &str, text: &str) -> (tempfile::TempDir, Session, std::path::PathBuf) {
    let dir = project(style);
    let mut session = Session::start_with(dir.path(), literal_support());
    let path = dir.path().join("main.p");
    session.open(&path, text);
    (dir, session, path)
}

fn range(from: (u32, u32), to: (u32, u32)) -> Value {
    json!({
        "start": {"line": from.0, "character": from.1},
        "end": {"line": to.0, "character": to.1}
    })
}

/// What one code action request produced.
struct Answered {
    actions: Vec<Value>,
    /// Every `window/showMessage` and `window/logMessage` sent before the answer.
    notes: Vec<Value>,
}

/// The answer to a code action request: `only` kinds, and the trigger.
#[track_caller]
fn ask(
    session: &mut Session,
    path: &Path,
    range: Value,
    only: Option<&[&str]>,
    trigger: Option<u32>,
) -> Answered {
    let mut context = json!({"diagnostics": []});
    if let Some(only) = only {
        context["only"] = json!(only);
    }
    if let Some(trigger) = trigger {
        context["triggerKind"] = json!(trigger);
    }
    let id = session.next_request_id();
    session.send(json!({
        "jsonrpc": "2.0", "id": id, "method": "textDocument/codeAction",
        "params": {"textDocument": {"uri": file_uri(path)}, "range": range, "context": context}
    }));
    let mut notes = Vec::new();
    loop {
        let message = session.wait_for(|_| true);
        if message["id"] == json!(id) && message.get("method").is_none() {
            assert!(message.get("error").is_none(), "{message}");
            let actions = message["result"].as_array().cloned().unwrap_or_default();
            return Answered { actions, notes };
        }
        if message["method"] == json!("window/showMessage")
            || message["method"] == json!("window/logMessage")
        {
            notes.push(message);
        }
    }
}

fn actions(
    session: &mut Session,
    path: &Path,
    range: Value,
    only: Option<&[&str]>,
    trigger: Option<u32>,
) -> Vec<Value> {
    ask(session, path, range, only, trigger).actions
}

fn only(kind: &'static str) -> Option<&'static [&'static str]> {
    Some(std::slice::from_ref(Box::leak(Box::new(kind))))
}

const WHOLE: ((u32, u32), (u32, u32)) = ((0, 0), (0, 0));

#[track_caller]
fn the_action(actions: &[Value], kind: &str) -> Value {
    let found: Vec<&Value> = actions
        .iter()
        .filter(|a| a["kind"] == json!(kind))
        .collect();
    assert_eq!(found.len(), 1, "one `{kind}` action in {actions:?}");
    found[0].clone()
}

/// The byte offset of an LSP position (UTF-16 columns) in `text`.
fn offset(text: &str, line: u64, character: u64) -> usize {
    let mut start = 0;
    for _ in 0..line {
        start += text[start..].find('\n').expect("a line") + 1;
    }
    let mut units = 0;
    for (at, ch) in text[start..].char_indices() {
        if units >= character {
            return start + at;
        }
        units += ch.len_utf16() as u64;
    }
    text.len()
}

/// `text` with the edits of `action` applied.
#[track_caller]
fn apply(text: &str, path: &Path, action: &Value) -> String {
    let changes = &action["edit"]["changes"][file_uri(path)];
    let mut spans: Vec<(usize, usize, &str)> = changes
        .as_array()
        .unwrap_or_else(|| panic!("edits for the file in {action}"))
        .iter()
        .map(|edit| {
            let at = |p: &Value| {
                offset(
                    text,
                    p["line"].as_u64().unwrap(),
                    p["character"].as_u64().unwrap(),
                )
            };
            (
                at(&edit["range"]["start"]),
                at(&edit["range"]["end"]),
                edit["newText"].as_str().unwrap(),
            )
        })
        .collect();
    spans.sort_by_key(|span| span.0);
    let mut out = String::new();
    let mut at = 0;
    for (start, end, new_text) in spans {
        assert!(at <= start, "edits overlap: {changes}");
        out.push_str(&text[at..start]);
        out.push_str(new_text);
        at = end;
    }
    out.push_str(&text[at..]);
    out
}

#[test]
fn the_capability_lists_the_quick_fix_and_source_kinds() {
    let dir = project("");
    let session = Session::start(dir.path());
    let provider = &session.initialized["result"]["capabilities"]["codeActionProvider"];
    assert_eq!(
        provider["codeActionKinds"],
        json!([
            "quickfix",
            CASE_KIND,
            EXPAND_KIND,
            ORGANIZE_PARENT,
            ORGANIZE_KIND,
            STRIP_KIND,
            "refactor.extract.variable.oxabl",
            "refactor.inline.variable.oxabl"
        ]),
        "{provider}"
    );
}

#[test]
fn fix_keyword_case_writes_every_keyword_of_the_file() {
    let (_dir, mut session, path) = open(UPPER, SOURCE);
    let offered = actions(
        &mut session,
        &path,
        range(WHOLE.0, WHOLE.1),
        only(CASE_KIND),
        None,
    );
    let action = the_action(&offered, CASE_KIND);
    assert_eq!(action["title"], json!("Fix keyword case"));
    assert_eq!(apply(SOURCE, &path, &action), CASED);
    assert_eq!(offered.len(), 1, "only the requested kind: {offered:?}");
}

/// A save action asks with the range of the whole document. It is the whole-file
/// action, not a selection.
#[test]
fn a_range_over_the_whole_file_gives_the_whole_file_action() {
    let (_dir, mut session, path) = open(UPPER, SOURCE);
    let end_line = SOURCE.lines().count() as u32;
    let offered = actions(
        &mut session,
        &path,
        range((0, 0), (end_line, 0)),
        only(CASE_KIND),
        None,
    );
    let action = the_action(&offered, CASE_KIND);
    assert_eq!(action["title"], json!("Fix keyword case"));
    assert_eq!(apply(SOURCE, &path, &action), CASED);
}

#[test]
fn expand_abbreviations_writes_each_abbreviation_in_full() {
    let (_dir, mut session, path) = open(UPPER, SOURCE);
    let offered = actions(
        &mut session,
        &path,
        range(WHOLE.0, WHOLE.1),
        only(EXPAND_KIND),
        None,
    );
    let action = the_action(&offered, EXPAND_KIND);
    assert_eq!(action["title"], json!("Expand keyword abbreviations"));
    assert_eq!(apply(SOURCE, &path, &action), EXPANDED);
}

#[test]
fn expansion_takes_the_case_of_each_word_when_the_style_preserves() {
    let (_dir, mut session, path) = open("", "def var a as int.\nDEF VAR b AS INT.\n");
    let offered = actions(
        &mut session,
        &path,
        range(WHOLE.0, WHOLE.1),
        only(EXPAND_KIND),
        None,
    );
    assert_eq!(
        apply(
            "def var a as int.\nDEF VAR b AS INT.\n",
            &path,
            &the_action(&offered, EXPAND_KIND)
        ),
        "define variable a as integer.\nDEFINE VARIABLE b AS INTEGER.\n"
    );
}

#[test]
fn a_selection_changes_only_the_keywords_it_touches() {
    let (_dir, mut session, path) = open(UPPER, SOURCE);
    // Line 1 only: `def var n as int no-undo.`
    let offered = actions(
        &mut session,
        &path,
        range((1, 0), (1, 24)),
        only(CASE_KIND),
        None,
    );
    let action = the_action(&offered, CASE_KIND);
    assert_eq!(action["title"], json!("Fix keyword case in selection"));
    assert_eq!(
        apply(SOURCE, &path, &action),
        SOURCE.replace("def var n as int no-undo.", "DEF VAR n AS INT NO-UNDO.")
    );
    let offered = actions(
        &mut session,
        &path,
        range((1, 0), (1, 24)),
        only(EXPAND_KIND),
        None,
    );
    assert_eq!(
        apply(SOURCE, &path, &the_action(&offered, EXPAND_KIND)),
        SOURCE.replace(
            "def var n as int no-undo.",
            "DEFINE VARIABLE n as INTEGER no-undo."
        )
    );
}

/// A selection in the middle of the line, with an astral character before the
/// keywords: the edit ranges use the negotiated encoding (UTF-16 here).
#[test]
fn a_selection_after_an_astral_character_edits_the_right_columns() {
    let line = "message \"😀😀\" view-as alert-box. def var after as int.\n";
    let (_dir, mut session, path) = open(UPPER, line);
    // From the `def` to the end of the line, in UTF-16 columns.
    let start = line
        .find("def")
        .map(|at| line[..at].encode_utf16().count())
        .unwrap() as u32;
    let end = line.trim_end().encode_utf16().count() as u32;
    let offered = actions(
        &mut session,
        &path,
        range((0, start), (0, end)),
        only(CASE_KIND),
        None,
    );
    assert_eq!(
        apply(line, &path, &the_action(&offered, CASE_KIND)),
        "message \"😀😀\" view-as alert-box. DEF VAR after AS INT.\n"
    );
}

#[test]
fn the_case_action_is_not_offered_when_the_style_keeps_the_case() {
    let (_dir, mut session, path) = open("", SOURCE);
    let offered = actions(&mut session, &path, range(WHOLE.0, WHOLE.1), None, Some(1));
    let kinds: Vec<&Value> = offered.iter().map(|a| &a["kind"]).collect();
    assert_eq!(kinds, [&json!(EXPAND_KIND)], "{offered:?}");
}

#[test]
fn nothing_is_offered_when_there_is_nothing_to_change() {
    let (_dir, mut session, path) = open(UPPER, CASED);
    let offered = actions(
        &mut session,
        &path,
        range(WHOLE.0, WHOLE.1),
        only(CASE_KIND),
        None,
    );
    assert!(offered.is_empty(), "{offered:?}");
    // Nor after the action: its result has nothing left to fix.
    let (_dir, mut session, path) = open(UPPER, EXPANDED);
    let offered = actions(
        &mut session,
        &path,
        range(WHOLE.0, WHOLE.1),
        only(EXPAND_KIND),
        None,
    );
    assert!(offered.is_empty(), "{offered:?}");
}

#[test]
fn the_requested_kinds_select_the_actions() {
    let (_dir, mut session, path) = open(UPPER, SOURCE);
    let kinds = |offered: Vec<Value>| -> Vec<String> {
        offered
            .iter()
            .map(|a| a["kind"].as_str().unwrap().to_string())
            .collect()
    };
    let whole = range(WHOLE.0, WHOLE.1);
    // A parent kind takes its children, and `quickfix` takes none of them.
    let source = actions(&mut session, &path, whole.clone(), Some(&["source"]), None);
    assert_eq!(kinds(source), [CASE_KIND, EXPAND_KIND]);
    let none = actions(
        &mut session,
        &path,
        whole.clone(),
        Some(&["quickfix"]),
        None,
    );
    assert!(none.is_empty(), "{none:?}");
    // A kind that only shares a prefix is not a child.
    let none = actions(&mut session, &path, whole, Some(&["source.fix"]), None);
    assert!(none.is_empty(), "{none:?}");
}

/// A light bulb asks at each cursor move: no whole-file work for it.
#[test]
fn an_automatic_request_with_no_kind_gets_no_source_action() {
    let (_dir, mut session, path) = open(UPPER, SOURCE);
    let whole = range(WHOLE.0, WHOLE.1);
    let automatic = actions(&mut session, &path, whole.clone(), None, Some(2));
    assert!(automatic.is_empty(), "{automatic:?}");
    let invoked = actions(&mut session, &path, whole.clone(), None, Some(1));
    assert_eq!(invoked.len(), 2, "{invoked:?}");
    let unstated = actions(&mut session, &path, whole, None, None);
    assert_eq!(unstated.len(), 2, "{unstated:?}");
}

#[test]
fn a_buffer_that_does_not_parse_gets_no_action_and_no_popup() {
    let text = "def var a as .\nDO:\n";
    let (_dir, mut session, path) = open(UPPER, text);
    let answer = ask(
        &mut session,
        &path,
        range(WHOLE.0, WHOLE.1),
        only(CASE_KIND),
        None,
    );
    assert!(answer.actions.is_empty(), "{:?}", answer.actions);
    // The refusal goes to the log, and nothing is shown to the person.
    let text = |m: &Value| {
        m["params"]["message"]
            .as_str()
            .unwrap_or_default()
            .to_string()
    };
    let logged: Vec<String> = answer
        .notes
        .iter()
        .filter(|m| m["method"] == json!("window/logMessage"))
        .map(text)
        .collect();
    assert!(
        logged
            .iter()
            .any(|t| t.contains("was not offered") && t.contains("parse errors")),
        "{logged:?}"
    );
    assert!(
        answer
            .notes
            .iter()
            .all(|m| m["method"] != json!("window/showMessage")),
        "{:?}",
        answer.notes
    );
}

#[test]
fn the_actions_follow_the_format_switch() {
    let (_dir, mut session, path) = open(
        &format!("{UPPER}[workspace.features]\nformat = false\n"),
        SOURCE,
    );
    let offered = actions(
        &mut session,
        &path,
        range(WHOLE.0, WHOLE.1),
        only("source"),
        None,
    );
    assert!(offered.is_empty(), "{offered:?}");
}

#[test]
fn a_buffer_that_is_not_open_gets_no_action() {
    let (dir, mut session, _path) = open(UPPER, SOURCE);
    let other = dir.path().join("other.p");
    let offered = actions(
        &mut session,
        &other,
        range(WHOLE.0, WHOLE.1),
        only("source"),
        None,
    );
    assert!(offered.is_empty(), "{offered:?}");
}

/// The action works on the buffer, not on the file on disk.
#[test]
fn the_action_reads_the_edited_buffer() {
    let (_dir, mut session, path) = open(UPPER, "def var a as int.\n");
    session.send(json!({
        "jsonrpc": "2.0", "method": "textDocument/didChange",
        "params": {
            "textDocument": {"uri": file_uri(&path), "version": 2},
            "contentChanges": [{"text": "def var b as char.\n"}]
        }
    }));
    let offered = actions(
        &mut session,
        &path,
        range(WHOLE.0, WHOLE.1),
        only(CASE_KIND),
        None,
    );
    assert_eq!(
        apply(
            "def var b as char.\n",
            &path,
            &the_action(&offered, CASE_KIND)
        ),
        "DEF VAR b AS CHAR.\n"
    );
}

/// A client with no `codeActionLiteralSupport` cannot take a `CodeAction`; the
/// protocol asks for a `Command`, and the server has none.
#[test]
fn a_client_without_literal_support_gets_no_action() {
    let dir = project(UPPER);
    let mut session = Session::start(dir.path());
    let path = dir.path().join("main.p");
    session.open(&path, SOURCE);
    let offered = actions(
        &mut session,
        &path,
        range(WHOLE.0, WHOLE.1),
        only("source"),
        None,
    );
    assert!(offered.is_empty(), "{offered:?}");
}

/// A tripped guard or a panic is a defect of oxabl: the person sees a warning,
/// and the buffer gets no action.
#[test]
fn a_defect_is_shown_to_the_person_and_gives_no_action() {
    let text = "/* OXABL-TEST-PANIC:format */\ndef var a as int.\n";
    let (_dir, mut session, path) = open(UPPER, text);
    let answer = ask(
        &mut session,
        &path,
        range(WHOLE.0, WHOLE.1),
        only(CASE_KIND),
        None,
    );
    assert!(answer.actions.is_empty(), "{:?}", answer.actions);
    let shown: Vec<&Value> = answer
        .notes
        .iter()
        .filter(|m| m["method"] == json!("window/showMessage"))
        .collect();
    assert_eq!(shown.len(), 1, "{:?}", answer.notes);
    let message = shown[0]["params"]["message"].as_str().unwrap();
    assert!(message.contains("was not offered"), "{message}");
}

/// Edits of a CRLF buffer keep its line ends, and the positions after the first
/// line count from the right byte.
#[test]
fn a_buffer_with_crlf_line_ends_is_edited_in_place() {
    let text = "def var a as int.\r\n/* c */\r\ndef var b as int.\r\n";
    let (_dir, mut session, path) = open(UPPER, text);
    let offered = actions(
        &mut session,
        &path,
        range(WHOLE.0, WHOLE.1),
        only(EXPAND_KIND),
        None,
    );
    assert_eq!(
        apply(text, &path, &the_action(&offered, EXPAND_KIND)),
        "DEFINE VARIABLE a as INTEGER.\r\n/* c */\r\nDEFINE VARIABLE b as INTEGER.\r\n"
    );
    // A selection on the last line only.
    let offered = actions(
        &mut session,
        &path,
        range((2, 0), (2, 17)),
        only(CASE_KIND),
        None,
    );
    assert_eq!(
        apply(text, &path, &the_action(&offered, CASE_KIND)),
        "def var a as int.\r\n/* c */\r\nDEF VAR b AS INT.\r\n"
    );
}

/// The actions never respell a file name or a class: `run src/init.p` stays, and
/// so does `new Log()`.
#[test]
fn file_names_and_classes_keep_their_spelling() {
    let text = "\
using acme.* from propath.
run src/init.p.
input from data/input.txt.
o = new Log().
o = cast(p, Variable).
def var a as Int no-undo.
def var b as int no-undo.
";
    let (_dir, mut session, path) = open(UPPER, text);
    let mut fixed = |kind: &'static str| {
        let offered = actions(
            &mut session,
            &path,
            range(WHOLE.0, WHOLE.1),
            only(kind),
            None,
        );
        apply(text, &path, &the_action(&offered, kind))
    };
    assert_eq!(
        fixed(CASE_KIND),
        "\
USING acme.* FROM PROPATH.
RUN src/init.p.
INPUT FROM data/input.txt.
o = NEW Log().
o = CAST(p, Variable).
DEF VAR a AS Int NO-UNDO.
DEF VAR b AS INT NO-UNDO.
"
    );
    assert_eq!(
        fixed(EXPAND_KIND),
        "\
using acme.* from propath.
run src/init.p.
input from data/input.txt.
o = new Log().
o = cast(p, Variable).
DEFINE VARIABLE a as Int no-undo.
DEFINE VARIABLE b as INTEGER no-undo.
"
    );
}

/// A declared name keeps its spelling at the declaration and at every use, and a
/// member after `:` keeps it too.
#[test]
fn declared_names_and_members_keep_their_spelling() {
    let text = "\
Def var Procedure as charact no-undo.
def temp-table tt no-undo field Init as int.
Update Procedure.
if Procedure matches \"*.p\" then message tt.Init.
o:Add(\"a\", 1).
";
    let (_dir, mut session, path) = open(UPPER, text);
    let mut fixed = |kind: &'static str| {
        let offered = actions(
            &mut session,
            &path,
            range(WHOLE.0, WHOLE.1),
            only(kind),
            None,
        );
        apply(text, &path, &the_action(&offered, kind))
    };
    assert_eq!(
        fixed(CASE_KIND),
        "\
DEF VAR Procedure AS CHARACT NO-UNDO.
DEF TEMP-TABLE tt NO-UNDO FIELD Init AS INT.
UPDATE Procedure.
IF Procedure MATCHES \"*.p\" THEN MESSAGE tt.Init.
o:Add(\"a\", 1).
"
    );
    assert_eq!(
        fixed(EXPAND_KIND),
        "\
DEFINE VARIABLE Procedure as CHARACTER no-undo.
DEFINE temp-table tt no-undo field Init as INTEGER.
Update Procedure.
if Procedure matches \"*.p\" then message tt.Init.
o:Add(\"a\", 1).
"
    );
}

/// The expand action never writes `VAR` in full: `VAR CHARACTER c.` is a
/// statement, and `VARIABLE CHARACTER c.` does not compile.
#[test]
fn the_var_statement_is_not_expanded() {
    let text = "var char c.\ndef var d as int.\n";
    let (_dir, mut session, path) = open(UPPER, text);
    let offered = actions(
        &mut session,
        &path,
        range(WHOLE.0, WHOLE.1),
        only(EXPAND_KIND),
        None,
    );
    assert_eq!(
        apply(text, &path, &the_action(&offered, EXPAND_KIND)),
        "var CHARACTER c.\nDEFINE VARIABLE d as INTEGER.\n"
    );
}

// Organize USINGs and strip AppBuilder markup.

const CLASSES: &str = "[workspace.sources]\ninclude_paths = [\"src\"]\n";

/// A project whose include path `src` holds three classes.
fn open_classes(text: &str) -> (tempfile::TempDir, Session, std::path::PathBuf) {
    let dir = project(CLASSES);
    for (name, file) in [
        ("app.util.Helper", "app/util/Helper"),
        ("app.util.Logger", "app/util/Logger"),
        ("app.model.Order", "app/model/Order"),
    ] {
        let path = dir.path().join(format!("src/{file}.cls"));
        std::fs::create_dir_all(path.parent().unwrap()).unwrap();
        std::fs::write(path, format!("CLASS {name}:\nEND CLASS.\n")).unwrap();
    }
    let mut session = Session::start_with(dir.path(), literal_support());
    let path = dir.path().join("main.p");
    session.open(&path, text);
    (dir, session, path)
}

fn logged(answer: &Answered) -> Vec<String> {
    answer
        .notes
        .iter()
        .filter(|m| m["method"] == json!("window/logMessage"))
        .map(|m| {
            m["params"]["message"]
                .as_str()
                .unwrap_or_default()
                .to_string()
        })
        .collect()
}

const MESSY: &str =
    "USING app.util.Logger.\nUSING app.util.Helper.\n\nl = NEW Logger().\no = NEW Order().\n";
const TIDY: &str =
    "USING app.model.Order.\nUSING app.util.Logger.\n\nl = NEW Logger().\no = NEW Order().\n";

#[test]
fn organize_usings_sorts_removes_and_adds() {
    let (_dir, mut session, path) = open_classes(MESSY);
    let offered = actions(
        &mut session,
        &path,
        range(WHOLE.0, WHOLE.1),
        only(ORGANIZE_KIND),
        None,
    );
    let action = the_action(&offered, ORGANIZE_KIND);
    assert_eq!(action["title"], json!("Organize USINGs"));
    assert_eq!(apply(MESSY, &path, &action), TIDY);
}

#[test]
fn the_parent_kinds_ask_for_organize_usings() {
    let (_dir, mut session, path) = open_classes(MESSY);
    for want in [ORGANIZE_PARENT, "source"] {
        let offered = actions(
            &mut session,
            &path,
            range(WHOLE.0, WHOLE.1),
            Some(&[want]),
            None,
        );
        let kinds: Vec<&str> = offered
            .iter()
            .map(|a| a["kind"].as_str().unwrap())
            .collect();
        assert!(kinds.contains(&ORGANIZE_KIND), "{want}: {kinds:?}");
    }
    let offered = actions(
        &mut session,
        &path,
        range(WHOLE.0, WHOLE.1),
        Some(&["source.organize"]),
        None,
    );
    assert!(offered.is_empty(), "{offered:?}");
}

#[test]
fn organize_usings_is_not_offered_for_an_automatic_request_or_when_nothing_changes() {
    let (_dir, mut session, path) = open_classes(MESSY);
    let automatic = actions(&mut session, &path, range(WHOLE.0, WHOLE.1), None, Some(2));
    assert!(automatic.is_empty(), "{automatic:?}");
    let (_dir, mut session, path) = open_classes(TIDY);
    let offered = actions(
        &mut session,
        &path,
        range(WHOLE.0, WHOLE.1),
        only(ORGANIZE_KIND),
        None,
    );
    assert!(offered.is_empty(), "{offered:?}");
}

#[test]
fn a_using_that_may_be_needed_stays_and_the_title_says_why() {
    let text = "USING app.util.Logger.\nUSING app.model.Order.\n\no = DYNAMIC-NEW cn ().\nl = NEW Logger().\n";
    let (_dir, mut session, path) = open_classes(text);
    let answer = ask(
        &mut session,
        &path,
        range(WHOLE.0, WHOLE.1),
        only(ORGANIZE_KIND),
        None,
    );
    let action = the_action(&answer.actions, ORGANIZE_KIND);
    assert_eq!(
        action["title"],
        json!(
            "Organize USINGs (keeps 1 that may be needed: DYNAMIC-NEW can create any class by its name)"
        )
    );
    assert_eq!(
        apply(text, &path, &action),
        "USING app.model.Order.\nUSING app.util.Logger.\n\no = DYNAMIC-NEW cn ().\nl = NEW Logger().\n"
    );
    assert!(
        logged(&answer)
            .iter()
            .any(|m| m.contains("kept `USING app.model.Order`")),
        "{:?}",
        logged(&answer)
    );
}

#[test]
fn a_name_in_a_string_gives_no_action_and_the_log_says_why() {
    let text = "USING app.util.Helper.\n\nDISPLAY \"Helper\".\n";
    let (_dir, mut session, path) = open_classes(text);
    let answer = ask(
        &mut session,
        &path,
        range(WHOLE.0, WHOLE.1),
        only(ORGANIZE_KIND),
        None,
    );
    assert!(answer.actions.is_empty(), "{:?}", answer.actions);
    assert!(
        logged(&answer)
            .iter()
            .any(|m| m.contains("`helper` is written in a string")),
        "{:?}",
        logged(&answer)
    );
}

#[test]
fn organize_usings_reads_the_text_of_the_buffer_and_not_the_disk() {
    let (dir, mut session, path) = open_classes("DISPLAY 1.\n");
    std::fs::write(&path, MESSY).unwrap();
    let offered = actions(
        &mut session,
        &path,
        range(WHOLE.0, WHOLE.1),
        only(ORGANIZE_KIND),
        None,
    );
    assert!(offered.is_empty(), "{offered:?}");
    drop(dir);
}

#[test]
fn an_include_file_gets_no_organize_action() {
    let dir = project(CLASSES);
    let mut session = Session::start_with(dir.path(), literal_support());
    let path = dir.path().join("part.i");
    session.open(&path, "USING app.util.Logger.\nUSING app.model.Order.\n");
    let answer = ask(
        &mut session,
        &path,
        range(WHOLE.0, WHOLE.1),
        only(ORGANIZE_KIND),
        None,
    );
    assert!(answer.actions.is_empty(), "{:?}", answer.actions);
    assert!(
        logged(&answer).iter().any(|m| m.contains("include file")),
        "{:?}",
        logged(&answer)
    );
}

const MARKED: &str = "&ANALYZE-SUSPEND _CREATE-WINDOW\nDISPLAY 1.\n/* _UIB-CODE-BLOCK-END */\n&ANALYZE-RESUME\nDISPLAY 2.\n";

#[test]
fn strip_appbuilder_removes_the_markers_and_says_what_it_costs() {
    let (_dir, mut session, path) = open("", MARKED);
    let offered = actions(
        &mut session,
        &path,
        range(WHOLE.0, WHOLE.1),
        only(STRIP_KIND),
        None,
    );
    let action = the_action(&offered, STRIP_KIND);
    assert_eq!(
        action["title"],
        json!("Strip AppBuilder markup (the file no longer opens in the AppBuilder)")
    );
    assert_eq!(apply(MARKED, &path, &action), "DISPLAY 1.\nDISPLAY 2.\n");
}

#[test]
fn strip_appbuilder_is_offered_only_for_a_file_that_has_markers() {
    let (_dir, mut session, path) = open("", "DISPLAY 1.\n/* note */\n");
    let offered = actions(
        &mut session,
        &path,
        range(WHOLE.0, WHOLE.1),
        only(STRIP_KIND),
        None,
    );
    assert!(offered.is_empty(), "{offered:?}");
    let invoked = actions(&mut session, &path, range(WHOLE.0, WHOLE.1), None, Some(1));
    assert!(
        invoked.iter().all(|a| a["kind"] != json!(STRIP_KIND)),
        "{invoked:?}"
    );
}

#[test]
fn strip_appbuilder_in_a_selection_touches_only_its_lines() {
    let (_dir, mut session, path) = open("", MARKED);
    let offered = actions(
        &mut session,
        &path,
        range((0, 0), (0, 5)),
        only(STRIP_KIND),
        None,
    );
    let action = the_action(&offered, STRIP_KIND);
    assert!(
        action["title"]
            .as_str()
            .unwrap()
            .starts_with("Strip AppBuilder markup in selection")
    );
    assert_eq!(
        apply(MARKED, &path, &action),
        "DISPLAY 1.\n/* _UIB-CODE-BLOCK-END */\n&ANALYZE-RESUME\nDISPLAY 2.\n"
    );
}

#[test]
fn strip_appbuilder_works_on_a_file_that_does_not_parse() {
    let text = "&ANALYZE-SUSPEND _CREATE-WINDOW\nDEFINE VARIABLE.\n";
    let (_dir, mut session, path) = open("", text);
    let offered = actions(
        &mut session,
        &path,
        range(WHOLE.0, WHOLE.1),
        only(STRIP_KIND),
        None,
    );
    assert_eq!(
        apply(text, &path, &the_action(&offered, STRIP_KIND)),
        "DEFINE VARIABLE.\n"
    );
}

#[test]
fn the_new_actions_follow_the_format_switch() {
    let dir = project("[workspace.features]\nformat = false\n");
    let mut session = Session::start_with(dir.path(), literal_support());
    let path = dir.path().join("main.p");
    session.open(&path, MARKED);
    let offered = actions(
        &mut session,
        &path,
        range(WHOLE.0, WHOLE.1),
        Some(&["source"]),
        None,
    );
    assert!(offered.is_empty(), "{offered:?}");
}

#[test]
fn an_include_that_is_open_in_the_editor_is_read_as_the_editor_has_it() {
    let text = "USING app.util.Helper.\n\n{uses.i}\n";
    let (dir, mut session, path) = open_classes(text);
    // On disk the include writes nothing; the unsaved buffer writes the class.
    let include = dir.path().join("src/uses.i");
    std::fs::write(&include, "DISPLAY 1.\n").unwrap();
    session.open(&include, "h = NEW Helper().\n");
    let offered = actions(
        &mut session,
        &path,
        range(WHOLE.0, WHOLE.1),
        only(ORGANIZE_KIND),
        None,
    );
    assert!(offered.is_empty(), "{offered:?}");
    // With no buffer for the include, the disk text counts and the `USING` is unused.
    let (dir, mut session, path) = open_classes(text);
    std::fs::write(dir.path().join("src/uses.i"), "DISPLAY 1.\n").unwrap();
    let offered = actions(
        &mut session,
        &path,
        range(WHOLE.0, WHOLE.1),
        only(ORGANIZE_KIND),
        None,
    );
    assert_eq!(
        apply(text, &path, &the_action(&offered, ORGANIZE_KIND)),
        "{uses.i}\n"
    );
}
