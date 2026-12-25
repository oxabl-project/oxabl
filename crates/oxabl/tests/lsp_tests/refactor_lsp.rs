//! The `refactor.*` code actions through the real `oxabl lsp`: extract variable
//! and inline variable. All ABL fixtures are synthetic. `«` and `»` in a
//! fixture mark the selection, and one `«` alone marks the cursor.

use crate::session;

use std::path::Path;

use serde_json::{Value, json};
use session::{Session, file_uri};

const EXTRACT: &str = "refactor.extract.variable.oxabl";
const INLINE: &str = "refactor.inline.variable.oxabl";

struct Project {
    dir: tempfile::TempDir,
    session: Session,
    opened: u32,
    extension: &'static str,
}

/// What one request on one fixture produced.
struct Answer {
    /// The fixture without the marks.
    text: String,
    /// The text after the edit of the action, when one was offered.
    edited: Option<String>,
    /// The messages that the server logged for this request.
    notes: String,
}

impl Project {
    fn new() -> Project {
        Project::with("", &[])
    }

    /// A project with `config` after the common lines of `oxabl.toml`, and
    /// with `files`.
    fn with(config: &str, files: &[(&str, &str)]) -> Project {
        let dir = tempfile::tempdir().unwrap();
        let config = format!(
            "[workspace]\nname = \"r\"\n[workspace.sources]\ninclude_paths = [\".\"]\n{config}"
        );
        std::fs::write(dir.path().join("oxabl.toml"), config).unwrap();
        for (name, text) in files {
            let path = dir.path().join(name);
            std::fs::create_dir_all(path.parent().unwrap()).unwrap();
            std::fs::write(path, text).unwrap();
        }
        std::fs::write(dir.path().join("one.i"), "1").unwrap();
        std::fs::write(dir.path().join("uses.i"), "x = y.\n").unwrap();
        let capabilities = json!({"textDocument": {
            "publishDiagnostics": {},
            "codeAction": {"codeActionLiteralSupport": {
                "codeActionKind": {"valueSet": ["refactor"]}
            }}
        }});
        let session = Session::start_with(dir.path(), capabilities);
        Project {
            dir,
            session,
            opened: 0,
            extension: "p",
        }
    }

    #[track_caller]
    fn ask(&mut self, marked: &str, kind: &str) -> Answer {
        let from = marked.find('«').expect("a mark");
        let to = marked.find('»').map_or(from, |at| at - '«'.len_utf8());
        let text = marked.replace(['«', '»'], "");
        self.opened += 1;
        let name = format!("case{}.{}", self.opened, self.extension);
        let path = self.dir.path().join(name);
        self.session.open(&path, &text);
        let context = json!({"diagnostics": [], "only": [kind], "triggerKind": 1});
        let range = json!({"start": position(&text, from), "end": position(&text, to)});
        let (actions, notes) = self.request(&path, range, context);
        assert!(actions.len() <= 1, "{actions:?}");
        let edited = actions.first().map(|action| {
            assert_eq!(action["kind"], json!(kind), "{action}");
            apply(&text, &path, action)
        });
        Answer {
            text,
            edited,
            notes,
        }
    }

    #[track_caller]
    fn request(&mut self, path: &Path, range: Value, context: Value) -> (Vec<Value>, String) {
        let id = self.session.next_request_id();
        self.session.send(json!({
            "jsonrpc": "2.0", "id": id, "method": "textDocument/codeAction",
            "params": {
                "textDocument": {"uri": file_uri(path)}, "range": range, "context": context
            }
        }));
        let mut notes = String::new();
        loop {
            let message = self.session.wait_for(|_| true);
            if message["id"] == json!(id) && message.get("method").is_none() {
                assert!(message.get("error").is_none(), "{message}");
                let actions = message["result"].as_array().cloned().unwrap_or_default();
                return (actions, notes);
            }
            let text = message["params"]["message"].as_str().unwrap_or_default();
            if text.contains("was not offered") {
                notes.push_str(text);
                notes.push('\n');
            }
        }
    }

    /// Each `(fixture, expected text after the edit)`.
    #[track_caller]
    fn allows(&mut self, kind: &str, cases: &[(&str, &str)]) {
        for (marked, expected) in cases {
            let answer = self.ask(marked, kind);
            assert_eq!(
                answer.edited.as_deref(),
                Some(*expected),
                "for:\n{marked}\n{}",
                answer.notes
            );
        }
    }

    /// Each `(fixture, part of the reason)`.
    #[track_caller]
    fn refuses(&mut self, kind: &str, cases: &[(&str, &str)]) {
        for (marked, reason) in cases {
            let answer = self.ask(marked, kind);
            assert_eq!(answer.edited, None, "for:\n{}", answer.text);
            assert!(
                answer.notes.contains(reason),
                "`{reason}` for:\n{marked}\ngot: {}",
                answer.notes
            );
        }
    }
}

fn position(text: &str, at: usize) -> Value {
    let line = text[..at].matches('\n').count();
    let start = text[..at].rfind('\n').map_or(0, |at| at + 1);
    json!({"line": line, "character": text[start..at].encode_utf16().count()})
}

fn offset(text: &str, position: &Value) -> usize {
    let mut start = 0;
    for _ in 0..position["line"].as_u64().unwrap() {
        start += text[start..].find('\n').expect("a line") + 1;
    }
    start + usize::try_from(position["character"].as_u64().unwrap()).unwrap()
}

/// `text` with the edits of `action` applied. The fixtures are ASCII.
#[track_caller]
fn apply(text: &str, path: &Path, action: &Value) -> String {
    let changes = &action["edit"]["changes"][file_uri(path)];
    let mut spans: Vec<(usize, usize, &str)> = changes
        .as_array()
        .unwrap_or_else(|| panic!("edits for the file in {action}"))
        .iter()
        .map(|edit| {
            (
                offset(text, &edit["range"]["start"]),
                offset(text, &edit["range"]["end"]),
                edit["newText"].as_str().unwrap(),
            )
        })
        .collect();
    spans.sort_by_key(|span| (span.0, span.1));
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

/// The declarations that most fixtures share.
macro_rules! vars {
    ($($rest:literal),+) => {
        concat!(
            "DEFINE VARIABLE a AS INTEGER NO-UNDO.\n",
            "DEFINE VARIABLE b AS LOGICAL NO-UNDO.\n",
            "DEFINE VARIABLE c AS CHARACTER NO-UNDO.\n",
            "DEFINE VARIABLE d AS DECIMAL NO-UNDO.\n",
            "DEFINE VARIABLE x AS INT64 NO-UNDO.\n",
            $($rest),+
        )
    };
}

/// A function that the fixtures call.
macro_rules! function {
    ($($rest:literal),+) => {
        vars!(
            "FUNCTION f RETURNS INTEGER (INPUT p AS INTEGER):\n",
            "    RETURN p.\n",
            "END FUNCTION.\n",
            $($rest),+
        )
    };
}

/// An array, an object and a function, for the arguments of calls.
macro_rules! calls {
    ($($rest:literal),+) => {
        function!(
            "DEFINE VARIABLE n AS INTEGER EXTENT 3 NO-UNDO.\n",
            "DEFINE VARIABLE o AS Progress.Lang.Object NO-UNDO.\n",
            $($rest),+
        )
    };
}

#[test]
fn extract_declares_and_assigns_the_value_before_the_statement() {
    let mut project = Project::new();
    project.allows(
        EXTRACT,
        &[
            (
                vars!("x = («a + 1») * 2.\n"),
                vars!(
                    "DEFINE VARIABLE newVariable AS INT64 NO-UNDO.\n",
                    "newVariable = a + 1.\n",
                    "x = newVariable * 2.\n"
                ),
            ),
            // Indentation, and the keyword case of the statement.
            (
                vars!("do:\n    if « a > 1 » then b = true.\nend.\n"),
                vars!(
                    "do:\n",
                    "    define variable newVariable as logical no-undo.\n",
                    "    newVariable = a > 1.\n",
                    "    if  newVariable  then b = true.\n",
                    "end.\n"
                ),
            ),
            (
                vars!("CASE «a + 1»:\n    WHEN 2 THEN b = TRUE.\nEND CASE.\n"),
                vars!(
                    "DEFINE VARIABLE newVariable AS INT64 NO-UNDO.\n",
                    "newVariable = a + 1.\n",
                    "CASE newVariable:\n    WHEN 2 THEN b = TRUE.\nEND CASE.\n"
                ),
            ),
            (
                vars!("FUNCTION g RETURNS LOGICAL ():\n    RETURN «a > 0».\nEND FUNCTION.\n"),
                vars!(
                    "FUNCTION g RETURNS LOGICAL ():\n",
                    "    DEFINE VARIABLE newVariable AS LOGICAL NO-UNDO.\n",
                    "    newVariable = a > 0.\n",
                    "    RETURN newVariable.\n",
                    "END FUNCTION.\n"
                ),
            ),
            (
                vars!("RUN other.p (INPUT «a > 1»).\n"),
                vars!(
                    "DEFINE VARIABLE newVariable AS LOGICAL NO-UNDO.\n",
                    "newVariable = a > 1.\n",
                    "RUN other.p (INPUT newVariable).\n"
                ),
            ),
            (
                function!("f(«7»).\n"),
                function!(
                    "DEFINE VARIABLE newVariable AS INTEGER NO-UNDO.\n",
                    "newVariable = 7.\n",
                    "f(newVariable).\n"
                ),
            ),
            (
                vars!("ASSIGN c = «c + \"x\"».\n"),
                vars!(
                    "DEFINE VARIABLE newVariable AS CHARACTER NO-UNDO.\n",
                    "newVariable = c + \"x\".\n",
                    "ASSIGN c = newVariable.\n"
                ),
            ),
            (
                vars!("d = «d + 1.5».\n"),
                vars!(
                    "DEFINE VARIABLE newVariable AS DECIMAL NO-UNDO.\n",
                    "newVariable = d + 1.5.\n",
                    "d = newVariable.\n"
                ),
            ),
            // A call, with only literals beside it.
            (
                function!("x = «f(1)».\n"),
                function!(
                    "DEFINE VARIABLE newVariable AS INTEGER NO-UNDO.\n",
                    "newVariable = f(1).\n",
                    "x = newVariable.\n"
                ),
            ),
            // A name that the file writes already is not taken again.
            (
                vars!("DEFINE VARIABLE newVariable AS INTEGER NO-UNDO.\nb = «a = 1».\n"),
                vars!(
                    "DEFINE VARIABLE newVariable AS INTEGER NO-UNDO.\n",
                    "DEFINE VARIABLE newVariable2 AS LOGICAL NO-UNDO.\n",
                    "newVariable2 = a = 1.\n",
                    "b = newVariable2.\n"
                ),
            ),
            // Line breaks of the file, and a tab.
            (
                "DEFINE VARIABLE b AS LOGICAL NO-UNDO.\r\nREPEAT:\r\n\tb = «NOT b».\r\nEND.\r\n",
                "DEFINE VARIABLE b AS LOGICAL NO-UNDO.\r\nREPEAT:\r\n\tDEFINE VARIABLE newVariable AS LOGICAL NO-UNDO.\r\n\tnewVariable = NOT b.\r\n\tb = newVariable.\r\nEND.\r\n",
            ),
        ],
    );
}

#[test]
fn extract_refuses_a_statement_that_does_not_evaluate_the_value_once() {
    let mut project = Project::new();
    let not_a_value = "not a value that this statement evaluates once";
    project.refuses(
        EXTRACT,
        &[
            (vars!("DO WHILE «a < 5»:\nEND.\n"), not_a_value),
            (vars!("DO x = 1 TO «a + 1»:\nEND.\n"), not_a_value),
            (vars!("REPEAT WHILE «a < 5»:\nEND.\n"), not_a_value),
            (
                vars!("DEFINE TEMP-TABLE tt FIELD n AS INTEGER.\nFOR EACH tt WHERE tt.n = «a + 1»:\nEND.\n"),
                not_a_value,
            ),
            (
                vars!("CASE a:\n    WHEN «1 + 1» THEN b = TRUE.\nEND CASE.\n"),
                not_a_value,
            ),
            (vars!("MESSAGE «a + 1».\n"), not_a_value),
            (vars!("DISPLAY «a + 1».\n"), not_a_value),
            (vars!("«x» = 1.\n"), not_a_value),
            (vars!("RUN other.p (OUTPUT «x»).\n"), not_a_value),
            (
                vars!("IF b THEN x = «a + 1».\n"),
                "not directly in a block",
            ),
            (
                vars!("IF b THEN. ELSE x = «a + 1».\n"),
                "not directly in a block",
            ),
        ],
    );
}

#[test]
fn extract_refuses_a_place_where_the_order_or_the_count_of_evaluation_matters() {
    let mut project = Project::new();
    project.refuses(
        EXTRACT,
        &[
            (vars!("IF «a > 1» AND b THEN.\n"), "`AND` or `OR`"),
            (vars!("b = b OR «a > 1».\n"), "`AND` or `OR`"),
            (vars!("x = IF b THEN «a + 1» ELSE 0.\n"), "a branch of `IF"),
            (
                function!("x = f(1) + («a + 1»).\n"),
                "another part of the statement has a call",
            ),
            (
                function!("x = («a + 1») + f(1).\n"),
                "another part of the statement has a call",
            ),
            (function!("x = a + «f(1)».\n"), "the value has a call"),
            (function!("x = «f(a)» + x.\n"), "the value has a call"),
            (vars!("x = «a + 1» NO-ERROR.\n"), "`NO-ERROR`"),
            (vars!("ASSIGN x = «a + 1» a = 2.\n"), "more than one pair"),
            (vars!("ASSIGN x = «a + 1» WHEN b.\n"), "`WHEN`"),
            (function!("f(«a»).\n"), "`OUTPUT` argument"),
            (function!("x = f(«a») .\n"), "`OUTPUT` argument"),
        ],
    );
}

#[test]
fn extract_refuses_a_type_that_a_variable_would_change() {
    let mut project = Project::new();
    project.refuses(
        EXTRACT,
        &[
            (
                vars!("FUNCTION g RETURNS DECIMAL ():\n    RETURN 1.\nEND.\nd = «g()».\n"),
                "decimal places",
            ),
            (
                vars!("FUNCTION g RETURNS DECIMAL ():\n    RETURN 1.\nEND.\nd = «g() * 2».\n"),
                "decimal places",
            ),
            (vars!("x = «LENGTH(c)».\n"), "does not know a type"),
            (
                vars!("DEFINE VARIABLE h AS HANDLE NO-UNDO.\nh = «h».\n"),
                "a handle",
            ),
            (
                vars!("DEFINE VARIABLE l AS LONGCHAR NO-UNDO.\nl = «l».\n"),
                "a large value",
            ),
            (
                vars!("DEFINE VARIABLE l AS LONGCHAR NO-UNDO.\nl = «c + c».\n"),
                "longer than a `CHARACTER`",
            ),
            (
                vars!("b = («c + c») = \"x\".\n"),
                "longer than a `CHARACTER`",
            ),
            (
                vars!("DEFINE VARIABLE s AS CHARACTER CASE-SENSITIVE NO-UNDO.\nc = «s».\n"),
                "case-sensitive",
            ),
            (
                vars!("RUN other.p (INPUT «a - 1»).\n"),
                "integer arithmetic",
            ),
        ],
    );
}

#[test]
fn extract_refuses_text_that_is_not_the_files_own() {
    let mut project = Project::new();
    project.refuses(
        EXTRACT,
        &[
            (
                vars!("x = «a + {one.i} + a».\n"),
                "include or of the preprocessor",
            ),
            (
                vars!("x = «a + 1» + {one.i}.\n"),
                "include or of the preprocessor",
            ),
            (
                vars!("&IF TRUE &THEN\nx = «a + 1».\n&ENDIF\n"),
                "inside `&IF`",
            ),
            (vars!("x = «a + 1».\nDEFINE VARIABLE AS.\n"), "parse error"),
        ],
    );
    // The same expression in text of the file is allowed.
    project.allows(
        EXTRACT,
        &[(
            vars!("&IF TRUE &THEN\n&ENDIF\nx = «a + 1».\n"),
            vars!(
                "&IF TRUE &THEN\n&ENDIF\n",
                "DEFINE VARIABLE newVariable AS INT64 NO-UNDO.\n",
                "newVariable = a + 1.\n",
                "x = newVariable.\n"
            ),
        )],
    );
}

#[test]
fn a_selection_that_is_no_expression_gets_no_action_and_no_reason() {
    let mut project = Project::new();
    for marked in [
        vars!("x = «a + a» * 2.\n"),
        vars!("x «= a» + 1.\n"),
        vars!("x = « » a.\n"),
        // The end of the selection is not text of the file.
        vars!("x = «a + {one.i}».\n"),
        vars!("«x = a + 1.»\n"),
    ] {
        let answer = project.ask(marked, EXTRACT);
        assert_eq!(answer.edited, None, "{marked}");
        assert_eq!(answer.notes, "", "{marked}");
    }
}

#[test]
fn an_automatic_request_with_no_kind_gets_no_refactoring() {
    let mut project = Project::new();
    let text = vars!("b = a > 1.\n");
    let path = project.dir.path().join("light.p");
    project.session.open(&path, text);
    let line = text.matches('\n').count() - 1;
    let range = json!({
        "start": {"line": line, "character": 4}, "end": {"line": line, "character": 9}
    });
    let kinds = |actions: &[Value]| {
        actions
            .iter()
            .filter(|a| {
                a["kind"]
                    .as_str()
                    .is_some_and(|k| k.starts_with("refactor"))
            })
            .count()
    };
    let automatic = json!({"diagnostics": [], "triggerKind": 2});
    assert_eq!(
        kinds(&project.request(&path, range.clone(), automatic).0),
        0
    );
    let invoked = json!({"diagnostics": [], "triggerKind": 1});
    assert_eq!(kinds(&project.request(&path, range.clone(), invoked).0), 1);
    let parent = json!({"diagnostics": [], "triggerKind": 2, "only": ["refactor"]});
    assert_eq!(kinds(&project.request(&path, range, parent).0), 1);
}

/// A quick fix that waits for the class listing gives the providers the
/// session's inputs on an automatic request too.
#[test]
fn an_automatic_request_on_a_fix_that_waits_gets_no_refactoring() {
    let helper = "CLASS app.util.Helper:\nEND CLASS.\n";
    let mut project = Project::with("", &[("app/util/Helper.cls", helper)]);
    let text = vars!(
        "DEFINE VARIABLE v AS INTEGER NO-UNDO.\n",
        "DEFINE VARIABLE o AS Progress.Lang.Object NO-UNDO.\n",
        "v = 1.\n",
        "x = v.\n",
        "o = NEW Helper().\n"
    );
    let path = project.dir.path().join("waits.p");
    project.session.open(&path, text);
    let published = project
        .session
        .wait_for(|m| m["method"] == "textDocument/publishDiagnostics");
    assert_ne!(published["params"]["diagnostics"], json!([]));
    let line = text.matches('\n').count() - 2;
    let range = json!({
        "start": {"line": line, "character": 4}, "end": {"line": line + 1, "character": 16}
    });
    let mut kinds = |trigger: u8| {
        let context = json!({"diagnostics": [], "triggerKind": trigger});
        let (actions, _) = project.request(&path, range.clone(), context);
        actions
            .iter()
            .filter_map(|a| a["kind"].as_str().map(str::to_string))
            .collect::<Vec<_>>()
    };
    assert!(kinds(1).iter().any(|k| k == INLINE));
    let automatic = kinds(2);
    assert!(automatic.iter().any(|k| k == "quickfix"), "{automatic:?}");
    assert!(!automatic.iter().any(|k| k == INLINE), "{automatic:?}");
}

#[test]
fn an_include_file_gets_no_refactoring() {
    let mut project = Project::new();
    let text = vars!("x = «a + 1».\n");
    assert!(project.ask(text, EXTRACT).edited.is_some());
    project.extension = "i";
    let answer = project.ask(text, EXTRACT);
    assert_eq!(answer.edited, None);
    assert_eq!(answer.notes, "");
}

#[test]
fn an_include_that_cannot_be_read_refuses() {
    let mut project = Project::new();
    project.refuses(
        EXTRACT,
        &[(
            vars!("{missing.i}\nx = «a + 1».\n"),
            "an include of the file cannot be read",
        )],
    );
}

#[test]
fn a_statement_with_text_of_an_include_is_not_edited() {
    let mut project = Project::new();
    project.refuses(
        INLINE,
        &[(
            // A read before the last one.
            vars!("DEFINE VARIABLE v AS INTEGER NO-UNDO.\nv = 1.\nx = v + {one.i}.\nx = «v.\n"),
            "include or of the preprocessor",
        )],
    );
}

#[test]
fn a_compound_assignment_is_not_a_plain_value() {
    let mut project = Project::new();
    project.refuses(EXTRACT, &[(vars!("x += «a + 1».\n"), "plain `=`")]);
    project.refuses(
        INLINE,
        &[(
            vars!("DEFINE VARIABLE v AS INTEGER NO-UNDO.\nv += 1.\nx = «v.\n"),
            "plain `=`",
        )],
    );
}

#[test]
fn the_condition_of_can_find_is_not_moved() {
    let mut project = Project::new();
    project.refuses(
        EXTRACT,
        &[(
            vars!(
                "DEFINE TEMP-TABLE tt FIELD n AS INTEGER.\n",
                "IF CAN-FIND(FIRST tt WHERE tt.n = «a + 1») THEN.\n"
            ),
            "inside `CAN-FIND`",
        )],
    );
}

#[test]
fn what_the_assignment_writes_to_has_no_call_that_the_value_could_change() {
    let mut project = Project::new();
    project.refuses(
        EXTRACT,
        &[
            (
                calls!("n[f(1)] = «a + 1».\n"),
                "what the assignment writes to has a call",
            ),
            (
                calls!("n[a] = «f(1)».\n"),
                "can change what the assignment writes to",
            ),
        ],
    );
    project.allows(
        EXTRACT,
        &[(
            calls!("n[a] = «a + 1».\n"),
            calls!(
                "DEFINE VARIABLE newVariable AS INT64 NO-UNDO.\n",
                "newVariable = a + 1.\n",
                "n[a] = newVariable.\n"
            ),
        )],
    );
}

#[test]
fn a_field_of_the_schema_keeps_its_case_and_its_name() {
    let schema = "ADD TABLE \"item\"\n  AREA \"Data\"\n\n\
                  ADD FIELD \"num\" OF \"item\" AS integer\n  ORDER 5\n\n\
                  ADD FIELD \"code\" OF \"item\" AS character\n  FORMAT \"x(8)\"\n  \
                  CASE-SENSITIVE\n  ORDER 10\n\n\
                  ADD FIELD \"newVariable\" OF \"item\" AS integer\n  ORDER 20\n";
    let config = "[workspace.schema]\nfiles = [\"db.df\"]\n";
    let mut project = Project::with(config, &[("db.df", schema)]);
    project.refuses(
        EXTRACT,
        &[
            (
                vars!("FIND FIRST item.\nc = «item.code».\n"),
                "case-sensitive",
            ),
            // A `LIKE` variable has no type, so its case is never lost.
            (
                vars!("DEFINE VARIABLE s LIKE item.code NO-UNDO.\n", "c = «s».\n"),
                "does not know a type",
            ),
        ],
    );
    let read = vars!("FIND FIRST item.\nx = «item.num».\n");
    assert!(project.ask(read, EXTRACT).edited.is_some());
    // A field has the first name, so the variable gets the next one.
    project.allows(
        EXTRACT,
        &[(
            vars!("c = «c».\n"),
            vars!(
                "DEFINE VARIABLE newVariable2 AS CHARACTER NO-UNDO.\n",
                "newVariable2 = c.\n",
                "c = newVariable2.\n"
            ),
        )],
    );
}

#[test]
fn a_value_that_reads_a_longchar_is_not_copied() {
    let mut project = Project::new();
    project.refuses(
        EXTRACT,
        &[(
            vars!(
                "DEFINE VARIABLE l AS LONGCHAR NO-UNDO.\n",
                "FUNCTION g RETURNS CHARACTER (INPUT p AS LONGCHAR):\n",
                "    RETURN \"\".\n",
                "END FUNCTION.\n",
                "c = «g(l)».\n"
            ),
            "reads a `LONGCHAR`",
        )],
    );
}

/// `ACCUM` names an expression of an `ACCUMULATE` by its text.
#[test]
fn a_statement_that_reads_an_accumulated_value_is_left_alone() {
    let mut project = Project::new();
    project.refuses(
        EXTRACT,
        &[(
            vars!(
                "DEFINE TEMP-TABLE tt FIELD n AS INTEGER.\n",
                "FOR EACH tt:\n    ACCUMULATE d + 1.5 (TOTAL).\nEND.\n",
                "d = ACCUM TOTAL («d + 1.5»).\n"
            ),
            "accumulated",
        )],
    );
}

/// The edit is analysed: here the value makes a condition that is never true.
#[test]
fn an_edit_with_a_new_finding_is_not_offered() {
    let mut project = Project::with("[workspace.lint]\nenable = [\"strict.access\"]\n", &[]);
    macro_rules! condition {
        ($value:literal) => {
            vars!(
                "DEFINE VARIABLE v AS LOGICAL NO-UNDO.\n",
                "v = ",
                $value,
                ".\nIF «v THEN b = TRUE.\n"
            )
        };
    }
    project.refuses(INLINE, &[(condition!("FALSE"), "a new finding")]);
    assert!(project.ask(condition!("TRUE"), INLINE).edited.is_some());
}

#[test]
fn inline_puts_the_value_at_each_read_and_removes_the_variable() {
    let mut project = Project::new();
    project.allows(
        INLINE,
        &[
            (
                vars!("DEFINE VARIABLE v AS LOGICAL NO-UNDO.\nv = a > 1.\nb = «v».\n"),
                vars!("b = (a > 1).\n"),
            ),
            // The cursor on the declaration; two reads, one in a condition, and
            // a statement between that keeps the value.
            (
                vars!(
                    "DEFINE VARIABLE «v AS INTEGER NO-UNDO.\n",
                    "v = 5.\n",
                    "x = v.\n",
                    "IF v > 1 THEN b = TRUE.\n"
                ),
                vars!("x = 5.\n", "IF 5 > 1 THEN b = TRUE.\n"),
            ),
            (
                function!(
                    "DEFINE VARIABLE v AS INTEGER NO-UNDO.\n",
                    "v = f(1).\n",
                    "x = «v.\n"
                ),
                function!("x = f(1).\n"),
            ),
            (
                vars!(
                    "PROCEDURE p:\n",
                    "    DEFINE VARIABLE v AS CHARACTER NO-UNDO.\n",
                    "    v = c.\n",
                    "    c = «v.\n",
                    "END PROCEDURE.\n"
                ),
                vars!("PROCEDURE p:\n", "    c = c.\n", "END PROCEDURE.\n"),
            ),
            (
                vars!("DEF VAR v AS INT64 NO-UNDO.\nv = a + 1.\nx = -«v.\n"),
                vars!("x = -(a + 1).\n"),
            ),
        ],
    );
}

#[test]
fn inline_refuses_a_value_that_could_differ_at_a_read() {
    let mut project = Project::new();
    macro_rules! int {
        ($($rest:literal),+) => {
            vars!("DEFINE VARIABLE v AS INTEGER NO-UNDO.\n", $($rest),+)
        };
    }
    project.refuses(
        INLINE,
        &[
            (int!("v = 1.\nv = 2.\nx = «v.\n"), "more than once"),
            (int!("x = «v.\n"), "no assignment"),
            (int!("«v = 1.\n"), "nothing reads"),
            (int!("x = «v.\nv = 1.\n"), "not in a later statement"),
            (
                int!("v = 1.\nDO:\n    x = «v.\nEND.\n"),
                "not in a later statement",
            ),
            (
                int!("v = 1.\nFINALLY:\n    x = «v.\nEND.\n"),
                "not in a later statement",
            ),
            (
                int!("v = 1.\nPROCEDURE p:\n    x = «v.\nEND.\n"),
                "not in a later statement",
            ),
            (int!("v = a.\na = 2.\nx = «v.\n"), "between"),
            (int!("v = a.\nRUN other.p.\nx = «v.\n"), "between"),
            (int!("v = a.\nx = v.\na = 2.\nx = «v.\n"), "between"),
            (
                function!(
                    "DEFINE VARIABLE v AS INTEGER NO-UNDO.\n",
                    "v = a.\nx = f(1).\nx = «v.\n"
                ),
                "between",
            ),
            (
                function!(
                    "DEFINE VARIABLE v AS INTEGER NO-UNDO.\n",
                    "v = f(1).\nb = TRUE.\nx = «v.\n"
                ),
                "between",
            ),
            (
                function!(
                    "DEFINE VARIABLE v AS INTEGER NO-UNDO.\n",
                    "v = f(1).\nx = v.\nx = «v.\n"
                ),
                "read more than once",
            ),
            (
                function!(
                    "DEFINE VARIABLE v AS INTEGER NO-UNDO.\n",
                    "v = 1.\nf(«v).\n"
                ),
                "`OUTPUT` argument",
            ),
            (int!("v = 1.\nRUN other.p (OUTPUT «v).\n"), "not a value"),
            (int!("v = 1.\nUPDATE «v.\n"), "not a value"),
            (int!("v = 1.\nDO WHILE «v > 0:\nEND.\n"), "not a value"),
            (
                int!("v = 1.\nIF b THEN x = «v.\n"),
                "not in a later statement",
            ),
            (int!("v = a + 1.\nx = «v.\n"), "converts"),
            (
                vars!("DEFINE VARIABLE v AS INTEGER NO-UNDO.\nv = d.\nx = «v.\n"),
                "converts",
            ),
            (int!("v = 1 NO-ERROR.\nx = «v.\n"), "`NO-ERROR`"),
        ],
    );
}

#[test]
fn inline_refuses_a_variable_that_other_code_or_text_reaches() {
    let mut project = Project::new();
    project.refuses(
        INLINE,
        &[
            (
                vars!("DEFINE VARIABLE v AS INTEGER NO-UNDO. // count\nv = 1.\nx = «v.\n"),
                "a comment or other code",
            ),
            (
                vars!("DEFINE VARIABLE v AS INTEGER NO-UNDO.\nv = 1. /* one */\nx = «v.\n"),
                "a comment or other code",
            ),
            (
                vars!("DEFINE NEW SHARED VARIABLE v AS INTEGER NO-UNDO.\nv = 1.\nx = «v.\n"),
                "shared",
            ),
            (
                vars!("DEFINE SHARED VARIABLE v AS INTEGER NO-UNDO.\nv = 1.\nx = «v.\n"),
                "shared",
            ),
            (
                vars!("DEFINE VARIABLE v AS INTEGER NO-UNDO.\nv = 1. b = TRUE.\nx = «v.\n"),
                "a comment or other code",
            ),
            (
                vars!("DEFINE VARIABLE v AS INTEGER NO-UNDO.\nv = a /* a */ .\nx = «v.\n"),
                "a comment or other code",
            ),
            (
                vars!("DEFINE VARIABLE v LIKE a NO-UNDO.\nv = 1.\nx = «v.\n"),
                "`LIKE`",
            ),
            (
                vars!("DEFINE VARIABLE v AS DECIMAL DECIMALS 2 NO-UNDO.\nv = 1.5.\nd = «v.\n"),
                "`DECIMALS`",
            ),
            (
                vars!("DEFINE VARIABLE y AS INTEGER NO-UNDO.\ny = 1.\nx = «y.\n{uses.i}\n"),
                "where oxabl does not read it",
            ),
            (
                vars!("DEFINE VARIABLE v AS INTEGER NO-UNDO.\nv = 1.\nx = «v.\n&IF FALSE &THEN\nx = v.\n&ENDIF\n"),
                "where oxabl does not read it",
            ),
        ],
    );
    project.refuses(
        INLINE,
        &[(
            "CLASS c:\n    DEFINE VARIABLE v AS INTEGER NO-UNDO.\n    METHOD PUBLIC VOID m():\n        «v = 1.\n    END METHOD.\nEND CLASS.\n",
            "not a local variable",
        )],
    );
}

#[test]
fn an_argument_that_a_call_can_write_is_not_moved() {
    let mut project = Project::new();
    project.refuses(
        EXTRACT,
        &[
            (calls!("f(OUTPUT «n[1]»).\n"), "`OUTPUT` argument"),
            (calls!("x = f(OUTPUT «n[1]»).\n"), "`OUTPUT` argument"),
            (calls!("o:m(«a»).\n"), "`OUTPUT` argument"),
            (calls!("o:m(OUTPUT «n[1]»).\n"), "`OUTPUT` argument"),
        ],
    );
    project.refuses(
        INLINE,
        &[(
            calls!("DEFINE VARIABLE v AS INTEGER NO-UNDO.\nv = 1.\no:m(OUTPUT «v).\n"),
            "`OUTPUT` argument",
        )],
    );
    // The index of an element is only read.
    project.allows(
        EXTRACT,
        &[(
            calls!("o:m(n[«a + 1»]).\n"),
            calls!(
                "DEFINE VARIABLE newVariable AS INT64 NO-UNDO.\n",
                "newVariable = a + 1.\n",
                "o:m(n[newVariable]).\n"
            ),
        )],
    );
}

#[test]
fn integer_arithmetic_is_not_moved_into_the_argument_of_a_method() {
    let mut project = Project::new();
    project.refuses(
        EXTRACT,
        &[
            (calls!("o:m((«a + 1») * 2).\n"), "integer arithmetic"),
            (
                calls!("x = NEW Progress.Lang.Object(1 + («a + 1»)):m().\n"),
                "integer arithmetic",
            ),
        ],
    );
    project.refuses(
        INLINE,
        &[(
            calls!("DEFINE VARIABLE v AS INT64 NO-UNDO.\nv = a + 1.\no:m(«v + 1).\n"),
            "integer arithmetic",
        )],
    );
}

#[test]
fn a_type_that_oxabl_knows_only_in_part_is_refused() {
    let mut project = Project::new();
    project.refuses(
        EXTRACT,
        &[
            (
                vars!("x = «IF b THEN LENGTH(c) ELSE 1».\n"),
                "does not know a type",
            ),
            (
                vars!("x = «IF b THEN 1 ELSE LENGTH(c)».\n"),
                "does not know a type",
            ),
            (
                vars!("c = SUBSTRING(«c + c», 1, 5).\n"),
                "longer than a `CHARACTER`",
            ),
            (
                vars!("DEFINE SHARED VARIABLE s AS CHARACTER NO-UNDO.\nb = «s» = \"x\".\n"),
                "`SHARED`",
            ),
        ],
    );
    project.allows(
        EXTRACT,
        &[(
            vars!("c = c + («c + \"x\"»).\n"),
            vars!(
                "DEFINE VARIABLE newVariable AS CHARACTER NO-UNDO.\n",
                "newVariable = c + \"x\".\n",
                "c = c + newVariable.\n"
            ),
        )],
    );
}

#[test]
fn inline_refuses_what_another_preprocessor_branch_or_name_changes() {
    let mut project = Project::new();
    macro_rules! int {
        ($($rest:literal),+) => {
            vars!("DEFINE VARIABLE v AS INTEGER NO-UNDO.\n", $($rest),+)
        };
    }
    project.refuses(
        INLINE,
        &[
            (int!("v = 1.\n&IF TRUE &THEN\nx = «v.\n&ENDIF\n"), "`&IF`"),
            (
                int!("v = a.\n&IF FALSE &THEN\na = 2.\n&ENDIF\nx = «v.\n"),
                "`&IF`",
            ),
            (
                int!(
                    "DEFINE TEMP-TABLE tt NO-UNDO FIELD n AS INTEGER.\n",
                    "FIND FIRST tt.\n",
                    "v = n.\n",
                    "DEFINE VARIABLE n AS INTEGER NO-UNDO.\n",
                    "x = «v.\n"
                ),
                "between",
            ),
        ],
    );
}

/// An error always leaves the block, so no directive is needed.
#[test]
fn a_value_that_can_raise_moves_to_the_line_before_its_statement() {
    let mut project = Project::new();
    macro_rules! reads {
        ($($rest:literal),+) => {
            vars!("DEFINE VARIABLE n AS INTEGER EXTENT 3 NO-UNDO.\n", $($rest),+)
        };
    }
    project.allows(
        EXTRACT,
        &[
            (
                reads!("x = «n[a]».\n"),
                reads!(
                    "DEFINE VARIABLE newVariable AS INTEGER NO-UNDO.\n",
                    "newVariable = n[a].\n",
                    "x = newVariable.\n"
                ),
            ),
            (
                vars!("x = «a MODULO x».\n"),
                vars!(
                    "DEFINE VARIABLE newVariable AS INT64 NO-UNDO.\n",
                    "newVariable = a MODULO x.\n",
                    "x = newVariable.\n"
                ),
            ),
            // `DECIMAL` rounds to 10 places at each operation.
            (
                vars!("d = «d * d».\n"),
                vars!(
                    "DEFINE VARIABLE newVariable AS DECIMAL NO-UNDO.\n",
                    "newVariable = d * d.\n",
                    "d = newVariable.\n"
                ),
            ),
            (
                vars!("d = «a / 3» * 3.\n"),
                vars!(
                    "DEFINE VARIABLE newVariable AS DECIMAL NO-UNDO.\n",
                    "newVariable = a / 3.\n",
                    "d = newVariable * 3.\n"
                ),
            ),
            (
                vars!("b = d = «1.00000000001».\n"),
                vars!(
                    "DEFINE VARIABLE newVariable AS DECIMAL NO-UNDO.\n",
                    "newVariable = 1.00000000001.\n",
                    "b = d = newVariable.\n"
                ),
            ),
        ],
    );
    project.allows(
        INLINE,
        &[
            (
                reads!("DEFINE VARIABLE v AS INTEGER NO-UNDO.\nv = n[a].\nx = «v.\n"),
                reads!("x = n[a].\n"),
            ),
            (
                vars!("DEFINE VARIABLE v AS DECIMAL NO-UNDO.\nv = d / 3.\nd = «v.\n"),
                vars!("d = (d / 3).\n"),
            ),
        ],
    );
}

/// An error of the value must come before each later assignment, so a value
/// that can raise has one read with only declarations before it. `+`, `-` and
/// `*` of two `INTEGER` names or literals cannot overflow an `INT64`.
#[test]
fn inline_keeps_the_place_of_an_error_that_arithmetic_can_raise() {
    let mut project = Project::new();
    macro_rules! value {
        ($type:literal, $value:literal, $($rest:literal),+) => {
            vars!(
                "DEFINE VARIABLE n AS INTEGER EXTENT 3 NO-UNDO.\n",
                "DEFINE VARIABLE v AS ", $type, " NO-UNDO.\n",
                "v = ", $value, ".\n",
                $($rest),+
            )
        };
    }
    macro_rules! over {
        ($type:literal, $value:literal) => {
            (value!($type, $value, "b = TRUE.\nx = «v.\n"), "between")
        };
    }
    project.refuses(
        INLINE,
        &[
            over!("INTEGER", "n[1]"),
            over!("INT64", "a + a + a"),
            over!("INT64", "a + x"),
            over!("INT64", "a * 3000000000"),
            over!("INT64", "a MODULO 2"),
            over!("DECIMAL", "a / 2"),
            over!("DECIMAL", "d + 1.5"),
            (
                value!("CHARACTER", "c + \"x\"", "b = TRUE.\nc = «v.\n"),
                "between",
            ),
            over!("INT64", "-a"),
            (
                value!("LOGICAL", "a / 2 > 1", "b = TRUE.\nb = «v.\n"),
                "between",
            ),
            (
                value!("INT64", "a MODULO 2", "x = v.\nx = «v.\n"),
                "read more than once",
            ),
        ],
    );
    macro_rules! kept {
        ($value:literal, $inlined:literal) => {
            (
                value!("INT64", $value, "b = TRUE.\nx = «v.\nx = v.\n"),
                vars!(
                    "DEFINE VARIABLE n AS INTEGER EXTENT 3 NO-UNDO.\n",
                    "b = TRUE.\nx = ",
                    $inlined,
                    ".\nx = ",
                    $inlined,
                    ".\n"
                ),
            )
        };
    }
    project.allows(
        INLINE,
        &[
            kept!("a + 1", "(a + 1)"),
            kept!("a - a", "(a - a)"),
            kept!("2147483647 * a", "(2147483647 * a)"),
        ],
    );
}

/// What the fixtures of an error in an argument share.
macro_rules! element {
    ($($rest:literal),+) => {
        calls!("DEFINE VARIABLE v AS INTEGER NO-UNDO.\n", $($rest),+)
    };
}

/// `element!` with `value` moved out of `before` and `after`, the two sides of
/// the statement.
macro_rules! extracted {
    ($before:literal, $value:literal, $after:literal) => {
        (
            element!($before, "«", $value, "»", $after),
            element!(
                "DEFINE VARIABLE newVariable AS INTEGER NO-UNDO.\n",
                "newVariable = ",
                $value,
                ".\n",
                $before,
                "newVariable",
                $after
            ),
        )
    };
}

/// An error in the argument of a `FUNCTION` does not leave the block, so a
/// value that can raise does not move out of one, at any depth.
#[test]
fn extract_keeps_an_error_in_the_argument_of_a_function() {
    let mut project = Project::new();
    macro_rules! swallowed {
        ($($statement:literal),+) => {
            (element!($($statement),+), "does not leave the block")
        };
    }
    project.refuses(
        EXTRACT,
        &[
            swallowed!("f(«n[a]» + 1).\n"),
            swallowed!("x = f(«n[a]» + 1).\n"),
            swallowed!("x = f(«n[a]» + 1) + 1.\n"),
            swallowed!("x = f(f(«n[a]» + 1)).\n"),
            swallowed!("x = f(«f(n[a] + 1)»).\n"),
            swallowed!("IF f(«n[a]» + 1) = 1 THEN b = TRUE.\n"),
            swallowed!("CASE f(«n[a]» + 1):\n    WHEN 1 THEN b = TRUE.\nEND CASE.\n"),
            swallowed!("x = n[f(«n[a]» + 1)].\n"),
            swallowed!("RETURN STRING(f(«n[a]» + 1)).\n"),
            // A method or a built-in function inside the argument.
            swallowed!("x = f(o:m(«n[a]» + 1)).\n"),
            swallowed!("x = f(LENGTH(STRING(«n[a]» + 1))).\n"),
            swallowed!("x = f(«a MODULO x»).\n"),
        ],
    );
    // A value that cannot raise moves.
    project.allows(
        EXTRACT,
        &[(
            element!("x = f(«a + 1»).\n"),
            element!(
                "DEFINE VARIABLE newVariable AS INT64 NO-UNDO.\n",
                "newVariable = a + 1.\n",
                "x = f(newVariable).\n"
            ),
        )],
    );
}

/// What was measured to leave the block: a built-in function, a method, `NEW`
/// and `RUN`.
#[test]
fn extract_moves_a_value_out_of_an_argument_whose_error_leaves_the_block() {
    let mut project = Project::new();
    project.allows(
        EXTRACT,
        &[
            extracted!("o:m(", "n[a]", " + 1).\n"),
            extracted!("x = o:m(", "n[a]", " + 1).\n"),
            extracted!("o = NEW Progress.Lang.AppError(\"x\", ", "n[a]", " + 1).\n"),
            extracted!("RUN p (INPUT ", "n[a]", " + 1).\n"),
            extracted!("o:find-first(\"k\" + STRING(", "n[a]", " + 1)).\n"),
            extracted!("x = LENGTH(STRING(", "n[a]", " + 1)).\n"),
            extracted!("o:P = ", "n[a]", ".\n"),
        ],
    );
    project.extension = "cls";
    project.allows(
        EXTRACT,
        &[(
            "CLASS c:\n    METHOD PUBLIC INTEGER m(INPUT p AS INTEGER):\n        DEFINE VARIABLE n AS INTEGER EXTENT 3 NO-UNDO.\n        m(«n[p]» + 1).\n        RETURN p.\n    END METHOD.\nEND CLASS.\n",
            "CLASS c:\n    METHOD PUBLIC INTEGER m(INPUT p AS INTEGER):\n        DEFINE VARIABLE n AS INTEGER EXTENT 3 NO-UNDO.\n        DEFINE VARIABLE newVariable AS INTEGER NO-UNDO.\n        newVariable = n[p].\n        m(newVariable + 1).\n        RETURN p.\n    END METHOD.\nEND CLASS.\n",
        )],
    );
}

/// A call that is not of a function that oxabl knows is not measured.
#[test]
fn extract_keeps_a_value_in_the_argument_of_a_call_that_is_not_measured() {
    let mut project = Project::new();
    macro_rules! unknown {
        ($($statement:literal),+) => {
            (element!($($statement),+), "does not leave the block")
        };
    }
    project.refuses(
        EXTRACT,
        &[
            unknown!("x = DYNAMIC-FUNCTION(\"f\", «n[a]» + 1).\n"),
            unknown!("x = DYNAMIC-FUNCTION(\"f\" IN o, «n[a]» + 1).\n"),
            unknown!("x = SUPER(«n[a]» + 1).\n"),
            unknown!("x = nowhere(«n[a]» + 1).\n"),
            unknown!(
                "FUNCTION g RETURNS INTEGER (INPUT p AS INTEGER) FORWARD.\n",
                "x = g(«n[a]» + 1).\n",
                "FUNCTION g RETURNS INTEGER (INPUT p AS INTEGER):\n    RETURN p.\nEND FUNCTION.\n"
            ),
            unknown!(
                "DEFINE VARIABLE h AS HANDLE NO-UNDO.\n",
                "FUNCTION g RETURNS INTEGER (INPUT p AS INTEGER) IN h.\n",
                "x = g(«n[a]» + 1).\n"
            ),
        ],
    );
}

/// A call of a function with an argument that can raise goes on after the
/// error, which is measured only in the value of `=`, `IF` and `CASE`.
#[test]
fn a_call_that_goes_on_after_an_error_moves_only_where_it_was_measured() {
    let mut project = Project::new();
    project.allows(
        EXTRACT,
        &[
            extracted!("x = ", "f(n[a] + 1)", ".\n"),
            extracted!("x = ", "f(n[a] + 1)", " + 1.\n"),
            extracted!("IF ", "f(n[a] + 1)", " = 1 THEN b = TRUE.\n"),
            extracted!(
                "CASE ",
                "f(n[a] + 1)",
                ":\n    WHEN 1 THEN b = TRUE.\nEND CASE.\n"
            ),
            // An error that leaves the block, or none, needs no such place.
            (
                element!("RUN p (INPUT «f(a + 1)»).\n"),
                element!(
                    "DEFINE VARIABLE newVariable AS INTEGER NO-UNDO.\n",
                    "newVariable = f(a + 1).\n",
                    "RUN p (INPUT newVariable).\n"
                ),
            ),
        ],
    );
    macro_rules! unmeasured {
        ($($statement:literal),+) => {
            (element!($($statement),+), "moves only from or to")
        };
    }
    project.refuses(
        EXTRACT,
        &[
            unmeasured!("RUN p (INPUT «f(n[a] + 1)»).\n"),
            unmeasured!("o:m(«f(n[a] + 1)»).\n"),
            unmeasured!("x = LENGTH(STRING(«f(n[a] + 1)»)).\n"),
            unmeasured!("x = n[«f(n[a] + 1)»].\n"),
            unmeasured!("x = o:m(«f(n[a] + 1)»).\n"),
            unmeasured!("o = NEW Progress.Lang.AppError(\"x\", «f(n[a] + 1)»).\n"),
            unmeasured!("RUN p (INPUT «f(n[a] + 1) + 1»).\n"),
            unmeasured!("RETURN STRING(«f(n[a] + 1)»).\n"),
            unmeasured!("ASSIGN x = «f(n[a] + 1)».\n"),
        ],
    );
    project.allows(
        INLINE,
        &[(
            element!("v = f(n[a] + 1).\nx = «v.\n"),
            calls!("x = f(n[a] + 1).\n"),
        )],
    );
    project.refuses(
        INLINE,
        &[
            unmeasured!("v = f(n[a] + 1).\no:m(«v + 1).\n"),
            unmeasured!("v = f(n[a] + 1).\nRUN p (INPUT «v).\n"),
        ],
    );
    // The error of an argument of a method leaves the block.
    project.extension = "cls";
    project.allows(
        EXTRACT,
        &[(
            "CLASS c:\n    METHOD PUBLIC INTEGER m(INPUT p AS INTEGER):\n        DEFINE VARIABLE n AS INTEGER EXTENT 3 NO-UNDO.\n        RUN q (INPUT «m(n[p] + 1)»).\n        RETURN p.\n    END METHOD.\nEND CLASS.\n",
            "CLASS c:\n    METHOD PUBLIC INTEGER m(INPUT p AS INTEGER):\n        DEFINE VARIABLE n AS INTEGER EXTENT 3 NO-UNDO.\n        DEFINE VARIABLE newVariable AS INTEGER NO-UNDO.\n        newVariable = m(n[p] + 1).\n        RUN q (INPUT newVariable).\n        RETURN p.\n    END METHOD.\nEND CLASS.\n",
        )],
    );
}

#[test]
fn inline_keeps_a_value_that_can_raise_out_of_the_argument_of_a_function() {
    let mut project = Project::new();
    macro_rules! swallowed {
        ($statement:literal) => {
            (
                element!("v = n[a].\n", $statement),
                "does not leave the block",
            )
        };
    }
    project.refuses(
        INLINE,
        &[
            swallowed!("f(«v + 1).\n"),
            swallowed!("x = f(«v + 1).\n"),
            swallowed!("x = f(f(«v + 1)).\n"),
            swallowed!("IF f(«v + 1) = 1 THEN b = TRUE.\n"),
            swallowed!("CASE f(«v + 1):\n    WHEN 1 THEN b = TRUE.\nEND CASE.\n"),
            swallowed!("x = n[f(«v + 1)].\n"),
            swallowed!("RETURN STRING(f(«v + 1)).\n"),
            swallowed!("x = DYNAMIC-FUNCTION(\"f\", «v + 1).\n"),
        ],
    );
    macro_rules! kept {
        ($before:literal, $after:literal) => {
            (
                element!("v = n[a].\n", $before, "«v", $after),
                calls!($before, "n[a]", $after),
            )
        };
    }
    project.allows(
        INLINE,
        &[
            kept!("o:m(", " + 1).\n"),
            kept!("RUN p (INPUT ", " + 1).\n"),
            kept!("x = LENGTH(STRING(", " + 1)).\n"),
            // A value that cannot raise moves into a function.
            (
                element!("v = 1.\nx = f(«v + 1).\n"),
                calls!("x = f(1 + 1).\n"),
            ),
        ],
    );
}
