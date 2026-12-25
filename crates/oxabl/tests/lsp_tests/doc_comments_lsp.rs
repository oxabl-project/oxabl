//! Doc comments in `textDocument/hover` through the real `oxabl lsp`: which
//! comment each kind of declaration shows, and how it is written.

use crate::session;

use std::path::PathBuf;

use serde_json::{Value, json};
use session::{Session, file_uri};

const CONFIG: &str = "[workspace]\nname = \"docs\"\n\
    [workspace.sources]\ninclude_paths = [\".\"]\n";

const MAIN: &str = r#"/* The header of the main program. */

/** Counts the things. */
DEFINE VARIABLE iCount AS INTEGER NO-UNDO.

DEFINE VARIABLE cName AS CHARACTER NO-UNDO. // The name shown.

/* Stands apart. */

DEFINE VARIABLE iFar AS INTEGER NO-UNDO.

/* Before the directive. */
&IF DEFINED(absent) = 0 &THEN
DEFINE VARIABLE iChosen AS INTEGER NO-UNDO.
&ENDIF

/** A line of the order. */
DEFINE TEMP-TABLE ttLine NO-UNDO
    FIELD LineNo AS INTEGER /* The number of the line. */
    FIELD Total AS DECIMAL.

/**
 * Adds two numbers.
 * @param piA The first number.
 * @param piB The second number.
 * @return The sum of both.
 * @throws Progress.Lang.AppError When it cannot.
 * @see Subtract
 * @deprecated 2.0 Use AddAll instead.
 */
FUNCTION AddTwo RETURNS INTEGER (INPUT piA AS INTEGER, INPUT piB AS INTEGER):
    RETURN piA + piB.
END FUNCTION.

PROCEDURE Tidy:
    /* Tidies the desk. */
    DEFINE INPUT PARAMETER pcDesk AS CHARACTER NO-UNDO. // Which desk.
    MESSAGE pcDesk.
END PROCEDURE.

RUN Tidy(cName).
RUN util/helper.p.
iCount = AddTwo(iFar, iChosen).
FOR EACH ttLine:
    ttLine.LineNo = 1.
END.
{shared.i}
iShared = 1.
"#;

const HELPER: &str = "/* Helps with the chores. */\n\nMESSAGE \"helper\".\n";

const SHARED: &str =
    "/** Declared in an include. */\nDEFINE VARIABLE iShared AS INTEGER NO-UNDO.\n";

const SHAPE: &str = r#"/** A shape of the drawing. */
CLASS app.Shape:
    /** How many sides it has. */
    DEFINE PUBLIC PROPERTY Sides AS INTEGER NO-UNDO GET. SET.

    /** Builds a shape. */
    CONSTRUCTOR PUBLIC Shape():
    END CONSTRUCTOR.

    /** Gives the area.
        @param pdScale The scale to use. */
    METHOD PUBLIC DECIMAL Area(INPUT pdScale AS DECIMAL):
        RETURN pdScale.
    END METHOD.
END CLASS.
"#;

const COLOR: &str = "/** The colors of a shape. */\nENUM app.Color:\n    \
    DEFINE ENUM Red // The first color.\n        Green.\nEND ENUM.\n";

const USES: &str = r#"DEFINE VARIABLE oShape AS app.Shape NO-UNDO.
DEFINE VARIABLE oColor AS app.Color NO-UNDO.
oShape = NEW app.Shape().
oShape:Area(2).
MESSAGE oShape:Sides.
oColor = app.Color:Red.
"#;

struct Workspace {
    _dir: tempfile::TempDir,
    root: PathBuf,
    session: Session,
}

impl Workspace {
    fn new(files: &[(&str, &str)]) -> Workspace {
        Workspace::with(files, json!({}))
    }

    fn with(files: &[(&str, &str)], capabilities: Value) -> Workspace {
        let dir = tempfile::tempdir().unwrap();
        let root = dir.path().to_path_buf();
        for (name, text) in [("oxabl.toml", CONFIG)].iter().chain(files) {
            let path = root.join(name);
            std::fs::create_dir_all(path.parent().unwrap()).unwrap();
            std::fs::write(path, text).unwrap();
        }
        let session = Session::start_with(&root, capabilities);
        Workspace {
            _dir: dir,
            root,
            session,
        }
    }

    fn open(&mut self, name: &str, text: &str) {
        self.session.open(&self.root.join(name), text);
    }

    /// The hover one character into occurrence `nth` of `needle` in the open
    /// text of `name`.
    #[track_caller]
    fn hover(&mut self, name: &str, text: &str, needle: &str, nth: usize) -> String {
        let at = text
            .match_indices(needle)
            .nth(nth)
            .unwrap_or_else(|| panic!("no occurrence {nth} of `{needle}`"))
            .0
            + 1;
        let start = text[..at].rfind('\n').map_or(0, |n| n + 1);
        let position = json!({
            "line": text[..at].matches('\n').count(),
            "character": text[start..at].encode_utf16().count(),
        });
        let answer = self.session.request(
            "textDocument/hover",
            json!({
                "textDocument": {"uri": file_uri(&self.root.join(name))},
                "position": position,
            }),
        );
        answer["result"]["contents"]["value"]
            .as_str()
            .unwrap_or_else(|| panic!("no hover on `{needle}`: {answer}"))
            .to_string()
    }
}

/// Each hover on `needle` holds each of `said`.
#[track_caller]
fn assert_says(hover: &str, needle: &str, said: &[&str]) {
    for text in said {
        assert!(
            hover.contains(text),
            "hover on `{needle}` does not say `{text}`:\n{hover}"
        );
    }
}

fn program() -> Workspace {
    let mut ws = Workspace::new(&[
        ("main.p", MAIN),
        ("util/helper.p", HELPER),
        ("shared.i", SHARED),
    ]);
    ws.open("main.p", MAIN);
    ws
}

#[test]
fn a_declaration_and_each_use_show_the_comment_above() {
    let mut ws = program();
    for nth in [0, 1] {
        let hover = ws.hover("main.p", MAIN, "iCount", nth);
        assert_says(&hover, "iCount", &["---\n\nCounts the things."]);
    }
}

#[test]
fn the_comment_at_the_end_of_the_line_counts() {
    let mut ws = program();
    let hover = ws.hover("main.p", MAIN, "LineNo = 1", 0);
    assert_says(&hover, "LineNo", &["The number of the line."]);
    let hover = ws.hover("main.p", MAIN, "pcDesk.", 0);
    assert_says(&hover, "pcDesk", &["Which desk."]);
}

#[test]
fn a_comment_apart_is_of_no_declaration() {
    let mut ws = program();
    for (needle, comment) in [
        ("iFar,", "Stands apart"),
        ("iChosen)", "Before the directive"),
        // Only a field, a parameter, a property and an enum value take the
        // comment at the end of their line.
        ("cName)", "The name shown"),
    ] {
        let hover = ws.hover("main.p", MAIN, needle, 0);
        assert!(
            !hover.contains(comment),
            "hover on `{needle}` took a comment that is apart:\n{hover}"
        );
    }
}

#[test]
fn a_temp_table_shows_its_comment() {
    let mut ws = program();
    let hover = ws.hover("main.p", MAIN, "ttLine:", 0);
    assert_says(&hover, "ttLine", &["A line of the order."]);
}

#[test]
fn a_function_shows_each_part_of_its_doc_in_order() {
    let mut ws = program();
    let hover = ws.hover("main.p", MAIN, "AddTwo(iFar", 0);
    assert_says(
        &hover,
        "AddTwo",
        &["**Deprecated**. 2.0 Use AddAll instead.\n\n\
           Adds two numbers.\n\n\
           **Parameters**\n\n- `piA`: The first number.\n- `piB`: The second number.\n\n\
           **Returns** The sum of both.\n\n\
           **Throws**\n\n- `Progress.Lang.AppError`: When it cannot.\n\n\
           **See also**\n\n- Subtract"],
    );
    let hover = ws.hover("main.p", MAIN, "piA +", 0);
    assert_says(&hover, "piA", &["The first number."]);
}

#[test]
fn a_procedure_shows_the_comment_first_in_its_body() {
    let mut ws = program();
    let hover = ws.hover("main.p", MAIN, "Tidy(cName)", 0);
    assert_says(&hover, "Tidy", &["Tidies the desk."]);
}

#[test]
fn a_run_of_a_program_shows_the_header_of_the_program() {
    let mut ws = program();
    let hover = ws.hover("main.p", MAIN, "util/helper.p", 0);
    assert_says(&hover, "util/helper.p", &["Helps with the chores."]);
}

#[test]
fn a_declaration_of_an_include_shows_the_comment_of_the_include() {
    let mut ws = program();
    let hover = ws.hover("main.p", MAIN, "iShared = 1", 0);
    assert_says(&hover, "iShared", &["Declared in an include."]);
}

#[test]
fn a_class_its_members_and_an_enum_show_their_comments() {
    let mut ws = Workspace::new(&[
        ("uses.p", USES),
        ("app/Shape.cls", SHAPE),
        ("app/Color.cls", COLOR),
    ]);
    ws.open("uses.p", USES);
    for (needle, said) in [
        ("Shape NO-UNDO", "A shape of the drawing."),
        ("Area(2)", "Gives the area."),
        ("Sides.", "How many sides it has."),
        ("Color NO-UNDO", "The colors of a shape."),
    ] {
        let hover = ws.hover("uses.p", USES, needle, 0);
        assert_says(&hover, needle, &[said]);
    }
    ws.open("app/Shape.cls", SHAPE);
    for (needle, nth, said) in [
        ("app.Shape", 0, "A shape of the drawing."),
        ("Sides", 0, "How many sides it has."),
        ("Shape()", 0, "Builds a shape."),
        ("Area(", 0, "Gives the area."),
        ("pdScale.", 0, "The scale to use."),
    ] {
        let hover = ws.hover("app/Shape.cls", SHAPE, needle, nth);
        assert_says(&hover, needle, &[said]);
    }
    ws.open("app/Color.cls", COLOR);
    for (needle, said) in [
        ("app.Color", "The colors of a shape."),
        ("Red", "The first color."),
    ] {
        let hover = ws.hover("app/Color.cls", COLOR, needle, 0);
        assert_says(&hover, needle, &[said]);
    }
}
