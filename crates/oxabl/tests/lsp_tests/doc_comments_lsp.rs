//! Doc comments in `textDocument/hover` through the real `oxabl lsp`: which
//! comment each kind of declaration shows, and how it is written.

use crate::common::wait::until;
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
        DEFINE VARIABLE hAny AS HANDLE NO-UNDO.
        hAny:NotKnown(1).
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
        let answer = self.hover_answer(name, text, needle, nth);
        answer["result"]["contents"]["value"]
            .as_str()
            .unwrap_or_else(|| panic!("no hover on `{needle}`: {answer}"))
            .to_string()
    }

    fn hover_answer(&mut self, name: &str, text: &str, needle: &str, nth: usize) -> Value {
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
        self.session.request(
            "textDocument/hover",
            json!({
                "textDocument": {"uri": file_uri(&self.root.join(name))},
                "position": position,
            }),
        )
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
    let call = ws.hover_answer("app/Shape.cls", SHAPE, "NotKnown(", 0);
    assert!(
        !call.to_string().contains("CONSTRUCTOR"),
        "a call in the body is not the constructor: {call}"
    );
    ws.open("app/Color.cls", COLOR);
    for (needle, said) in [
        ("app.Color", "The colors of a shape."),
        ("Red", "The first color."),
    ] {
        let hover = ws.hover("app/Color.cls", COLOR, needle, 0);
        assert_says(&hover, needle, &[said]);
    }
}

#[test]
fn an_unsaved_buffer_counts() {
    let mut ws = Workspace::new(&[("uses.p", USES), ("app/Shape.cls", SHAPE)]);
    let edited = USES.replace(
        "DEFINE VARIABLE oColor",
        "/* The unsaved word. */\nDEFINE VARIABLE oColor",
    );
    let shape = SHAPE.replace("Gives the area.", "Gives the unsaved area.");
    ws.open("uses.p", &edited);
    ws.open("app/Shape.cls", &shape);
    for (needle, said) in [
        ("oColor AS", "The unsaved word."),
        ("Area(2)", "Gives the unsaved area."),
    ] {
        let hover = ws.hover("uses.p", &edited, needle, 0);
        assert_says(&hover, needle, &[said]);
    }
}

#[test]
fn a_comment_of_a_file_with_crlf_has_no_carriage_return() {
    let main = MAIN.replace('\n', "\r\n");
    let shared = SHARED.replace('\n', "\r\n");
    let mut ws = Workspace::new(&[("main.p", &main), ("shared.i", &shared)]);
    ws.open("main.p", &main);
    for (needle, said) in [
        ("AddTwo(iFar", "Adds two numbers."),
        ("pcDesk.", "Which desk."),
        ("iShared = 1", "Declared in an include."),
    ] {
        let hover = ws.hover("main.p", &main, needle, 0);
        assert_says(&hover, needle, &[said]);
        assert!(!hover.contains('\r'), "{needle}: {hover:?}");
    }
}

#[test]
fn a_comment_of_a_windows_1252_file_is_decoded() {
    let config = format!("{CONFIG}encoding = \"windows-1252\"\n");
    let main = "{shared.i}\niShared = 1.\n";
    let mut ws = Workspace::new(&[("oxabl.toml", &config), ("main.p", main)]);
    std::fs::write(
        ws.root.join("shared.i"),
        b"/** Caf\xe9 au lait. */\nDEFINE VARIABLE iShared AS INTEGER NO-UNDO.\n",
    )
    .unwrap();
    ws.open("main.p", main);
    let hover = ws.hover("main.p", main, "iShared = 1", 0);
    assert_says(&hover, "iShared", &["Caf\u{e9} au lait."]);
}

fn documented(comment: &str) -> String {
    format!("{comment}\nDEFINE VARIABLE iOne AS INTEGER NO-UNDO.\niOne = 1.\n")
}

fn hover_of_documented(comment: &str) -> String {
    let main = documented(comment);
    let mut ws = Workspace::new(&[("main.p", &main)]);
    ws.open("main.p", &main);
    ws.hover("main.p", &main, "iOne = 1", 0)
}

#[test]
fn a_long_comment_is_cut_and_says_so() {
    let long = "word ".repeat(3000);
    let hover = hover_of_documented(&format!("/** {long}END */"));
    assert_says(&hover, "iOne", &["word word", "The comment is cut here."]);
    assert!(!hover.contains("END"), "the end is shown");
    assert!(hover.len() < 7000, "{}", hover.len());

    let huge = "word ".repeat(14_000);
    let hover = hover_of_documented(&format!("/** {huge} */"));
    assert_says(&hover, "iOne", &["The comment is too long to show."]);
    assert!(hover.len() < 500, "{}", hover.len());
}

/// Whether `text` holds `mark` with no backslash that makes it a plain
/// character.
fn has_bare(text: &str, mark: char) -> bool {
    text.match_indices(mark).any(|(at, _)| {
        let before = &text.as_bytes()[..at];
        before.iter().rev().take_while(|&&b| b == b'\\').count() % 2 == 0
    })
}

#[test]
fn the_markup_of_a_comment_makes_no_html_and_no_link() {
    let hover = hover_of_documented(
        "/**\n\
         <script>alert(1)</script>\n\
         \n\
         Run <a href=\"command:one\">this</a> or [that](command:two).\n\
         <command:three> ![image](file:///etc/passwd) [four][ref]\n\
         See https://example.invalid/five and www.example.invalid.\n\
         \n\
         [ref]: command:six\n\
         */",
    );
    let doc = hover.split_once("---\n\n").expect("a doc").1;
    assert_says(doc, "iOne", &["script", "that", "four"]);
    for mark in ['<', '>', '['] {
        assert!(!has_bare(doc, mark), "a bare `{mark}`:\n{doc}");
    }
    for gone in [
        "](",
        "command:two",
        "command:six",
        "/etc/passwd",
        "https://",
        "www.",
    ] {
        assert!(!doc.contains(gone), "the doc holds `{gone}`:\n{doc}");
    }
}

#[test]
fn the_annotation_marks_a_method_as_deprecated() {
    let class = "CLASS app.Old:\n    /** Does it. */\n    @Deprecated(since=\"3.0\").\n    \
                 METHOD PUBLIC VOID Go():\n    END METHOD.\nEND CLASS.\n";
    let main = "DEFINE VARIABLE oOld AS app.Old NO-UNDO.\noOld = NEW app.Old().\noOld:Go().\n";
    let mut ws = Workspace::new(&[("main.p", main), ("app/Old.cls", class)]);
    ws.open("main.p", main);
    let hover = ws.hover("main.p", main, "Go()", 0);
    assert_says(&hover, "Go", &["**Deprecated** since 3.0.", "Does it."]);
}

#[test]
fn a_run_in_a_handle_shows_the_doc_of_the_procedure() {
    let lib = "PROCEDURE Greet:\n    /* Greets the person. */\nEND PROCEDURE.\n";
    let main = "DEFINE VARIABLE hLib AS HANDLE NO-UNDO.\n\
                RUN util/lib.p PERSISTENT SET hLib.\nRUN Greet IN hLib.\n";
    let mut ws = Workspace::new(&[("main.p", main), ("util/lib.p", lib)]);
    ws.open("main.p", main);
    let hover = ws.hover("main.p", main, "Greet IN", 0);
    assert_says(&hover, "Greet", &["Greets the person."]);
}

const PARITY_CLASS: &str = r#"/** The class holds orders.
 *
 * It has a second paragraph
 * on two lines.
 */
CLASS app.Orders:
    /** The count of the orders. */
    DEFINE PUBLIC PROPERTY Total AS INTEGER NO-UNDO GET. SET.

    /* Places one order. */
    METHOD PUBLIC VOID Place():
    END METHOD.
END CLASS.
"#;

const PARITY_PROGRAM: &str = r#"/* The header of the program. */

/** Saves the work. */
PROCEDURE saveWork:
END PROCEDURE.

FUNCTION countWork RETURNS INTEGER():
    /* Counts the work
       that is left. */
    RETURN 0.
END FUNCTION.
"#;

/// Each item of the model that has a body: its name and the body.
fn bodies(value: &Value, found: &mut Vec<(String, String)>) {
    match value {
        Value::Object(map) => {
            if let (Some(name), Some(body)) = (map.get("name"), map.get("doc"))
                && let (Some(name), Some(body)) = (name.as_str(), body["body"].as_str())
            {
                found.push((name.to_string(), body.to_string()));
            }
            map.values().for_each(|v| bodies(v, found));
        }
        Value::Array(list) => list.iter().for_each(|v| bodies(v, found)),
        _ => {}
    }
}

#[test]
fn a_hover_and_the_model_give_the_same_text() {
    let mut ws = Workspace::new(&[("work.p", PARITY_PROGRAM), ("app/Orders.cls", PARITY_CLASS)]);
    let output = session::oxabl_command("doc")
        .arg("--json")
        .current_dir(&ws.root)
        .output()
        .unwrap();
    assert!(output.status.success(), "{output:?}");
    let model: Value = serde_json::from_slice(&output.stdout).unwrap();
    let mut found = Vec::new();
    bodies(&model, &mut found);

    ws.open("work.p", PARITY_PROGRAM);
    ws.open("app/Orders.cls", PARITY_CLASS);
    for (file, text, name, needle) in [
        ("app/Orders.cls", PARITY_CLASS, "app.Orders", "app.Orders:"),
        ("app/Orders.cls", PARITY_CLASS, "Total", "Total AS"),
        ("app/Orders.cls", PARITY_CLASS, "Place", "Place()"),
        ("work.p", PARITY_PROGRAM, "saveWork", "saveWork:"),
        ("work.p", PARITY_PROGRAM, "countWork", "countWork RETURNS"),
    ] {
        let body = &found
            .iter()
            .find(|(of, _)| of == name)
            .unwrap_or_else(|| panic!("the model has no body of `{name}`: {found:?}"))
            .1;
        let hover = ws.hover(file, text, needle, 0);
        // The database effects of a routine come after its doc.
        let shown = hover.split("\n\n---\n\n**Database effects**").next();
        assert!(
            shown.is_some_and(|shown| shown.ends_with(&format!("---\n\n{body}"))),
            "`{name}`: the model says {body:?}, the hover says:\n{hover}"
        );
    }
}

#[test]
fn a_client_that_takes_plain_text_gets_plain_text() {
    let capabilities = json!({"textDocument": {"hover": {"contentFormat": ["plaintext"]}}});
    let main = "/** Counts *all* the `things`, a_b and 2 > 1. */\n\
                DEFINE VARIABLE iOne AS INTEGER NO-UNDO.\niOne = 1.\n";
    let mut ws = Workspace::with(&[("main.p", main)], capabilities);
    ws.open("main.p", main);
    let hover = ws.hover("main.p", main, "iOne = 1", 0);
    assert_says(&hover, "iOne", &["Counts all the things, a_b and 2 > 1."]);
    for mark in ["```", "---", "*", "`", "\\"] {
        assert!(!hover.contains(mark), "plain text holds `{mark}`:\n{hover}");
    }
    // A link of a built-in name keeps its address.
    let hover = ws.hover("main.p", main, "DEFINE", 0);
    assert_says(&hover, "DEFINE", &["Progress documentation (https://"]);
}

const BASE: &str = "CLASS app.Base:\n    METHOD PUBLIC VOID Grow():\n    END METHOD.\nEND CLASS.\n";

const LINKED: &str = r#"USING app.Color.

/** Has [Area], [Grow], [Color:Green] and {@link app.Base the base}.
    Not [Nope], not [Color:Nope] and not values[Area]. */
CLASS app.Linked INHERITS app.Base:
    /** Its area. See [app.Color]. */
    METHOD PUBLIC DECIMAL Area():
        RETURN 1.
    END METHOD.
END CLASS.
"#;

/// The Markdown of a link with `label` to the line of `needle` in the file.
fn link_to(ws: &Workspace, label: &str, file: &str, text: &str, needle: &str) -> String {
    let at = text.find(needle).unwrap_or_else(|| panic!("no `{needle}`"));
    let line = text[..at].matches('\n').count() + 1;
    format!("[{label}]({}#L{line})", server_uri(&ws.root.join(file)))
}

/// The URI that the server writes for `path`: on Windows it codes the colon of the drive.
#[cfg(unix)]
fn server_uri(path: &std::path::Path) -> String {
    file_uri(path)
}

#[cfg(windows)]
fn server_uri(path: &std::path::Path) -> String {
    let text = path.to_str().expect("a path that is text");
    oxabl_lsp::uri::format_file_uri_windows(text).expect("a full path")
}

#[test]
fn a_link_of_a_class_goes_to_its_place() {
    let main = "DEFINE VARIABLE oLinked AS app.Linked NO-UNDO.\n\
                oLinked = NEW app.Linked().\noLinked:Area().\n";
    let files = [
        ("main.p", main),
        ("app/Linked.cls", LINKED),
        ("app/Base.cls", BASE),
        ("app/Color.cls", COLOR),
    ];
    let mut ws = Workspace::new(&files);
    ws.open("main.p", main);
    ws.open("app/Linked.cls", LINKED);

    let said = [
        link_to(&ws, "Area", "app/Linked.cls", LINKED, "Area()"),
        link_to(&ws, "Grow", "app/Base.cls", BASE, "Grow()"),
        link_to(&ws, "Color:Green", "app/Color.cls", COLOR, "Green"),
        link_to(&ws, "the base", "app/Base.cls", BASE, "app.Base"),
    ];
    let said: Vec<&str> = said.iter().map(String::as_str).collect();
    // From the open class and from a program that names it.
    for (file, text, needle) in [
        ("app/Linked.cls", LINKED, "app.Linked INHERITS"),
        ("main.p", main, "app.Linked NO-UNDO"),
    ] {
        let hover = ws.hover(file, text, needle, 0);
        assert_says(&hover, needle, &said);
        assert_says(
            &hover,
            needle,
            &[r"\[Nope\]", r"\[Color:Nope\]", r"values\[Area\]"],
        );
        assert_eq!(hover.matches("](file:").count(), said.len(), "{hover}");
    }

    let color = link_to(&ws, "app.Color", "app/Color.cls", COLOR, "app.Color");
    let hover = ws.hover("main.p", main, "Area()", 0);
    assert_says(&hover, "Area", &[&color]);
}

#[test]
fn a_link_of_a_program_goes_to_its_routine_or_data() {
    let main = "DEFINE VARIABLE iCount AS INTEGER NO-UNDO.\n\n\
                /** Adds to [iCount] with {@link next_Step}, not [iNone]. */\n\
                PROCEDURE Tally:\nEND PROCEDURE.\n\n\
                PROCEDURE next_Step:\nEND PROCEDURE.\n\n\
                RUN Tally.\n";
    let mut ws = Workspace::new(&[("main.p", main)]);
    ws.open("main.p", main);
    let hover = ws.hover("main.p", main, "Tally.", 0);
    let said = [
        link_to(&ws, "iCount", "main.p", main, "iCount"),
        link_to(&ws, "next_Step", "main.p", main, "next_Step:"),
    ];
    assert_says(&hover, "Tally", &[&said[0], &said[1], r"\[iNone\]"]);
}

#[test]
fn a_client_that_takes_plain_text_gets_the_name_of_a_link() {
    let capabilities = json!({"textDocument": {"hover": {"contentFormat": ["plaintext"]}}});
    let main = "/** Calls [Step] and {@link Step again}. */\n\
                PROCEDURE Tally:\nEND PROCEDURE.\n\n\
                PROCEDURE Step:\nEND PROCEDURE.\n\nRUN Tally.\n";
    let mut ws = Workspace::with(&[("main.p", main)], capabilities);
    ws.open("main.p", main);
    let hover = ws.hover("main.p", main, "Tally.", 0);
    assert_says(&hover, "Tally", &["Calls Step and again."]);
    assert!(!hover.contains("file:"), "{hover}");
}

const DRAWABLE: &str = "INTERFACE app.Drawable:\n    /** Draws it, see [Erase]. */\n    \
    METHOD PUBLIC VOID Draw().\n\n    METHOD PUBLIC VOID Erase().\nEND INTERFACE.\n";

const GROUND: &str = r#"CLASS app.Ground:
    /** Scales by a number. */
    METHOD PUBLIC VOID Scale(INPUT pdBy AS DECIMAL):
    END METHOD.

    /** Scales by a name. */
    METHOD PUBLIC VOID Scale(INPUT pcBy AS CHARACTER):
    END METHOD.

    /** The label. */
    DEFINE PUBLIC PROPERTY Label AS CHARACTER NO-UNDO GET. SET.

    METHOD PUBLIC VOID Reset():
    END METHOD.

    /** Grows the ground. */
    METHOD PUBLIC VOID Grow():
    END METHOD.

    /** Hidden in the ground. */
    METHOD PRIVATE VOID Hidden():
    END METHOD.
END CLASS.
"#;

const MIDDLE: &str = "CLASS app.Middle INHERITS app.Ground:\n    \
    METHOD PUBLIC OVERRIDE VOID Reset():\n    END METHOD.\nEND CLASS.\n";

const SQUARE: &str = r#"CLASS app.Square INHERITS app.Middle IMPLEMENTS app.Drawable:
    METHOD PUBLIC OVERRIDE VOID Scale(INPUT pcBy AS CHARACTER):
    END METHOD.

    DEFINE PUBLIC OVERRIDE PROPERTY Label AS CHARACTER NO-UNDO GET. SET.

    METHOD PUBLIC OVERRIDE VOID Reset():
    END METHOD.

    /** Grows the square. */
    METHOD PUBLIC OVERRIDE VOID Grow():
    END METHOD.

    METHOD PUBLIC VOID Hidden():
    END METHOD.

    METHOD PUBLIC VOID Draw():
    END METHOD.

    METHOD PUBLIC VOID Erase():
    END METHOD.
END CLASS.
"#;

const DRAWS: &str = "DEFINE VARIABLE oSquare AS app.Square NO-UNDO.\n\
    oSquare = NEW app.Square().\noSquare:Draw().\noSquare:Scale(\"x\").\n";

fn squares() -> Workspace {
    let mut ws = Workspace::new(&[
        ("draws.p", DRAWS),
        ("app/Drawable.cls", DRAWABLE),
        ("app/Ground.cls", GROUND),
        ("app/Middle.cls", MIDDLE),
        ("app/Square.cls", SQUARE),
    ]);
    ws.open("draws.p", DRAWS);
    ws.open("app/Square.cls", SQUARE);
    ws
}

#[test]
fn an_override_with_no_comment_shows_the_comment_of_its_base() {
    let mut ws = squares();
    for (file, text, needle, from, said) in [
        (
            "app/Square.cls",
            SQUARE,
            "Scale(",
            "app.Ground",
            "Scales by a name.",
        ),
        (
            "app/Square.cls",
            SQUARE,
            "Label AS",
            "app.Ground",
            "The label.",
        ),
        (
            "app/Square.cls",
            SQUARE,
            "Draw()",
            "app.Drawable",
            "Draws it",
        ),
        ("draws.p", DRAWS, "Draw()", "app.Drawable", "Draws it"),
        (
            "draws.p",
            DRAWS,
            "Scale(",
            "app.Ground",
            "Scales by a name.",
        ),
    ] {
        let hover = ws.hover(file, text, needle, 0);
        assert_says(&hover, needle, &[&format!("From `{from}`:"), said]);
        assert!(!hover.contains("Scales by a number."), "{hover}");
    }
    // A link of the doc of a base goes to a place in the base.
    let erase = link_to(&ws, "Erase", "app/Drawable.cls", DRAWABLE, "Erase()");
    let hover = ws.hover("draws.p", DRAWS, "Draw()", 0);
    assert_says(&hover, "Draw", &[&erase]);
}

#[test]
fn a_member_takes_no_comment_that_is_not_of_its_base() {
    let mut ws = squares();
    // A comment of its own is the only one.
    let hover = ws.hover("app/Square.cls", SQUARE, "Grow()", 0);
    assert_says(&hover, "Grow", &["Grows the square."]);
    assert!(!hover.contains("Grows the ground."), "{hover}");
    assert!(!hover.contains("From `"), "{hover}");
    // No base has one, and a private member is no base.
    for needle in ["Reset()", "Hidden()"] {
        let hover = ws.hover("app/Square.cls", SQUARE, needle, 0);
        assert!(!hover.contains("From `"), "{needle}: {hover}");
        assert!(
            !hover.contains("Hidden in the ground."),
            "{needle}: {hover}"
        );
    }
}

impl Workspace {
    /// Replace the text of the open document `name`.
    fn change(&mut self, name: &str, text: &str) {
        self.session.send(json!({
            "jsonrpc": "2.0", "method": "textDocument/didChange",
            "params": {
                "textDocument": {"uri": file_uri(&self.root.join(name)), "version": 2},
                "contentChanges": [{"text": text}],
            },
        }));
    }

    /// The completion item with the label `label` at the end of `text`, which
    /// is what `name` holds now.
    #[track_caller]
    fn item(&mut self, name: &str, text: &str, label: &str) -> Value {
        let line = text.matches('\n').count();
        let character = text
            .rsplit('\n')
            .next()
            .unwrap_or("")
            .encode_utf16()
            .count();
        let answer = self.session.request(
            "textDocument/completion",
            json!({
                "textDocument": {"uri": file_uri(&self.root.join(name))},
                "position": {"line": line, "character": character},
            }),
        );
        answer["result"]["items"]
            .as_array()
            .and_then(|items| items.iter().find(|item| item["label"] == label))
            .unwrap_or_else(|| panic!("no item `{label}` after {text:?}: {answer}"))
            .clone()
    }

    /// Wait until the list after `text` holds `label`: the classes of the
    /// workspace are listed in the background.
    fn listed(&mut self, name: &str, text: &str, label: &str) {
        let line = text.matches('\n').count();
        let character = text
            .rsplit('\n')
            .next()
            .unwrap_or("")
            .encode_utf16()
            .count();
        let uri = file_uri(&self.root.join(name));
        until(&format!("`{label}` is listed"), || {
            let answer = self.session.request(
                "textDocument/completion",
                json!({
                    "textDocument": {"uri": uri},
                    "position": {"line": line, "character": character},
                }),
            );
            answer["result"]["items"]
                .as_array()
                .is_some_and(|items| items.iter().any(|item| item["label"] == label))
        });
    }

    /// The item as `completionItem/resolve` gives it back.
    fn resolved(&mut self, name: &str, text: &str, label: &str) -> Value {
        let item = self.item(name, text, label);
        self.session.request("completionItem/resolve", item)["result"].clone()
    }
}

const PICKS: &str = "/** Keeps the total. */\nDEFINE VARIABLE iTotal AS INTEGER NO-UNDO.\n\n\
    /** @deprecated 3.0 Use Sum. */\nFUNCTION OldSum RETURNS INTEGER ():\n    \
    RETURN 0.\nEND FUNCTION.\n\nDEFINE VARIABLE oShape AS app.Shape NO-UNDO.\n";

const OLD: &str = "/** Kept for old callers.\n    @deprecated */\nCLASS app.Old:\n    \
    @Deprecated.\n    METHOD PUBLIC VOID Gone():\n    END METHOD.\n\n    \
    METHOD PUBLIC VOID Half(INPUT piA AS INTEGER):\n    END METHOD.\n\n    \
    /** @deprecated */\n    METHOD PUBLIC VOID Half(INPUT pcA AS CHARACTER):\n    \
    END METHOD.\nEND CLASS.\n";

/// The completion cases: the text after [`PICKS`], the item and what its doc
/// says.
const RESOLVED: [(&str, &str, &str); 7] = [
    ("iTot", "iTotal", "Keeps the total."),
    ("iTotal = Old", "OldSum", "**Deprecated**. 3.0 Use Sum."),
    ("oShape:Ar", "Area", "Gives the area."),
    ("oShape:Si", "Sides", "How many sides it has."),
    (
        "DEFINE VARIABLE o AS app.Ol",
        "app.Old",
        "Kept for old callers.",
    ),
    (
        "DEFINE VARIABLE o AS app.Old NO-UNDO.\no:Go",
        "Gone",
        "**Deprecated**",
    ),
    ("RUN util/hel", "util/helper.p", "Helps with the chores."),
];

fn picks(capabilities: Value) -> Workspace {
    Workspace::with(
        &[
            ("picks.p", PICKS),
            ("app/Shape.cls", SHAPE),
            ("app/Old.cls", OLD),
            ("util/helper.p", HELPER),
        ],
        capabilities,
    )
}

#[test]
fn a_resolved_item_shows_the_doc_and_the_list_shows_none() {
    let mut ws = picks(json!({"textDocument": {"completion": {}}}));
    ws.open("picks.p", PICKS);
    for (typed, label, said) in RESOLVED {
        let text = format!("{PICKS}{typed}");
        ws.change("picks.p", &text);
        ws.listed("picks.p", &text, label);
        let item = ws.item("picks.p", &text, label);
        assert!(!item.to_string().contains(said), "{label}: {item}");
        assert_eq!(item.get("deprecated"), None, "{label}: {item}");
        let resolved = ws.resolved("picks.p", &text, label);
        let doc = resolved["documentation"]["value"].as_str().unwrap_or("");
        assert!(doc.contains(said), "{label}: {resolved}");
    }
}

#[test]
fn a_resolved_item_says_that_it_is_deprecated() {
    let tags = json!({"textDocument": {"completion": {"completionItem":
        {"tagSupport": {"valueSet": [1]}}}}});
    for (capabilities, key, mark) in [
        (tags, "tags", json!([1])),
        (
            json!({"textDocument": {"completion": {}}}),
            "deprecated",
            json!(true),
        ),
    ] {
        let mut ws = picks(capabilities);
        ws.open("picks.p", PICKS);
        for (typed, label, deprecated) in [
            ("iTot", "iTotal", false),
            ("iTotal = Old", "OldSum", true),
            ("DEFINE VARIABLE o AS app.Ol", "app.Old", true),
            ("DEFINE VARIABLE o AS app.Old NO-UNDO.\no:Go", "Gone", true),
            // One overload is not deprecated.
            ("DEFINE VARIABLE o AS app.Old NO-UNDO.\no:Ha", "Half", false),
        ] {
            let text = format!("{PICKS}{typed}");
            ws.change("picks.p", &text);
            ws.listed("picks.p", &text, label);
            let resolved = ws.resolved("picks.p", &text, label);
            let expected = deprecated.then_some(&mark);
            assert_eq!(resolved.get(key), expected, "{label}: {resolved}");
        }
    }
}

#[test]
fn a_resolved_item_of_a_plain_text_client_is_plain_text() {
    let capabilities = json!({"textDocument": {"completion": {"completionItem":
        {"documentationFormat": ["plaintext"]}}}});
    let mut ws = picks(capabilities);
    let text = format!("{PICKS}iTotal = Old");
    ws.open("picks.p", &text);
    let resolved = ws.resolved("picks.p", &text, "OldSum");
    assert_eq!(resolved["documentation"]["kind"], "plaintext", "{resolved}");
    let doc = resolved["documentation"]["value"].as_str().unwrap_or("");
    assert!(doc.contains("Deprecated. 3.0 Use Sum."), "{doc}");
    assert!(!doc.contains("```") && !doc.contains("**"), "{doc}");
}

impl Workspace {
    /// The signature help at the end of `text`, which is what `name` holds
    /// now.
    #[track_caller]
    fn signatures(&mut self, name: &str, text: &str) -> Vec<Value> {
        let line = text.matches('\n').count();
        let character = text
            .rsplit('\n')
            .next()
            .unwrap_or("")
            .encode_utf16()
            .count();
        let answer = self.session.request(
            "textDocument/signatureHelp",
            json!({
                "textDocument": {"uri": file_uri(&self.root.join(name))},
                "position": {"line": line, "character": character},
            }),
        );
        answer["result"]["signatures"]
            .as_array()
            .unwrap_or_else(|| panic!("no signatures after {text:?}: {answer}"))
            .clone()
    }
}

/// The text of the documentation of `value`, or the empty text.
fn docs(value: &Value) -> &str {
    value["documentation"]["value"].as_str().unwrap_or("")
}

const CALLS: &str = "/** Adds up.\n    @param piB The second number. */\n\
    FUNCTION AddUp RETURNS INTEGER (\n    \
    INPUT piA AS INTEGER, /* The first number. */\n    INPUT piB AS INTEGER):\n    \
    RETURN piA + piB.\nEND FUNCTION.\n\n/** Sweeps.\n    @param pcRoom The room. */\n\
    PROCEDURE Sweep:\n    DEFINE INPUT PARAMETER pcRoom AS CHARACTER NO-UNDO.\n\
    END PROCEDURE.\n\nDEFINE VARIABLE oShape AS app.Shape NO-UNDO.\n\
    DEFINE VARIABLE oBox AS app.Box NO-UNDO.\n\
    DEFINE VARIABLE hLib AS HANDLE NO-UNDO.\nRUN util/lib.p PERSISTENT SET hLib.\n";

const GREET: &str = "/* Says hello. */\n\nDEFINE INPUT PARAMETER pcWho AS CHARACTER NO-UNDO. \
    // Who to greet.\nMESSAGE pcWho.\n";

const LIB: &str = "PROCEDURE Wave:\n    /* Waves a hand. */\n    \
    DEFINE INPUT PARAMETER piTimes AS INTEGER NO-UNDO. // How often.\nEND PROCEDURE.\n";

const BOX: &str = "CLASS app.Box INHERITS app.Shape:\n    \
    METHOD PUBLIC OVERRIDE DECIMAL Area(INPUT pdScale AS DECIMAL):\n        \
    RETURN 1.\n    END METHOD.\nEND CLASS.\n";

const TOOL: &str = "CLASS app.Tool:\n    /** Makes a plain one. */\n    \
    CONSTRUCTOR PUBLIC Tool():\n    END CONSTRUCTOR.\n\n    /** Makes one of a size. */\n    \
    CONSTRUCTOR PUBLIC Tool(INPUT piSize AS INTEGER):\n    END CONSTRUCTOR.\n\n    \
    /** Cuts a number. */\n    METHOD PUBLIC VOID Cut(INPUT piAt AS INTEGER):\n    \
    END METHOD.\n\n    /** Cuts a text. */\n    \
    METHOD PUBLIC VOID Cut(INPUT pcAt AS CHARACTER):\n    END METHOD.\nEND CLASS.\n";

fn calls(capabilities: Value) -> Workspace {
    let mut ws = Workspace::with(
        &[
            ("calls.p", CALLS),
            ("app/Shape.cls", SHAPE),
            ("app/Box.cls", BOX),
            ("app/Tool.cls", TOOL),
            ("greet.p", GREET),
            ("util/lib.p", LIB),
        ],
        capabilities,
    );
    ws.open("calls.p", CALLS);
    ws
}

/// The call cases: the text after [`CALLS`], what the doc of the signature
/// says and what that of the last parameter says.
const CALLED: [(&str, &str, &str); 6] = [
    ("MESSAGE AddUp(1, ", "Adds up.", "The second number."),
    ("MESSAGE AddUp(", "Adds up.", "The second number."),
    ("RUN Sweep(", "Sweeps.", "The room."),
    ("RUN greet.p(", "Says hello.", "Who to greet."),
    ("RUN Wave IN hLib (", "Waves a hand.", "How often."),
    ("oBox:Area(", "From `app.Shape`", "The scale to use."),
];

#[test]
fn signature_help_shows_the_doc_of_the_routine_and_of_each_parameter() {
    let mut ws = calls(json!({}));
    let shape = [("oShape:Area(", "Gives the area.", "The scale to use.")];
    for (typed, said, parameter) in CALLED.into_iter().chain(shape) {
        let text = format!("{CALLS}{typed}");
        ws.change("calls.p", &text);
        let signatures = ws.signatures("calls.p", &text);
        assert_eq!(signatures.len(), 1, "{typed}: {signatures:?}");
        let signature = &signatures[0];
        assert!(docs(signature).contains(said), "{typed}: {signature}");
        let last = signature["parameters"].as_array().unwrap().last().unwrap();
        assert!(docs(last).contains(parameter), "{typed}: {signature}");
    }
    let text = format!("{CALLS}MESSAGE AddUp(");
    ws.change("calls.p", &text);
    let signatures = ws.signatures("calls.p", &text);
    let first = &signatures[0]["parameters"][0];
    assert!(docs(first).contains("The first number."), "{first}");
}

#[test]
fn each_overload_shows_its_own_doc() {
    let mut ws = calls(json!({}));
    for (typed, wanted) in [
        (
            "DEFINE VARIABLE o AS app.Tool NO-UNDO.\no = NEW app.Tool(",
            [
                ("Tool()", "Makes a plain one."),
                ("piSize", "Makes one of a size."),
            ],
        ),
        (
            "DEFINE VARIABLE o AS app.Tool NO-UNDO.\no:Cut(",
            [("piAt", "Cuts a number."), ("pcAt", "Cuts a text.")],
        ),
    ] {
        let text = format!("{CALLS}{typed}");
        ws.change("calls.p", &text);
        let signatures = ws.signatures("calls.p", &text);
        assert_eq!(signatures.len(), 2, "{typed}: {signatures:?}");
        for (label, said) in wanted {
            let signature = signatures
                .iter()
                .find(|s| s["label"].as_str().is_some_and(|l| l.contains(label)))
                .unwrap_or_else(|| panic!("no `{label}`: {signatures:?}"));
            assert!(docs(signature).contains(said), "{typed}: {signature}");
        }
    }
}

#[test]
fn a_signature_of_a_plain_text_client_is_plain_text() {
    let mut ws = calls(json!({"textDocument": {"signatureHelp":
        {"signatureInformation": {"documentationFormat": ["plaintext"]}}}}));
    let text = format!("{CALLS}oBox:Area(");
    ws.change("calls.p", &text);
    let signatures = ws.signatures("calls.p", &text);
    for value in [&signatures[0], &signatures[0]["parameters"][0]] {
        assert_eq!(value["documentation"]["kind"], "plaintext", "{value}");
        assert!(!docs(value).contains(['`', '*']), "{value}");
    }
}

const OWN: &str = "CLASS app.Own:\n    /** Starts empty. */\n    CONSTRUCTOR PUBLIC Own():\n    \
    END CONSTRUCTOR.\n\n    /** Starts full.\n        @param piN How full. */\n    \
    CONSTRUCTOR PUBLIC Own(INPUT piN AS INTEGER):\n    END CONSTRUCTOR.\n\n    \
    /** Puts one.\n        @param piN The thing. */\n    \
    METHOD PUBLIC VOID Put(INPUT piN AS INTEGER):\n    END METHOD.\n\n    \
    METHOD PUBLIC VOID Go():\n        ";

#[test]
fn a_call_inside_the_class_shows_the_docs_of_its_own_members() {
    let mut ws = Workspace::new(&[]);
    ws.open("app/Own.cls", OWN);
    for (typed, label, said) in [
        ("Put(", "Put(", "Puts one."),
        ("NEW app.Own(", "piN", "Starts full."),
        ("NEW app.Own(", "Own()", "Starts empty."),
    ] {
        let text = format!("{OWN}{typed}");
        ws.change("app/Own.cls", &text);
        let signatures = ws.signatures("app/Own.cls", &text);
        let signature = signatures
            .iter()
            .find(|s| s["label"].as_str().is_some_and(|l| l.contains(label)))
            .unwrap_or_else(|| panic!("no `{label}`: {signatures:?}"));
        assert!(docs(signature).contains(said), "{typed}: {signature}");
        if said == "Starts full." {
            let parameter = &signature["parameters"][0];
            assert!(docs(parameter).contains("How full."), "{signature}");
        }
    }
}

const OLD_PARTS: &str = r#"/** Parts of the tool. */
CLASS app.Tool:
    /** @deprecated 3.0 Use Total. */
    DEFINE PUBLIC PROPERTY Count AS INTEGER NO-UNDO GET. SET.
    DEFINE PUBLIC PROPERTY Total AS INTEGER NO-UNDO GET. SET.

    /** @deprecated Use Fresh. */
    METHOD PUBLIC VOID Stale():
    END METHOD.

    @Deprecated(since="2.0").
    METHOD PUBLIC VOID Older():
    END METHOD.

    METHOD PUBLIC VOID Fresh():
    END METHOD.

    /** @deprecated */
    METHOD PUBLIC VOID Half():
    END METHOD.

    METHOD PUBLIC VOID Half(INPUT piN AS INTEGER):
    END METHOD.

    /** @deprecated */
    METHOD PUBLIC VOID Part():
    END METHOD.

    /** Still in use. */
    METHOD PUBLIC VOID Part(INPUT piN AS INTEGER):
    END METHOD.
END CLASS.
"#;

const OLD_CLASS: &str = "/** @deprecated */\nCLASS app.Gone:\nEND CLASS.\n";

const OLD_RUN: &str = "/* @deprecated Run util/fresh.p. */\n\nMESSAGE \"old\".\n";

const OLD_INC: &str = "/** @deprecated */\nDEFINE VARIABLE iFromInclude AS INTEGER NO-UNDO.\n";

const OLD_MAIN: &str = r#"DEFINE VARIABLE oTool AS app.Tool NO-UNDO.
DEFINE VARIABLE oGone AS app.Gone NO-UNDO.
/** @deprecated Use iNew. */
DEFINE VARIABLE iOld AS INTEGER NO-UNDO.
DEFINE VARIABLE iNew AS INTEGER NO-UNDO.
/** @deprecated */
FUNCTION oldSum RETURNS INTEGER ():
    RETURN 0.
END FUNCTION.
/** @deprecated */
PROCEDURE oldWork:
END PROCEDURE.
{old.i}
oTool = NEW app.Tool().
oTool:Stale().
oTool:Older().
oTool:Fresh().
oTool:Half().
oTool:Part().
MESSAGE oTool:Count oTool:Total.
iNew = iOld + oldSum().
iFromInclude = 1.
RUN oldWork.
RUN util/stale.p.
"#;

fn old_program() -> Workspace {
    let mut ws = Workspace::with(
        &[
            ("main.p", OLD_MAIN),
            ("app/Tool.cls", OLD_PARTS),
            ("app/Gone.cls", OLD_CLASS),
            ("util/stale.p", OLD_RUN),
            ("old.i", OLD_INC),
        ],
        json!({
            "textDocument": {"semanticTokens": {
                "requests": {"full": true},
                "tokenTypes": [], "tokenModifiers": [], "formats": ["relative"]
            }},
            "workspace": {"semanticTokens": {"refreshSupport": true}}
        }),
    );
    ws.open("main.p", OLD_MAIN);
    ws
}

/// The `(line, text)` of each token of `name` that has the modifier
/// `deprecated`.
fn struck(ws: &mut Workspace, name: &str, text: &str) -> Vec<(u64, String)> {
    let provider = &ws.session.initialized["result"]["capabilities"]["semanticTokensProvider"];
    let bit = provider["legend"]["tokenModifiers"]
        .as_array()
        .unwrap()
        .iter()
        .position(|modifier| modifier == "deprecated")
        .expect("the legend has `deprecated`");
    let answer = ws.session.request(
        "textDocument/semanticTokens/full",
        json!({"textDocument": {"uri": file_uri(&ws.root.join(name))}}),
    );
    let data: Vec<u64> = answer["result"]["data"]
        .as_array()
        .unwrap_or_else(|| panic!("no tokens: {answer}"))
        .iter()
        .map(|n| n.as_u64().unwrap())
        .collect();
    let lines: Vec<&str> = text.split('\n').collect();
    let (mut line, mut column) = (0, 0);
    let mut found = Vec::new();
    for token in data.chunks(5) {
        line += token[0];
        column = if token[0] == 0 {
            column + token[1]
        } else {
            token[1]
        };
        if token[4] & (1 << bit) != 0 {
            let name = &lines[line as usize][column as usize..(column + token[2]) as usize];
            found.push((line, name.to_string()));
        }
    }
    found
}

#[test]
fn a_use_of_a_deprecated_declaration_has_the_modifier() {
    let mut ws = old_program();
    let expected: Vec<(u64, String)> = [
        (1, "app.Gone"),
        (14, "Stale"),
        (15, "Older"),
        (19, "Count"),
        (20, "iOld"),
        (20, "oldSum"),
        (21, "iFromInclude"),
        (22, "oldWork"),
    ]
    .iter()
    .map(|(line, name)| (*line, name.to_string()))
    .collect();
    assert_eq!(struck(&mut ws, "main.p", OLD_MAIN), expected);
}

const USES_TOOL: &str = "DEFINE VARIABLE oTool AS app.Tool NO-UNDO.\n\
                         oTool:Stale().\noTool:Fresh().\n";

#[test]
fn an_unsaved_annotation_of_another_file_marks_its_use() {
    let mut ws = old_program();
    ws.open("other.p", USES_TOOL);
    let stale = (1, "Stale".to_string());
    assert_eq!(
        struck(&mut ws, "other.p", USES_TOOL),
        std::slice::from_ref(&stale)
    );
    let marked = OLD_PARTS.replace(
        "    METHOD PUBLIC VOID Fresh",
        "    @Deprecated.\n    METHOD PUBLIC VOID Fresh",
    );
    ws.open("app/Tool.cls", &marked);
    // The tokens of `other.p` are of a file that changed.
    ws.session
        .wait_for(|m| m["method"] == json!("workspace/semanticTokens/refresh"));
    assert_eq!(
        struck(&mut ws, "other.p", USES_TOOL),
        [stale, (2, "Fresh".to_string())]
    );
}

#[test]
fn a_published_deprecated_use_follows_a_change_of_only_the_comment() {
    let config = format!("{CONFIG}[workspace.lint]\nenable = [\"deprecation\"]\n");
    let main =
        "DEFINE VARIABLE oTool AS app.Tool NO-UNDO.\noTool = NEW app.Tool().\noTool:Run1().\n";
    let tool = |comment: &str| {
        format!(
            "CLASS app.Tool:\n    {comment}\n    METHOD PUBLIC VOID Run1():\n    END METHOD.\nEND CLASS.\n"
        )
    };
    let stale = tool("/** @deprecated Use Run2. */");
    let mut ws = Workspace::new(&[
        ("oxabl.toml", &config),
        ("main.p", main),
        ("app/Tool.cls", &stale),
    ]);
    ws.open("main.p", main);
    let uri = json!(file_uri(&ws.root.join("main.p")));
    let published = |session: &Session, messages: &[&str]| {
        session.wait_for(|m| {
            m["method"] == "textDocument/publishDiagnostics"
                && m["params"]["uri"] == uri
                && m["params"]["diagnostics"].as_array().is_some_and(|found| {
                    found
                        .iter()
                        .filter(|d| d["code"] == "DP001")
                        // 2 is `DiagnosticTag.Deprecated`.
                        .filter(|d| d["tags"] == json!([2]))
                        .map(|d| d["message"].as_str().unwrap_or_default())
                        .eq(messages.iter().copied())
                })
        })
    };
    let said = ["`Run1` is deprecated: Use Run2."];
    published(&ws.session, &said);

    let class = ws.root.join("app/Tool.cls");
    for (comment, messages) in [
        ("/** Runs. */", &[][..]),
        ("/** @deprecated Use Run2. */", &said[..]),
    ] {
        std::fs::write(&class, tool(comment)).unwrap();
        ws.session.send(json!({
            "jsonrpc": "2.0", "method": "workspace/didChangeWatchedFiles",
            "params": {"changes": [{"uri": file_uri(&class), "type": 2}]}
        }));
        published(&ws.session, messages);
    }
}
