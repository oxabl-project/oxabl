//! White space before a period, a comma and a block colon is removed where the
//! compiler reads the joined text as it read the spaced one, and stays
//! everywhere else. `docs/design/style-guide.md` records the compiler facts.
//! All text here is synthetic.

use std::fs;
use std::path::{Path, PathBuf};

use oxabl_formatter::{FormatBail, format, format_ranges};
use oxabl_lexer::{Kind, tokenize};
use oxabl_parser::{Parser, Program};
use oxabl_style::StyleGuide;

fn parse(src: &str) -> Program {
    let tokens = tokenize(src);
    Parser::new(&tokens, src).parse_program()
}

#[track_caller]
fn run(src: &str) -> String {
    let program = parse(src);
    assert!(program.is_ok(), "fixture must parse: {:?}", program.errors);
    format(src, &program, &StyleGuide::default_base())
        .unwrap_or_else(|e| panic!("unexpected bail: {e}\n{src}"))
}

#[track_caller]
fn assert_formats(input: &str, expected: &str) {
    let out = run(input);
    assert_eq!(out, expected);
    assert_eq!(run(&out), out, "not idempotent");
}

#[track_caller]
fn assert_stable(src: &str) {
    assert_formats(src, src);
}

#[test]
fn the_space_before_a_period_a_comma_and_a_block_colon_is_removed() {
    assert_formats(
        "DEFINE VARIABLE iOrders   AS INTEGER NO-UNDO .\n\
         FOR EACH Customer NO-LOCK ,\n\
         EACH Order OF Customer NO-LOCK :\n\
         DISPLAY Customer.Name .\n\
         END .\n",
        "DEFINE VARIABLE iOrders   AS INTEGER NO-UNDO.\n\
         FOR EACH Customer NO-LOCK,\n\
         EACH Order OF Customer NO-LOCK:\n    \
         DISPLAY Customer.Name.\n\
         END.\n",
    );
}

#[test]
fn a_period_joins_the_token_before_it() {
    for (spaced, joined) in [
        ("x = 1 .\n", "x = 1.\n"),
        ("x = 1.5 .\n", "x = 1.5.\n"),
        ("d = 1/2/2026 .\n", "d = 1/2/2026.\n"),
        ("c = \"a\" .\n", "c = \"a\".\n"),
        ("c = \"a\":U \t .\n", "c = \"a\":U.\n"),
        ("x = ? .\n", "x = ?.\n"),
        ("x = f(1) .\n", "x = f(1).\n"),
        ("x = a[1] .\n", "x = a[1].\n"),
        ("MESSAGE h:NAME .\n", "MESSAGE h:NAME.\n"),
        ("MESSAGE x /* c */ .\n", "MESSAGE x /* c */.\n"),
        ("MESSAGE {name.i} .\n", "MESSAGE {name.i}.\n"),
        ("USING Progress.Lang.* .\n", "USING Progress.Lang.*.\n"),
        ("x = 1 . y = 2 .\n", "x = 1. y = 2.\n"),
        ("MESSAGE x . // c\n", "MESSAGE x. // c\n"),
        ("x = 1 .\r\ny = 2 .\r\n", "x = 1.\r\ny = 2.\r\n"),
        ("x = 1 .", "x = 1.\n"),
    ] {
        assert_formats(spaced, joined);
    }
}

#[test]
fn a_period_stays_where_the_join_could_be_read_another_way() {
    // A preprocessor value can end in a period, and `..` does not compile.
    assert_stable("MESSAGE {&value} .\n");
    assert_stable("MESSAGE {1} .\n");
    assert_stable("MESSAGE 2. .\n");
    // The first period joins, the second does not join the first.
    assert_formats("MESSAGE x . .\n", "MESSAGE x. .\n");
    // Not a terminator: it reads a field of the default buffer.
    assert_stable("MESSAGE .fld.\n");
    // A directive keyword stays apart.
    assert_stable("&IF TRUE &THEN .\n&ENDIF\n");
    // `\` before a blank is an escape.
    assert_stable("OS-COMMAND SILENT cd \\ .\n");
    // `~.` is an escape.
    assert_stable("MESSAGE x ~ .\n");
    // On a line of its own.
    assert_stable("MESSAGE x // c\n    .\n");
    assert_stable("MESSAGE x\n.\n");
    assert_stable("DO:\n    x = 1\n    .\nEND.\n");
}

#[test]
fn a_directive_keeps_its_text() {
    assert_stable("&SCOPED-DEFINE a b , c .\nMESSAGE \"x\".\n");
    assert_stable("&GLOBAL-DEFINE a x , ~\n    y .\nMESSAGE \"x\".\n");
    assert_stable("&MESSAGE a .\nMESSAGE \"x\".\n");
    assert_stable("&MESSAGE a ~\nb .\nMESSAGE \"x\".\n");
    assert_formats(
        "&IF DEFINED(a) &THEN\nx = 1 .\n&ENDIF\n",
        "&IF DEFINED(a) &THEN\n    x = 1.\n&ENDIF\n",
    );
}

#[test]
fn a_comma_joins_the_token_before_it() {
    for (spaced, joined) in [
        ("x = MAXIMUM(1 , 2) .\n", "x = MAXIMUM(1, 2).\n"),
        (
            "x = MAXIMUM(1.5 ,.5 , {&a} , y).\n",
            "x = MAXIMUM(1.5,.5, {&a}, y).\n",
        ),
        ("x = f(a /* c */ , b).\n", "x = f(a /* c */, b).\n"),
        ("x = f(a[1] , \"b\" , ?).\n", "x = f(a[1], \"b\", ?).\n"),
    ] {
        assert_formats(spaced, joined);
    }
    assert_stable("x = f(a\n    , b).\n");
}

#[test]
fn a_command_line_keeps_the_space_before_a_comma() {
    // The compiler passes the text to the shell as written.
    assert_stable("OS-COMMAND SILENT echo a , b.\n");
    assert_stable("UNIX SILENT echo a , b.\n");
    assert_stable("DOS SILENT echo a , b.\n");
    assert_stable("OUTPUT THROUGH echo a , b.\n");
    assert_stable("INPUT THRU echo a , b.\n");
    // The next statement is not part of the command.
    assert_formats(
        "UNIX SILENT echo a , b.\nx = f(a , b).\n",
        "UNIX SILENT echo a , b.\nx = f(a, b).\n",
    );
}

#[test]
fn every_block_header_loses_the_space_before_its_colon() {
    for header in [
        "DO :",
        "DO i = 1 TO 2 :",
        "DO WHILE h:NAME = \"a\" :",
        "DO /* c */ :",
        "REPEAT :",
        "FOR EACH Customer NO-LOCK :",
        "FOR FIRST {&table} :",
    ] {
        let joined = format!("{}:", header.strip_suffix(" :").unwrap());
        assert_formats(&format!("{header}\nEND.\n"), &format!("{joined}\nEND.\n"));
        assert_formats(
            &format!("{header} x = 1. END.\n"),
            &format!("{joined} x = 1. END.\n"),
        );
    }
    assert_formats(
        "PROCEDURE p :\nEND PROCEDURE .\n",
        "PROCEDURE p:\nEND PROCEDURE.\n",
    );
    assert_formats(
        "FUNCTION f RETURNS INTEGER (INPUT a AS INTEGER) :\nRETURN a .\nEND FUNCTION .\n",
        "FUNCTION f RETURNS INTEGER (INPUT a AS INTEGER):\n    RETURN a.\nEND FUNCTION.\n",
    );
    assert_formats(
        "CASE x :\nWHEN 1 THEN DO : END .\nEND CASE .\n",
        "CASE x:\n    WHEN 1 THEN DO: END.\nEND CASE.\n",
    );
    assert_formats(
        "outer : DO :\nLEAVE outer .\nEND .\n",
        "outer: DO:\n    LEAVE outer.\nEND.\n",
    );
    assert_formats(
        "DO ON ERROR UNDO, THROW :\nCATCH e AS Progress.Lang.Error :\nEND CATCH .\nFINALLY :\nEND FINALLY .\nEND .\n",
        "DO ON ERROR UNDO, THROW:\n    CATCH e AS Progress.Lang.Error:\n    END CATCH.\n    FINALLY:\n    END FINALLY.\nEND.\n",
    );
    assert_formats(
        "ON CHOOSE OF btn DO :\nEND .\n",
        "ON CHOOSE OF btn DO:\nEND.\n",
    );
    assert_formats(
        "IF x THEN DO :\nEND .\nELSE DO :\nEND .\n",
        "IF x THEN DO:\nEND.\nELSE DO:\nEND.\n",
    );
    assert_formats(
        "ENUM Color :\nDEFINE ENUM Red .\nEND ENUM .\n",
        "ENUM Color:\nDEFINE ENUM Red.\nEND ENUM.\n",
    );
}

#[test]
fn class_members_lose_the_space_before_their_colons() {
    assert_formats(
        "CLASS Foo INHERITS Bar :\n\
         DEFINE PUBLIC PROPERTY P AS INTEGER NO-UNDO\n\
         GET () :\nRETURN 1 .\nEND GET .\n\
         SET (v AS INTEGER) :\nEND SET .\n\
         CONSTRUCTOR PUBLIC Foo () :\nEND CONSTRUCTOR .\n\
         METHOD PUBLIC VOID m (INPUT a AS INTEGER) :\nEND METHOD .\n\
         DESTRUCTOR Foo () :\nEND DESTRUCTOR .\n\
         END CLASS .\n",
        "CLASS Foo INHERITS Bar:\n    \
         DEFINE PUBLIC PROPERTY P AS INTEGER NO-UNDO\n    \
         GET ():\n        RETURN 1.\n    END GET.\n    \
         SET (v AS INTEGER):\n    END SET.\n    \
         CONSTRUCTOR PUBLIC Foo ():\n    END CONSTRUCTOR.\n    \
         METHOD PUBLIC VOID m (INPUT a AS INTEGER):\n    END METHOD.\n    \
         DESTRUCTOR Foo ():\n    END DESTRUCTOR.\n\
         END CLASS.\n",
    );
    assert_formats(
        "INTERFACE IFoo :\nMETHOD VOID m () .\nEND INTERFACE .\n",
        "INTERFACE IFoo:\n    METHOD VOID m ().\nEND INTERFACE.\n",
    );
}

#[test]
fn a_colon_that_is_not_a_block_colon_stays() {
    // An attribute or method colon reads the same with the space, and stays.
    assert_stable("MESSAGE h :NAME.\n");
    assert_stable("h :SET-REPOSITION-TO-ROW(1).\n");
    // A colon that no white space follows ends no header.
    assert_stable("DO WHILE x = h :HANDLE:\nEND.\n");
    // On a line of its own.
    assert_stable("DO\n:\nEND.\n");
    // In a command line, which the tree does not show as a header.
    assert_stable("OS-COMMAND SILENT echo a : b.\n");
}

#[test]
fn a_tab_in_a_string_keeps_its_column() {
    assert_stable("x = f(a , \"b\tc\").\n");
    assert_formats("x = f(\"b\tc\" , a).\n", "x = f(\"b\tc\", a).\n");
}

#[test]
fn a_line_that_starts_inside_a_string_is_joined_after_it() {
    assert_formats(
        "DO:\nMESSAGE \"one\ntwo\" .\nEND.\n",
        "DO:\n    MESSAGE \"one\ntwo\".\nEND.\n",
    );
}

/// The whole-file result for the lines of the range, and no other change.
#[test]
fn a_selection_joins_only_inside_its_lines() {
    let src = "DO :\n    x = 1 .\n    y = f(a , b) .\nEND .\n";
    let program = parse(src);
    let at = src.find("y =").unwrap();
    let edits = format_ranges(
        src,
        &program,
        &StyleGuide::default_base(),
        std::slice::from_ref(&(at..at + 1)),
    )
    .unwrap();
    let mut out = src.to_string();
    for edit in edits.iter().rev() {
        out.replace_range(edit.start..edit.end, &edit.new_text);
    }
    assert_eq!(out, "DO :\n    x = 1 .\n    y = f(a, b).\nEND .\n");
}

fn abl_files(dir: &Path, out: &mut Vec<PathBuf>) {
    for entry in fs::read_dir(dir).expect("readable directory") {
        let path = entry.expect("directory entry").path();
        let name = path.file_name().and_then(|n| n.to_str()).unwrap_or("");
        if path.is_dir() {
            if !matches!(name, "target" | "node_modules" | ".git" | ".vscode-test") {
                abl_files(&path, out);
            }
        } else if matches!(
            path.extension().and_then(|e| e.to_str()),
            Some("p" | "cls" | "i" | "w")
        ) {
            out.push(path);
        }
    }
}

/// The text with a space before every period, comma and block or label colon.
fn spaced(src: &str) -> String {
    let mut out = String::with_capacity(src.len() * 2);
    let mut at = 0;
    for t in tokenize(src) {
        let terminates = src
            .as_bytes()
            .get(t.end as usize)
            .is_none_or(u8::is_ascii_whitespace);
        if t.kind == Kind::Comma || (matches!(t.kind, Kind::Period | Kind::Colon) && terminates) {
            out.push_str(&src[at..t.start as usize]);
            out.push(' ');
            at = t.start as usize;
        }
    }
    out.push_str(&src[at..]);
    out
}

/// Every code token as the compiler reads it: its text, and whether white space
/// follows it, which tells a terminator from a member access.
fn code(src: &str) -> Vec<(Kind, &str, bool)> {
    tokenize(src)
        .into_iter()
        .filter(|t| !matches!(t.kind, Kind::Comment | Kind::Eof))
        .map(|t| {
            let ends = matches!(t.kind, Kind::Period | Kind::Colon)
                && src
                    .as_bytes()
                    .get(t.end as usize)
                    .is_none_or(u8::is_ascii_whitespace);
            (t.kind, t.slice(src), ends)
        })
        .collect()
}

#[test]
fn every_abl_file_of_the_repository_keeps_its_tokens_and_settles() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let mut files = Vec::new();
    for dir in ["crates", "clients", "fuzz", "scripts", "resources"] {
        abl_files(&root.join(dir), &mut files);
    }
    let style = StyleGuide::default_base();
    let (mut checked, mut joined) = (0, 0);
    for path in &files {
        let Ok(source) = fs::read_to_string(path) else {
            continue;
        };
        for src in [spaced(&source), source] {
            let program = parse(&src);
            if !program.is_ok() {
                continue;
            }
            let name = path.display();
            let out = match format(&src, &program, &style) {
                Ok(out) => out,
                Err(FormatBail::SemanticGuardTripped) => panic!("{name}: the guard tripped"),
                Err(_) => continue,
            };
            assert_eq!(code(&src), code(&out), "{name}: a token changed");
            let again = format(&out, &parse(&out), &style)
                .unwrap_or_else(|e| panic!("{name}: second format bailed: {e}"));
            assert_eq!(out, again, "{name}: not idempotent");
            checked += 1;
            joined += usize::from(out.len() < src.len());
        }
    }
    assert!(checked > 300, "only {checked} texts were formatted");
    assert!(joined > 100, "only {joined} texts lost a space");
}
