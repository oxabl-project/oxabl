//! `oxabl fix --strip-appbuilder` (`docs/design/code-actions.md`, "Strip
//! AppBuilder markup"): the marker lines go, every line of code and every other
//! comment stays. Synthetic ABL only.

#![cfg(unix)]

use std::fs;
use std::process::Command;

use tempfile::TempDir;

struct Out {
    exit: Option<i32>,
    stderr: String,
}

fn project(file: &str, text: &str) -> TempDir {
    let dir = TempDir::new().unwrap();
    fs::write(dir.path().join("oxabl.toml"), "[workspace]\nname = \"t\"\n").unwrap();
    fs::write(dir.path().join(file), text).unwrap();
    dir
}

fn fix(dir: &TempDir, args: &[&str]) -> Out {
    let output = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .current_dir(dir.path())
        .arg("fix")
        .args(args)
        .output()
        .unwrap();
    Out {
        exit: output.status.code(),
        stderr: String::from_utf8_lossy(&output.stderr).into_owned(),
    }
}

/// What the AppBuilder writes, one section after the other.
const WINDOW: &str = "\
&ANALYZE-SUSPEND _VERSION-NUMBER AB_v10r12 GUI
&ANALYZE-RESUME
&Scoped-define WINDOW-NAME C-Win
&ANALYZE-SUSPEND _UIB-CODE-BLOCK _CUSTOM _DEFINITIONS C-Win
/* File: demo.w */
DEFINE VARIABLE cName AS CHARACTER NO-UNDO.
/* _UIB-CODE-BLOCK-END */
&ANALYZE-RESUME


&ANALYZE-SUSPEND _UIB-PREPROCESSOR-BLOCK

/* ********************  Preprocessor Definitions  ******************** */
&Scoped-define PROCEDURE-TYPE Window
/* _UIB-PREPROCESSOR-BLOCK-END */
&ANALYZE-RESUME


&ANALYZE-SUSPEND _PROCEDURE-SETTINGS
/* Settings for THIS-PROCEDURE
   Type: Window
 */
&ANALYZE-RESUME _END-PROCEDURE-SETTINGS

&ANALYZE-SUSPEND _CREATE-WINDOW
IF SESSION:DISPLAY-TYPE = \"GUI\":U THEN
  CREATE WINDOW C-Win ASSIGN
         HIDDEN = YES
         TITLE = \"demo\".
&ANALYZE-RESUME

&ANALYZE-SUSPEND _QUERY-BLOCK BROWSE br
/* Query rebuild information for BROWSE br
     _Query            is NOT OPENED
*/  /* BROWSE br */
&ANALYZE-RESUME

&ANALYZE-SUSPEND _XFTR \"Advanced Query Options\" C-Win _INLINE
/* _XFTR \"Advanced Query Options\" */
&ANALYZE-RESUME

&ANALYZE-SUSPEND _UIB-CODE-BLOCK _CUSTOM _MAIN-BLOCK C-Win
DISPLAY cName.
/* _UIB-CODE-BLOCK-END */
&ANALYZE-RESUME
";

/// [`WINDOW`] without its marker lines: all code, and every other comment.
const WINDOW_STRIPPED: &str = "\
&Scoped-define WINDOW-NAME C-Win
/* File: demo.w */
DEFINE VARIABLE cName AS CHARACTER NO-UNDO.



/* ********************  Preprocessor Definitions  ******************** */
&Scoped-define PROCEDURE-TYPE Window


/* Settings for THIS-PROCEDURE
   Type: Window
 */

IF SESSION:DISPLAY-TYPE = \"GUI\":U THEN
  CREATE WINDOW C-Win ASSIGN
         HIDDEN = YES
         TITLE = \"demo\".

/* Query rebuild information for BROWSE br
     _Query            is NOT OPENED
*/  /* BROWSE br */


DISPLAY cName.
";

#[test]
fn removes_the_markers_and_keeps_the_code_and_the_other_comments() {
    let dir = project("demo.w", WINDOW);
    let out = fix(&dir, &["--strip-appbuilder", "demo.w"]);
    assert_eq!(out.exit, Some(0), "{}", out.stderr);
    assert_eq!(
        fs::read_to_string(dir.path().join("demo.w")).unwrap(),
        WINDOW_STRIPPED
    );
}

#[test]
fn a_second_run_changes_nothing_and_check_agrees() {
    let dir = project("demo.w", WINDOW);
    fix(&dir, &["--strip-appbuilder", "demo.w"]);
    let out = fix(&dir, &["--strip-appbuilder", "--check", "demo.w"]);
    assert_eq!(out.exit, Some(0), "{}", out.stderr);
}

#[test]
fn check_fails_for_a_file_that_has_markers_and_writes_nothing() {
    let dir = project("demo.w", WINDOW);
    let out = fix(&dir, &["--strip-appbuilder", "--check", "demo.w"]);
    assert_eq!(out.exit, Some(1), "{}", out.stderr);
    assert!(out.stderr.contains("would fix"), "{}", out.stderr);
    assert_eq!(
        fs::read_to_string(dir.path().join("demo.w")).unwrap(),
        WINDOW
    );
}

#[test]
fn a_file_with_no_markup_is_not_touched() {
    let text = "/* plain */\nDEFINE VARIABLE i AS INTEGER NO-UNDO.\nDISPLAY i.\n";
    let dir = project("plain.p", text);
    let out = fix(&dir, &["--strip-appbuilder", "--check", "plain.p"]);
    assert_eq!(out.exit, Some(0), "{}", out.stderr);
    fix(&dir, &["--strip-appbuilder", "plain.p"]);
    assert_eq!(
        fs::read_to_string(dir.path().join("plain.p")).unwrap(),
        text
    );
}

#[test]
fn text_that_only_looks_like_a_marker_stays() {
    // A string, a block comment with more text, a marker that shares its line
    // with code, and a marker that a `~` continues.
    let text = "\
DEFINE VARIABLE s AS CHARACTER NO-UNDO INITIAL \"&ANALYZE-SUSPEND _CREATE-WINDOW\".
/* &ANALYZE-RESUME */
/* _UIB-CODE-BLOCK-END and more */
DISPLAY s. &ANALYZE-RESUME
/* _UIB-CODE-BLOCK-END */ DISPLAY s.
&ANALYZE-RESUME
";
    let dir = project("odd.p", text);
    let out = fix(&dir, &["--strip-appbuilder", "odd.p"]);
    assert_eq!(out.exit, Some(0), "{}", out.stderr);
    // The one real marker goes, and each look-alike stays.
    assert_eq!(
        fs::read_to_string(dir.path().join("odd.p")).unwrap(),
        text.strip_suffix("&ANALYZE-RESUME\n").unwrap()
    );
}

#[test]
fn the_markers_go_in_any_letter_case_and_with_crlf() {
    let text = "&analyze-suspend _UIB-CODE-BLOCK\r\nDISPLAY 1.\r\n/* _UIB-CODE-BLOCK-END */\r\n&Analyze-Resume\r\n";
    let dir = project("crlf.p", text);
    fix(&dir, &["--strip-appbuilder", "crlf.p"]);
    assert_eq!(
        fs::read_to_string(dir.path().join("crlf.p")).unwrap(),
        "DISPLAY 1.\r\n"
    );
}

#[test]
fn a_marker_on_the_last_line_without_a_line_break_goes() {
    let dir = project("end.p", "DISPLAY 1.\n&ANALYZE-RESUME");
    fix(&dir, &["--strip-appbuilder", "end.p"]);
    assert_eq!(
        fs::read_to_string(dir.path().join("end.p")).unwrap(),
        "DISPLAY 1.\n"
    );
}

#[test]
fn a_file_that_does_not_parse_still_loses_its_markers() {
    // The markers are comments to the lexer, so no parse is needed.
    let dir = project(
        "bad.p",
        "&ANALYZE-SUSPEND _CREATE-WINDOW\nDEFINE VARIABLE.\n",
    );
    let out = fix(&dir, &["--strip-appbuilder", "bad.p"]);
    assert_eq!(out.exit, Some(0), "{}", out.stderr);
    assert_eq!(
        fs::read_to_string(dir.path().join("bad.p")).unwrap(),
        "DEFINE VARIABLE.\n"
    );
}

#[test]
fn it_combines_with_the_keyword_fixes() {
    let dir = TempDir::new().unwrap();
    fs::write(
        dir.path().join("oxabl.toml"),
        "[workspace]\nname = \"t\"\n[workspace.style]\nkeyword_case = \"Uppercase\"\n",
    )
    .unwrap();
    fs::write(
        dir.path().join("a.p"),
        "&ANALYZE-SUSPEND _CREATE-WINDOW\ndef var x as int no-undo.\n&ANALYZE-RESUME\n",
    )
    .unwrap();
    let out = fix(&dir, &["--strip-appbuilder", "--keyword-case", "a.p"]);
    assert_eq!(out.exit, Some(0), "{}", out.stderr);
    assert_eq!(
        fs::read_to_string(dir.path().join("a.p")).unwrap(),
        "DEF VAR x AS INT NO-UNDO.\n"
    );
}

#[test]
fn a_marker_that_the_line_above_continues_is_left_and_is_no_defect() {
    // The `~` joins the marker line to the `&SCOPED-DEFINE` value.
    let text = "&SCOPED-DEFINE X a ~\n&ANALYZE-RESUME\nDISPLAY 1.\n&ANALYZE-RESUME\n";
    let dir = project("joined.p", text);
    let out = fix(&dir, &["--strip-appbuilder", "joined.p"]);
    assert_eq!(out.exit, Some(0), "{}", out.stderr);
    assert_eq!(
        fs::read_to_string(dir.path().join("joined.p")).unwrap(),
        "&SCOPED-DEFINE X a ~\n&ANALYZE-RESUME\nDISPLAY 1.\n"
    );
    let out = fix(&dir, &["--strip-appbuilder", "--check", "joined.p"]);
    assert_eq!(out.exit, Some(0), "{}", out.stderr);
}
