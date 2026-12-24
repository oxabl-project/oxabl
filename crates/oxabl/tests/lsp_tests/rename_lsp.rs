//! `textDocument/prepareRename` and `textDocument/rename` through the real
//! `oxabl lsp` and its daemon (`docs/design/rename.md`): each kind of name that
//! a rename supports, the edits across files and includes, and each reason that
//! makes a rename refuse. A rename that refuses must make no edit.

use crate::session;

use std::collections::BTreeMap;
use std::path::{Path, PathBuf};

use serde_json::{Value, json};
use session::{Session, file_uri};

const CONFIG: &str = "[workspace]\nname = \"rename\"\n\
    [workspace.sources]\ninclude_paths = [\".\"]\n";

struct Workspace {
    _dir: tempfile::TempDir,
    root: PathBuf,
}

impl Workspace {
    fn new(files: &[(&str, &str)]) -> Workspace {
        Workspace::configured(CONFIG, files)
    }

    fn configured(config: &str, files: &[(&str, &str)]) -> Workspace {
        let dir = tempfile::tempdir().unwrap();
        let root = oxabl_common::canonical_path(dir.path()).unwrap();
        std::fs::write(root.join("oxabl.toml"), config).unwrap();
        for (name, text) in files {
            let path = root.join(name);
            std::fs::create_dir_all(path.parent().unwrap()).unwrap();
            std::fs::write(path, text).unwrap();
        }
        Workspace { _dir: dir, root }
    }

    fn path(&self, name: &str) -> PathBuf {
        self.root.join(name)
    }
}

/// The UTF-16 `(line, character)` of byte `at` in `text`.
fn utf16_at(text: &str, at: usize) -> (u64, u64) {
    let line_start = text[..at].rfind('\n').map_or(0, |n| n + 1);
    let line = text[..at].matches('\n').count();
    (
        line as u64,
        text[line_start..at].encode_utf16().count() as u64,
    )
}

/// The byte of UTF-16 position `(line, character)` in `text`.
fn byte_at(text: &str, line: u64, character: u64) -> usize {
    let mut start = 0;
    for _ in 0..line {
        start += text[start..].find('\n').expect("a line") + 1;
    }
    let mut units = 0;
    for (at, c) in text[start..].char_indices() {
        if units >= character {
            return start + at;
        }
        units += c.len_utf16() as u64;
    }
    text.len()
}

#[track_caller]
fn nth(text: &str, needle: &str, nth: usize) -> usize {
    text.match_indices(needle)
        .nth(nth)
        .unwrap_or_else(|| panic!("no occurrence {nth} of `{needle}`"))
        .0
}

/// A position one character into occurrence `occurrence` of `needle`.
fn position(file: &Path, text: &str, needle: &str, occurrence: usize) -> Value {
    let (line, character) = utf16_at(text, nth(text, needle, occurrence) + 1);
    json!({
        "textDocument": {"uri": file_uri(file)},
        "position": {"line": line, "character": character}
    })
}

/// The answer to `textDocument/rename` of occurrence `occurrence` of `needle`.
fn rename(
    session: &mut Session,
    file: &Path,
    text: &str,
    needle: &str,
    occurrence: usize,
    new_name: &str,
) -> Value {
    let mut params = position(file, text, needle, occurrence);
    params["newName"] = json!(new_name);
    session.request("textDocument/rename", params)
}

fn prepare(
    session: &mut Session,
    file: &Path,
    text: &str,
    needle: &str,
    occurrence: usize,
) -> Value {
    session.request(
        "textDocument/prepareRename",
        position(file, text, needle, occurrence),
    )
}

/// The edits of a rename answer, applied to `files` (path to text). The
/// answer is `changes` or `documentChanges`.
#[track_caller]
fn apply(answer: &Value, files: &mut BTreeMap<PathBuf, String>) -> usize {
    assert!(
        answer.get("error").is_none(),
        "the rename was refused: {}",
        answer["error"]["message"]
    );
    let result = &answer["result"];
    let mut by_file: Vec<(PathBuf, Vec<Value>)> = Vec::new();
    if let Some(changes) = result["changes"].as_object() {
        for (uri, edits) in changes {
            by_file.push((session::uri_path(uri), edits.as_array().unwrap().clone()));
        }
    }
    if let Some(changes) = result["documentChanges"].as_array() {
        for change in changes {
            by_file.push((
                session::uri_path(change["textDocument"]["uri"].as_str().unwrap()),
                change["edits"].as_array().unwrap().clone(),
            ));
        }
    }
    let mut count = 0;
    for (path, mut edits) in by_file {
        let text = files
            .entry(path.clone())
            .or_insert_with(|| std::fs::read_to_string(&path).unwrap())
            .clone();
        let at = |position: &Value| {
            byte_at(
                &text,
                position["line"].as_u64().unwrap(),
                position["character"].as_u64().unwrap(),
            )
        };
        edits.sort_by_key(|edit| std::cmp::Reverse(at(&edit["range"]["start"])));
        let mut out = text.clone();
        for edit in &edits {
            let (start, end) = (at(&edit["range"]["start"]), at(&edit["range"]["end"]));
            out.replace_range(start..end, edit["newText"].as_str().unwrap());
            count += 1;
        }
        files.insert(path, out);
    }
    count
}

/// The message of a refusal. Fails when the rename was not refused.
#[track_caller]
fn refusal(answer: &Value) -> String {
    assert!(
        answer.get("error").is_some(),
        "the rename must be refused, and gave {}",
        answer["result"]
    );
    answer["error"]["message"].as_str().unwrap().to_string()
}

const LOCALS: &str = "DEFINE VARIABLE iCount AS INTEGER NO-UNDO.\n\
    DEFINE VARIABLE iOther AS INTEGER NO-UNDO.\n\
    iCount = iCount + 1.\n\
    iOther = iCount.\n\
    PROCEDURE step:\n\
    \x20   DEFINE INPUT PARAMETER piValue AS INTEGER NO-UNDO.\n\
    \x20   DEFINE VARIABLE iCount2 AS INTEGER NO-UNDO.\n\
    \x20   iCount2 = piValue + iCount.\n\
    \x20   MESSAGE piValue iCount2.\n\
    END PROCEDURE.\n";

#[test]
fn a_variable_is_renamed_everywhere_it_is_used_in_its_unit() {
    let ws = Workspace::new(&[("a.p", LOCALS)]);
    let file = ws.path("a.p");
    let mut session = Session::start(&ws.root);
    session.open(&file, LOCALS);

    let answer = rename(&mut session, &file, LOCALS, "iCount + 1", 0, "iTotal");
    let mut files = BTreeMap::new();
    assert_eq!(apply(&answer, &mut files), 5);
    let renamed = &files[&file];
    assert_eq!(renamed.matches("iTotal").count(), 5);
    assert!(!renamed.contains("iCount ") && !renamed.contains("iCount."));
    assert!(renamed.contains("iCount2"), "a longer name is not touched");
    assert!(renamed.contains("DEFINE VARIABLE iTotal AS INTEGER"));
}

/// Apply the rename of occurrence `occurrence` of `needle` to a copy of the
/// workspace files: the text of each file that changed.
#[track_caller]
fn renamed(
    session: &mut Session,
    file: &Path,
    text: &str,
    needle: &str,
    occurrence: usize,
    new_name: &str,
) -> BTreeMap<PathBuf, String> {
    let answer = rename(session, file, text, needle, occurrence, new_name);
    let mut files = BTreeMap::new();
    apply(&answer, &mut files);
    files
}

#[test]
fn a_parameter_is_renamed_with_its_uses() {
    let ws = Workspace::new(&[("a.p", LOCALS)]);
    let file = ws.path("a.p");
    let mut session = Session::start(&ws.root);
    session.open(&file, LOCALS);
    let files = renamed(&mut session, &file, LOCALS, "piValue", 1, "piAmount");
    let text = &files[&file];
    assert_eq!(text.matches("piAmount").count(), 3);
    assert!(!text.contains("piValue"));
}

const TABLES: &str = "DEFINE TEMP-TABLE ttEmp NO-UNDO\n\
    \x20   FIELD empName AS CHARACTER\n\
    \x20   FIELD empAge AS INTEGER.\n\
    DEFINE BUFFER bEmp FOR ttEmp.\n\
    CREATE ttEmp.\n\
    ttEmp.empName = \"x\".\n\
    FOR EACH bEmp:\n\
    \x20   MESSAGE bEmp.empName bEmp.empAge.\n\
    END.\n";

#[test]
fn a_buffer_a_temp_table_and_a_field_are_each_renamed() {
    let ws = Workspace::new(&[("t.p", TABLES)]);
    let file = ws.path("t.p");
    let mut session = Session::start(&ws.root);
    session.open(&file, TABLES);

    let files = renamed(&mut session, &file, TABLES, "bEmp FOR", 0, "bPerson");
    let text = &files[&file];
    assert_eq!(text.matches("bPerson").count(), 4, "{text}");
    assert!(!text.contains("bEmp"));

    let files = renamed(&mut session, &file, TABLES, "ttEmp NO-UNDO", 0, "ttPerson");
    let text = &files[&file];
    assert_eq!(text.matches("ttPerson").count(), 4, "{text}");
    assert!(!text.contains("ttEmp"));

    let files = renamed(&mut session, &file, TABLES, "empName AS", 0, "fullName");
    let text = &files[&file];
    assert_eq!(text.matches("fullName").count(), 3, "{text}");
    assert!(!text.contains("empName"));
    assert!(text.contains("empAge"));
}

const LIB: &str = "PROCEDURE doWork:\n\
    \x20   RUN helper.\n\
    END PROCEDURE.\n\
    PROCEDURE helper:\n\
    END PROCEDURE.\n";
const MAIN: &str = "DEFINE VARIABLE hLib AS HANDLE NO-UNDO.\n\
    RUN lib.p PERSISTENT SET hLib.\n\
    RUN doWork IN hLib.\n";
const OTHER: &str = "DEFINE VARIABLE hUtil AS HANDLE NO-UNDO.\n\
    RUN lib.p PERSISTENT SET hUtil.\n\
    RUN doWork IN hUtil.\n";

#[test]
fn a_procedure_is_renamed_in_its_program_and_the_programs_that_run_it() {
    let ws = Workspace::new(&[("lib.p", LIB), ("main.p", MAIN), ("other.p", OTHER)]);
    let main = ws.path("main.p");
    let mut session = Session::start(&ws.root);
    session.open(&main, MAIN);
    let files = renamed(&mut session, &main, MAIN, "doWork IN", 0, "doTask");
    assert_eq!(files.len(), 3, "{files:?}");
    assert!(files[&ws.path("lib.p")].contains("PROCEDURE doTask:"));
    assert!(files[&ws.path("main.p")].contains("RUN doTask IN hLib."));
    assert!(files[&ws.path("other.p")].contains("RUN doTask IN hUtil."));
    assert!(
        files[&ws.path("lib.p")].contains("RUN helper."),
        "{files:?}"
    );
}

/// A rename that is refused: the message, which says why. Nothing is edited.
#[track_caller]
fn refused(
    session: &mut Session,
    file: &Path,
    text: &str,
    needle: &str,
    occurrence: usize,
    new_name: &str,
) -> String {
    refusal(&rename(session, file, text, needle, occurrence, new_name))
}

#[test]
fn a_new_name_that_is_not_a_name_or_is_a_keyword_is_refused() {
    let ws = Workspace::new(&[("a.p", LOCALS)]);
    let file = ws.path("a.p");
    let mut session = Session::start(&ws.root);
    session.open(&file, LOCALS);
    for (bad, why) in [
        ("DEFINE", "keyword"),
        ("def", "keyword"),
        ("1abc", "starts with a letter"),
        ("a b", "cannot be in a name"),
        ("", "empty"),
        ("a.b", "cannot be in a name"),
    ] {
        let message = refused(&mut session, &file, LOCALS, "iCount + 1", 0, bad);
        assert!(message.contains(why), "`{bad}`: {message}");
    }
}

const SHOP_CONFIG: &str = "[workspace]\nname = \"rename\"\n\
    [workspace.sources]\ninclude_paths = [\".\"]\n\
    [workspace.schema]\nfiles = [\"db/shop.df\"]\n";
const SHOP: &str = "ADD TABLE \"Item\"\n  AREA \"Data\"\n\n\
    ADD FIELD \"ItemNum\" OF \"Item\" AS integer\n  FORMAT \">>>>9\"\n\n";
const READS: &str = "DEFINE VARIABLE iNum AS INTEGER NO-UNDO.\n\
    FIND FIRST Item NO-LOCK NO-ERROR.\n\
    iNum = Item.ItemNum.\n";

#[test]
fn a_database_table_or_field_is_renamed_with_its_schema_and_a_clashing_name_is_refused() {
    let ws = Workspace::configured(SHOP_CONFIG, &[("db/shop.df", SHOP), ("r.p", READS)]);
    let file = ws.path("r.p");
    let mut session = Session::start(&ws.root);
    session.open(&file, READS);
    // A table or a field of the schema is renamed with its `.df`: the edit is
    // the one of `schema_rename_lsp`.
    let files = renamed(&mut session, &file, READS, "Item NO-LOCK", 0, "Thing");
    assert!(files[&ws.path("db/shop.df")].contains("ADD TABLE \"Thing\""));
    assert!(files[&file].contains("FIND FIRST Thing NO-LOCK"));
    let files = renamed(&mut session, &file, READS, "ItemNum", 0, "Number");
    assert!(files[&ws.path("db/shop.df")].contains("ADD FIELD \"Number\" OF \"Item\""));
    assert!(files[&file].contains("Item.Number"));
    // A variable may not take the name of a table or of a field.
    let message = refused(&mut session, &file, READS, "iNum =", 0, "Item");
    assert!(message.contains("name of a database table"), "{message}");
    let message = refused(&mut session, &file, READS, "iNum =", 0, "ItemNum");
    assert!(message.contains("field of a database table"), "{message}");
}

#[test]
fn a_name_that_is_declared_where_the_old_one_is_used_is_refused() {
    let ws = Workspace::new(&[("a.p", LOCALS)]);
    let file = ws.path("a.p");
    let mut session = Session::start(&ws.root);
    session.open(&file, LOCALS);
    // Same scope.
    let message = refused(&mut session, &file, LOCALS, "iCount + 1", 0, "iOther");
    assert!(message.contains("already declared"), "{message}");
    // Spelled differently in case: still the same name.
    let message = refused(&mut session, &file, LOCALS, "iCount + 1", 0, "IOTHER");
    assert!(message.contains("already declared"), "{message}");
    // A routine variable would hide the program's variable at a use.
    let message = refused(&mut session, &file, LOCALS, "iCount + 1", 0, "iCount2");
    assert!(message.contains("already declared"), "{message}");
    // A parameter would clash with the program variable the routine reads.
    let message = refused(&mut session, &file, LOCALS, "iCount2 AS", 0, "piValue");
    assert!(message.contains("already declared"), "{message}");
    // Only a respelling of the same name is no clash.
    let files = renamed(&mut session, &file, LOCALS, "iCount + 1", 0, "ICOUNT");
    assert_eq!(files[&file].matches("ICOUNT").count(), 5);
}

/// Runs an external program by a computed name: no routine of another unit.
const DYNAMIC: &str = "DEFINE VARIABLE cName AS CHARACTER NO-UNDO.\n\
    RUN VALUE(cName).\n\
    MESSAGE DYNAMIC-FUNCTION(cName).\n";
/// Runs a routine by a computed name in a persistent run of another unit.
const DYNAMIC_IN: &str = "DEFINE VARIABLE cName AS CHARACTER NO-UNDO.\n\
    DEFINE INPUT PARAMETER hAny AS HANDLE NO-UNDO.\n\
    RUN VALUE(cName) IN hAny.\n";
const BY_HANDLE: &str = "DEFINE INPUT PARAMETER hAny AS HANDLE NO-UNDO.\n\
    RUN doWork IN hAny.\n";
const FUNCTIONS: &str = "FUNCTION fnTwice RETURNS INTEGER (INPUT piValue AS INTEGER):\n\
    \x20   RETURN piValue * 2.\n\
    END FUNCTION.\n\
    DEFINE VARIABLE iOut AS INTEGER NO-UNDO.\n\
    iOut = fnTwice(3).\n";

#[test]
fn a_function_and_its_calls_are_renamed() {
    let ws = Workspace::new(&[("f.p", FUNCTIONS)]);
    let file = ws.path("f.p");
    let mut session = Session::start(&ws.root);
    session.open(&file, FUNCTIONS);
    let files = renamed(&mut session, &file, FUNCTIONS, "fnTwice(3)", 0, "fnDouble");
    let text = &files[&file];
    assert_eq!(text.matches("fnDouble").count(), 2, "{text}");
    assert!(!text.contains("fnTwice"));
}

#[test]
fn a_dynamic_call_that_can_reach_the_name_warns_the_rename() {
    // `lib.p` runs persistently in `main.p`, so a `RUN VALUE(...) IN h` of
    // any unit can reach `doWork`.
    let edited = warned_in(
        &[
            ("lib.p", LIB),
            ("main.p", MAIN),
            ("dynamic-in.p", DYNAMIC_IN),
        ],
        "main.p",
        ("doWork IN", 0),
        "doTask",
        &["1 call(s)", "`doWork`", "dynamic-in.p:3"],
    );
    assert!(
        edited
            .values()
            .any(|text| text.contains("PROCEDURE doTask:")),
        "{edited:?}"
    );
    // A program that computes its own function names. A `RUN` calls no
    // function, so a `RUN VALUE` is no warning of a function rename.
    let f = format!(
        "{FUNCTIONS}DEFINE VARIABLE cF AS CHARACTER NO-UNDO.\nMESSAGE DYNAMIC-FUNCTION(cF).\n"
    );
    warned_in(
        &[("f.p", &f)],
        "f.p",
        ("fnTwice(3)", 0),
        "fnDouble",
        &["1 call(s)", "f.p:7"],
    );
    let f = format!("{FUNCTIONS}DEFINE VARIABLE cN AS CHARACTER NO-UNDO.\nRUN VALUE(cN).\n");
    let ws = Workspace::new(&[("f.p", &f)]);
    let path = ws.path("f.p");
    let mut session = Session::start(&ws.root);
    session.open(&path, &f);
    let (answer, _, shown) =
        rename_with_messages(&mut session, &path, &f, "fnTwice(3)", 0, "fnDouble");
    apply(&answer, &mut BTreeMap::new());
    assert_eq!(run_time_warning(&shown), None);
}

#[test]
fn a_computed_call_anywhere_in_the_workspace_warns_the_rename_of_a_routine() {
    // `dynamic.p` runs a program by a computed name and calls a function by a
    // computed name. Each routine rename goes through and names the call that
    // can reach it.
    let files = [
        ("lib.p", LIB),
        ("main.p", MAIN),
        ("dynamic.p", DYNAMIC),
        ("f.p", FUNCTIONS),
    ];
    warned_in(
        &files,
        "f.p",
        ("fnTwice(3)", 0),
        "fnDouble",
        &["1 call(s)", "dynamic.p:3"],
    );
    for needle in ["helper.", "doWork:"] {
        warned_in(
            &files,
            "lib.p",
            (needle, 0),
            "assist",
            &["1 call(s)", "dynamic.p:2"],
        );
    }
    // A name that is not a routine has no warning.
    let ws = Workspace::new(&files);
    let main = ws.path("main.p");
    let mut session = Session::start(&ws.root);
    session.open(&main, MAIN);
    let (answer, _, shown) =
        rename_with_messages(&mut session, &main, MAIN, "hLib AS", 0, "hLibrary");
    let mut edited = BTreeMap::new();
    apply(&answer, &mut edited);
    assert!(
        edited[&main].contains("RUN doWork IN hLibrary."),
        "{edited:?}"
    );
    assert_eq!(run_time_warning(&shown), None);
}

#[test]
fn a_program_that_hands_out_its_handle_or_is_a_super_procedure_warns_the_rename() {
    // `THIS-PROCEDURE` given to another program.
    let lib = "PROCEDURE doWork:\n    MESSAGE \"w\".\nEND PROCEDURE.\nRUN user.p (INPUT THIS-PROCEDURE).\n";
    warned_in(
        &[("lib.p", lib), ("dynamic-in.p", DYNAMIC_IN)],
        "lib.p",
        ("doWork:", 0),
        "doTask",
        &["dynamic-in.p:3"],
    );
    // A super procedure: any `RUN VALUE` of the workspace can reach it.
    let lib = "PROCEDURE doWork:\n    MESSAGE \"w\".\nEND PROCEDURE.\n";
    let main = "DEFINE VARIABLE hLib AS HANDLE NO-UNDO.\n\
        RUN lib.p PERSISTENT SET hLib.\n\
        SESSION:ADD-SUPER-PROCEDURE(hLib).\n";
    warned_in(
        &[("lib.p", lib), ("main.p", main), ("dynamic.p", DYNAMIC)],
        "lib.p",
        ("doWork:", 0),
        "doTask",
        &["dynamic.p:2"],
    );
    // Without a computed call anywhere, there is no warning.
    let ws = Workspace::new(&[("lib.p", lib), ("main.p", main)]);
    let path = ws.path("lib.p");
    let mut session = Session::start(&ws.root);
    session.open(&path, lib);
    let (answer, _, shown) = rename_with_messages(&mut session, &path, lib, "doWork:", 0, "doTask");
    let mut files = BTreeMap::new();
    apply(&answer, &mut files);
    assert!(files[&path].contains("PROCEDURE doTask:"), "{files:?}");
    assert_eq!(run_time_warning(&shown), None);
}

#[test]
fn a_call_through_a_handle_that_oxabl_cannot_follow_makes_the_rename_refuse() {
    let ws = Workspace::new(&[("lib.p", LIB), ("main.p", MAIN), ("by-handle.p", BY_HANDLE)]);
    let main = ws.path("main.p");
    let mut session = Session::start(&ws.root);
    session.open(&main, MAIN);
    let message = refused(&mut session, &main, MAIN, "doWork IN", 0, "doTask");
    assert!(message.contains("handle"), "{message}");
    // `helper` is called by no handle: the rename goes through.
    let lib = ws.path("lib.p");
    session.open(&lib, LIB);
    let files = renamed(&mut session, &lib, LIB, "helper.", 0, "assist");
    assert!(files[&lib].contains("PROCEDURE assist:"), "{files:?}");
}

#[test]
fn a_run_of_r_code_that_sets_a_handle_makes_the_rename_of_its_routines_refuse() {
    const RCODE_MAIN: &str = "DEFINE VARIABLE hLib AS HANDLE NO-UNDO.\n\
        RUN lib.r PERSISTENT SET hLib.\n\
        RUN doWork IN hLib.\n";
    const ELSEWHERE: &str = "PROCEDURE doIt:\nEND PROCEDURE.\n";
    let ws = Workspace::new(&[
        ("lib.p", LIB),
        ("main.p", RCODE_MAIN),
        ("elsewhere.p", ELSEWHERE),
    ]);
    let lib = ws.path("lib.p");
    let mut session = Session::start(&ws.root);
    session.open(&lib, LIB);
    // The call in `main.p` runs `lib.p` as r-code, and no search reaches it.
    let message = refused(&mut session, &lib, LIB, "doWork:", 0, "doTask");
    assert!(message.contains("RUN of r-code"), "{message}");
    // No `RUN` names r-code of this program: the rename goes through.
    let other = ws.path("elsewhere.p");
    session.open(&other, ELSEWHERE);
    let files = renamed(&mut session, &other, ELSEWHERE, "doIt:", 0, "doThat");
    assert!(files[&other].contains("PROCEDURE doThat:"), "{files:?}");
}

#[test]
fn a_string_that_holds_the_name_of_data_or_of_a_function_warns_the_rename() {
    let table = "DEFINE TEMP-TABLE ttEmp NO-UNDO\n\
        \x20   FIELD empName AS CHARACTER.\n\
        DEFINE BUFFER bEmp FOR ttEmp.\n\
        MESSAGE \"FOR EACH bEmp BY ttEmp.empName\".\n";
    let function = "FUNCTION isOpen RETURNS LOGICAL ():\n    RETURN TRUE.\n\
        END FUNCTION.\nMESSAGE \"WHERE isOpen() = TRUE\".\n";
    for (file, text, needle, new_name, place) in [
        (
            "t.p",
            table,
            "ttEmp NO",
            "ttStaff",
            "t.p:4: a string holds `ttEmp`",
        ),
        (
            "t.p",
            table,
            "empName AS",
            "fullName",
            "t.p:4: a string holds `empName`",
        ),
        (
            "t.p",
            table,
            "bEmp FOR",
            "bStaff",
            "t.p:4: a string holds `bEmp`",
        ),
        (
            "f.p",
            function,
            "isOpen",
            "isShut",
            "f.p:4: a string holds `isOpen`",
        ),
    ] {
        let edited = warned_in(&[(file, text)], file, (needle, 0), new_name, &[place]);
        let edited = edited.values().next().expect("an edited file");
        // The declaration changes and the string keeps the old name.
        assert!(edited.contains(new_name), "{edited}");
        assert!(edited.contains(text.lines().last().unwrap()), "{edited}");
    }
}

#[test]
fn a_string_that_is_the_name_of_a_local_procedure_warns_its_rename() {
    let text = "PROCEDURE doWork:\nEND PROCEDURE.\n\
        RUN VALUE(\"doWork\").\nMESSAGE \"doWork is done\".\n";
    let ws = Workspace::new(&[("a.p", text)]);
    let file = ws.path("a.p");
    let mut session = Session::start(&ws.root);
    session.open(&file, text);
    let (answer, _, shown) =
        rename_with_messages(&mut session, &file, text, "doWork:", 0, "doTask");
    apply(&answer, &mut BTreeMap::new());
    let warning = run_time_warning(&shown).expect("a warning");
    assert!(
        warning.contains("1 string(s) can reach `doWork`"),
        "{warning}"
    );
    assert!(
        warning.contains("a.p:3: a string holds `doWork`"),
        "{warning}"
    );
}

/// Nothing reads the name of a variable, a parameter, a stream or a frame from
/// a string.
#[test]
fn a_string_that_holds_the_name_of_a_variable_or_a_frame_gives_no_warning() {
    let text = "DEFINE INPUT PARAMETER cMode AS CHARACTER NO-UNDO.\n\
        DEFINE VARIABLE cName AS CHARACTER NO-UNDO.\n\
        DEFINE STREAM sOut.\n\
        DEFINE FRAME fMain cName.\n\
        cName = cMode.\n\
        MESSAGE \"cName is empty\" \"cName\" \"cMode\" \"sOut\" \"fMain\".\n";
    let ws = Workspace::new(&[("v.p", text)]);
    let file = ws.path("v.p");
    let mut session = Session::start(&ws.root);
    session.open(&file, text);
    for (needle, new_name) in [
        ("cMode AS", "cKind"),
        ("sOut.", "sLog"),
        ("fMain cName", "fTop"),
    ] {
        let (answer, _, shown) =
            rename_with_messages(&mut session, &file, text, needle, 0, new_name);
        apply(&answer, &mut BTreeMap::new());
        assert_eq!(run_time_warning(&shown), None, "{needle}");
    }
}

const PREPROCESSED: &str = "&SCOPED-DEFINE sfx Name\n\
    DEFINE VARIABLE cFoo{&sfx} AS CHARACTER NO-UNDO.\n\
    cFooName = \"x\".\n\
    DEFINE VARIABLE iPlain AS INTEGER NO-UNDO.\n\
    iPlain = 1.\n";

#[test]
fn a_name_that_the_preprocessor_builds_makes_the_rename_refuse() {
    let ws = Workspace::new(&[("p.p", PREPROCESSED)]);
    let file = ws.path("p.p");
    let mut session = Session::start(&ws.root);
    session.open(&file, PREPROCESSED);
    let message = refused(&mut session, &file, PREPROCESSED, "cFooName =", 0, "cText");
    assert!(
        message.contains("preprocessor") || message.contains("did not resolve"),
        "{message}"
    );
    let files = renamed(&mut session, &file, PREPROCESSED, "iPlain =", 0, "iSingle");
    assert_eq!(files[&file].matches("iSingle").count(), 2);
}

#[test]
fn a_shared_variable_makes_the_rename_refuse() {
    let shared_main = "DEFINE NEW SHARED VARIABLE gsTotal AS INTEGER NO-UNDO.\n\
        RUN shared-sub.p.\n\
        gsTotal = 1.\n";
    let shared_sub = "DEFINE SHARED VARIABLE gsTotal AS INTEGER NO-UNDO.\ngsTotal = 2.\n";
    let ws = Workspace::new(&[
        ("shared-main.p", shared_main),
        ("shared-sub.p", shared_sub),
        ("lib.p", LIB),
        ("main.p", MAIN),
    ]);
    let file = ws.path("shared-main.p");
    let mut session = Session::start(&ws.root);
    session.open(&file, shared_main);
    let message = refused(&mut session, &file, shared_main, "gsTotal =", 0, "gsSum");
    assert!(message.contains("is shared"), "{message}");
}

/// The text of each `window/showMessage` of a rename that is about skipped
/// files.
fn skip_warnings(shown: &[String]) -> Vec<&String> {
    shown
        .iter()
        .filter(|text| text.contains("skips the files"))
        .collect()
}

#[test]
fn a_routine_rename_skips_an_encrypted_program_names_it_and_warns_once() {
    let ws = Workspace::new(&[("lib.p", LIB), ("main.p", MAIN)]);
    std::fs::write(
        ws.path("enc.p"),
        synthetic_encrypted_bytes(0x2545_f491_4f6c_dd1d),
    )
    .unwrap();
    let main = ws.path("main.p");
    let mut session = Session::start(&ws.root);
    session.open(&main, MAIN);
    let (answer, logged, shown) =
        rename_with_messages(&mut session, &main, MAIN, "doWork IN", 0, "doTask");
    let mut files = BTreeMap::new();
    apply(&answer, &mut files);
    assert!(files[&ws.path("lib.p")].contains("PROCEDURE doTask:"));
    assert!(files[&ws.path("main.p")].contains("RUN doTask IN hLib."));
    assert!(!files.contains_key(&ws.path("enc.p")), "{files:?}");
    let skipped = "enc.p: could not be analysed (encrypted)";
    assert!(
        logged
            .iter()
            .any(|line| line.contains("skipped 1 file(s)") && line.contains(skipped)),
        "{logged:?}"
    );
    let warnings = skip_warnings(&shown);
    assert_eq!(warnings.len(), 1, "{shown:?}");
    assert!(warnings[0].contains(skipped), "{warnings:?}");

    // The next rename of the connection logs the files again and shows no
    // warning.
    let (answer, logged, shown) =
        rename_with_messages(&mut session, &main, MAIN, "doWork IN", 0, "doTask");
    apply(&answer, &mut BTreeMap::new());
    assert!(
        logged.iter().any(|line| line.contains(skipped)),
        "{logged:?}"
    );
    assert_eq!(skip_warnings(&shown), Vec::<&String>::new());

    // A new connection is warned again.
    drop(session);
    let mut session = Session::start(&ws.root);
    session.open(&main, MAIN);
    let (_, _, shown) = rename_with_messages(&mut session, &main, MAIN, "doWork IN", 0, "doTask");
    assert_eq!(skip_warnings(&shown).len(), 1, "{shown:?}");
}

const DEFS: &str = "DEFINE VARIABLE gcShared AS CHARACTER NO-UNDO.\n\
    PROCEDURE useShared:\n\
    \x20   gcShared = \"y\".\n\
    END PROCEDURE.\n";
const USES_DEFS: &str = "{defs.i}\ngcShared = \"x\".\nRUN useShared.\n";
const ALSO_USES_DEFS: &str = "{defs.i}\nMESSAGE gcShared.\n";

#[test]
fn a_name_in_an_include_is_renamed_in_the_include_and_in_each_unit_that_uses_it() {
    let ws = Workspace::new(&[
        ("defs.i", DEFS),
        ("one.p", USES_DEFS),
        ("two.p", ALSO_USES_DEFS),
    ]);
    let one = ws.path("one.p");
    let mut session = Session::start(&ws.root);
    session.open(&one, USES_DEFS);
    // The buffer of `two.p` is not what is on disk: the edit follows the buffer.
    let two = ws.path("two.p");
    let two_buffer = "// unsaved\n{defs.i}\nMESSAGE gcShared.\n";
    session.open(&two, two_buffer);
    let answer = rename(&mut session, &one, USES_DEFS, "gcShared =", 0, "gcCommon");
    let mut files = BTreeMap::new();
    files.insert(two.clone(), two_buffer.to_string());
    apply(&answer, &mut files);
    assert_eq!(files[&ws.path("defs.i")].matches("gcCommon").count(), 2);
    assert!(files[&one].contains("gcCommon = \"x\"."));
    assert!(files[&two].contains("// unsaved\n{defs.i}\nMESSAGE gcCommon."));
    assert!(files.values().all(|text| !text.contains("gcShared")));
}

#[test]
fn a_name_in_an_include_that_clashes_in_another_unit_that_includes_it_is_refused() {
    let third = "{defs.i}\nDEFINE VARIABLE gcCommon AS CHARACTER NO-UNDO.\n";
    let ws = Workspace::new(&[("defs.i", DEFS), ("one.p", USES_DEFS), ("third.p", third)]);
    let one = ws.path("one.p");
    let mut session = Session::start(&ws.root);
    session.open(&one, USES_DEFS);
    let message = refused(&mut session, &one, USES_DEFS, "gcShared =", 0, "gcCommon");
    assert!(message.contains("already declared"), "{message}");
    assert!(message.contains("third.p"), "{message}");
}

#[test]
fn a_rename_names_the_version_of_each_open_document_when_the_client_takes_it() {
    let ws = Workspace::new(&[("lib.p", LIB), ("main.p", MAIN)]);
    let main = ws.path("main.p");
    let capabilities = json!({"workspace": {"workspaceEdit": {"documentChanges": true}}});
    let mut session = Session::start_with(&ws.root, capabilities);
    session.open(&main, MAIN);
    let answer = rename(&mut session, &main, MAIN, "doWork IN", 0, "doTask");
    let changes = answer["result"]["documentChanges"].as_array().unwrap();
    assert_eq!(changes.len(), 2, "{answer}");
    for change in changes {
        let uri = change["textDocument"]["uri"].as_str().unwrap();
        let version = &change["textDocument"]["version"];
        if uri == file_uri(&main) {
            assert_eq!(version, &json!(1), "the open document");
        } else {
            assert!(version.is_null(), "a file that is not open: {change}");
        }
    }
}

#[test]
fn prepare_rename_gives_the_range_and_the_name_or_says_why_not() {
    let ws = Workspace::new(&[
        ("a.p", LOCALS),
        ("lib.p", LIB),
        ("main.p", MAIN),
        ("by-handle.p", BY_HANDLE),
    ]);
    let file = ws.path("a.p");
    let mut session = Session::start(&ws.root);
    session.open(&file, LOCALS);
    let answer = prepare(&mut session, &file, LOCALS, "iCount + 1", 0);
    let result = &answer["result"];
    assert_eq!(result["placeholder"], json!("iCount"), "{answer}");
    let start = nth(LOCALS, "iCount + 1", 0);
    let (line, character) = utf16_at(LOCALS, start);
    assert_eq!(
        result["range"],
        json!({
            "start": {"line": line, "character": character},
            "end": {"line": line, "character": character + 6}
        })
    );
    // A keyword is not a name.
    let answer = prepare(&mut session, &file, LOCALS, "DEFINE VARIABLE", 0);
    assert!(
        answer.get("error").is_some() || answer["result"].is_null(),
        "{answer}"
    );
    // A refusal that the search finds is told at once.
    let lib = ws.path("lib.p");
    session.open(&lib, LIB);
    let answer = prepare(&mut session, &lib, LIB, "doWork", 0);
    assert!(
        answer["error"]["message"]
            .as_str()
            .unwrap()
            .contains("cannot follow"),
        "{answer}"
    );
}

const BASE: &str = "CLASS app.Base:\n\
    \x20   METHOD PUBLIC VOID Run():\n\
    \x20       MESSAGE \"base\".\n\
    \x20   END METHOD.\n\
    \x20   METHOD PUBLIC VOID Halt():\n\
    \x20   END METHOD.\n\
    \x20   METHOD PUBLIC VOID Halt(INPUT piCode AS INTEGER):\n\
    \x20   END METHOD.\n\
    END CLASS.\n";
const DERIVED: &str = "CLASS app.Derived INHERITS app.Base:\n\
    \x20   METHOD PUBLIC OVERRIDE VOID Run():\n\
    \x20       MESSAGE \"derived\".\n\
    \x20   END METHOD.\n\
    END CLASS.\n";
const RUNNER: &str = "INTERFACE app.IRunner:\n\
    \x20   METHOD PUBLIC VOID Execute().\n\
    END INTERFACE.\n";
const IMPL: &str = "CLASS app.Impl IMPLEMENTS app.IRunner:\n\
    \x20   METHOD PUBLIC VOID Execute():\n\
    \x20       MESSAGE \"impl\".\n\
    \x20   END METHOD.\n\
    END CLASS.\n";
const OTHER_IMPL: &str = "CLASS app.OtherImpl IMPLEMENTS app.IRunner:\n\
    \x20   METHOD PUBLIC VOID Execute():\n\
    \x20   END METHOD.\n\
    END CLASS.\n";
const CALLER: &str = "DEFINE VARIABLE oBase AS CLASS app.Base NO-UNDO.\n\
    DEFINE VARIABLE oDer AS CLASS app.Derived NO-UNDO.\n\
    DEFINE VARIABLE oRun AS CLASS app.IRunner NO-UNDO.\n\
    oBase = NEW app.Derived().\n\
    oBase:Run().\n\
    oDer = NEW app.Derived().\n\
    oDer:Run().\n\
    oBase:Halt().\n\
    oBase:Halt(2).\n\
    oRun = NEW app.Impl().\n\
    oRun:Execute().\n";

fn classes() -> Workspace {
    Workspace::new(&[
        ("app/Base.cls", BASE),
        ("app/Derived.cls", DERIVED),
        ("app/IRunner.cls", RUNNER),
        ("app/Impl.cls", IMPL),
        ("app/OtherImpl.cls", OTHER_IMPL),
        ("caller.p", CALLER),
    ])
}

#[test]
fn a_method_is_renamed_with_its_overrides_in_every_class_and_each_call() {
    let ws = classes();
    let caller = ws.path("caller.p");
    let mut session = Session::start(&ws.root);
    session.open(&caller, CALLER);
    // From a call through the base type.
    let files = renamed(&mut session, &caller, CALLER, "Run()", 0, "Go");
    assert!(files[&ws.path("app/Base.cls")].contains("METHOD PUBLIC VOID Go():"));
    assert!(files[&ws.path("app/Derived.cls")].contains("METHOD PUBLIC OVERRIDE VOID Go():"));
    assert_eq!(
        files[&caller].matches(":Go()").count(),
        2,
        "{}",
        files[&caller]
    );
    assert!(
        files
            .values()
            .all(|text| !text.contains(" Run(") && !text.contains(":Run(")),
        "{files:?}"
    );
    // From the override.
    let derived = ws.path("app/Derived.cls");
    session.open(&derived, DERIVED);
    let files = renamed(&mut session, &derived, DERIVED, "Run()", 0, "Go");
    assert_eq!(files.len(), 3, "{:?}", files.keys());
    assert!(
        files
            .values()
            .all(|text| !text.contains(" Run(") && !text.contains(":Run(")),
        "{files:?}"
    );
}

#[test]
fn a_member_rename_skips_an_encrypted_procedure_and_names_it() {
    let ws = classes();
    std::fs::write(
        ws.path("broken.p"),
        synthetic_encrypted_bytes(0x1234_5678_9abc_def0),
    )
    .unwrap();
    let caller = ws.path("caller.p");
    let mut session = Session::start(&ws.root);
    session.open(&caller, CALLER);
    let (answer, logged, _) = rename_with_messages(&mut session, &caller, CALLER, "Run()", 0, "Go");
    let mut files = BTreeMap::new();
    apply(&answer, &mut files);
    assert!(files[&ws.path("app/Base.cls")].contains("METHOD PUBLIC VOID Go():"));
    assert!(
        logged
            .iter()
            .any(|line| line.contains("broken.p: could not be analysed (encrypted)")),
        "{logged:?}"
    );
}

#[test]
fn a_hierarchy_subtypes_query_ignores_an_unanalysed_procedure() {
    let ws = classes();
    std::fs::write(
        ws.path("broken.p"),
        synthetic_encrypted_bytes(0x1234_5678_9abc_def0),
    )
    .unwrap();
    let base = ws.path("app/Base.cls");
    let mut session = Session::start(&ws.root);
    session.open(&base, BASE);
    let prepared = session.request(
        "textDocument/prepareTypeHierarchy",
        position(&base, BASE, "Base:", 0),
    );
    let item = prepared["result"][0].clone();
    assert!(
        item["name"]
            .as_str()
            .is_some_and(|name| name.contains("Base")),
        "{prepared}"
    );
    let answer = session.request("typeHierarchy/subtypes", json!({ "item": item }));
    let items = answer["result"]
        .as_array()
        .unwrap_or_else(|| panic!("{answer}"));
    assert!(
        items
            .iter()
            .any(|item| item["name"] == json!("app.Derived")),
        "{answer}"
    );
    assert!(
        !answer.to_string().contains("each can hold a subtype"),
        "{answer}"
    );
}

const EXCLUDED_TEMPLATES: &str = "[workspace]\nname = \"rename\"\n\
    [workspace.sources]\ninclude_paths = [\".\"]\nexclude = [\"**/templates\"]\n";

fn workspace_with_templates(config: &str) -> Workspace {
    Workspace::configured(
        config,
        &[
            ("app/Base.cls", BASE),
            ("app/Derived.cls", DERIVED),
            ("app/IRunner.cls", RUNNER),
            ("app/Impl.cls", IMPL),
            ("app/OtherImpl.cls", OTHER_IMPL),
            ("caller.p", CALLER),
        ],
    )
}

#[test]
fn an_excluded_unreadable_class_file_does_not_block_a_public_method_rename() {
    let ws = workspace_with_templates(EXCLUDED_TEMPLATES);
    std::fs::create_dir_all(ws.path("templates")).unwrap();
    std::fs::write(
        ws.path("templates/Broken.cls"),
        synthetic_encrypted_bytes(0x0fed_cba9_8765_4321),
    )
    .unwrap();
    let caller = ws.path("caller.p");
    let mut session = Session::start(&ws.root);
    session.open(&caller, CALLER);
    let files = renamed(&mut session, &caller, CALLER, "Run()", 0, "Go");
    assert!(files[&ws.path("app/Base.cls")].contains("METHOD PUBLIC VOID Go():"));
}

#[test]
fn an_unreadable_class_file_is_skipped_by_a_public_method_rename_and_is_named() {
    let ws = workspace_with_templates(CONFIG);
    std::fs::create_dir_all(ws.path("templates")).unwrap();
    std::fs::write(
        ws.path("templates/Broken.cls"),
        synthetic_encrypted_bytes(0x0fed_cba9_8765_4321),
    )
    .unwrap();
    let caller = ws.path("caller.p");
    let mut session = Session::start(&ws.root);
    session.open(&caller, CALLER);
    let (answer, logged, _) = rename_with_messages(&mut session, &caller, CALLER, "Run()", 0, "Go");
    let mut files = BTreeMap::new();
    apply(&answer, &mut files);
    assert!(files[&ws.path("app/Base.cls")].contains("METHOD PUBLIC VOID Go():"));
    assert!(
        logged.iter().any(|line| line
            .replace('\\', "/")
            .contains("templates/Broken.cls: could not be analysed (encrypted)")),
        "{logged:?}"
    );
}

/// A member rename in a workspace that calls `unsubscribe` and reflects on
/// classes, with the last line of `dyn.p` as given: the answer and the
/// workspace, which the edit reads.
fn member_rename_beside(last: &str) -> (Value, Vec<String>, Workspace) {
    let dynamic = format!(
        "DEFINE VARIABLE cName AS CHARACTER NO-UNDO.\n\
         DEFINE VARIABLE oCls AS Progress.Lang.Class NO-UNDO.\n\
         DEFINE VARIABLE oDot AS app.Base NO-UNDO.\n\
         oCls = Progress.Lang.Class:GetClass(cName).\n\
         {last}\n"
    );
    let ws = classes();
    std::fs::write(ws.path("dyn.p"), dynamic).unwrap();
    let caller = ws.path("caller.p");
    let mut session = Session::start(&ws.root);
    session.open(&caller, CALLER);
    let (answer, _, shown) = rename_with_messages(&mut session, &caller, CALLER, "Run()", 0, "Go");
    (answer, shown, ws)
}

#[test]
fn a_computed_call_that_can_reach_a_member_warns_its_rename() {
    // A class event's Unsubscribe takes one or two arguments, and GetClass
    // gives a class, not a member.
    let (answer, shown, _ws) = member_rename_beside("oDot:Unsubscribe(cName, cName, cName).");
    apply(&answer, &mut BTreeMap::new());
    assert_eq!(run_time_warning(&shown), None);
    // The same call with two arguments can be a class event's, a reflection
    // call reaches a member by a name, and so does `DYNAMIC-INVOKE`.
    for call in [
        "oDot:Unsubscribe(cName, cName).",
        "oCls:GetMethod(cName).",
        "DYNAMIC-INVOKE(oDot, cName).",
    ] {
        let (answer, shown, _ws) = member_rename_beside(call);
        apply(&answer, &mut BTreeMap::new());
        let warning = run_time_warning(&shown).unwrap_or_else(|| panic!("{call}: {shown:?}"));
        assert!(
            warning.contains("1 call(s)") && warning.contains("dyn.p:5"),
            "{call}: {warning}"
        );
    }
    // A string that is the name is a spelling that the rename does not edit.
    let (answer, shown, _ws) = member_rename_beside("DYNAMIC-INVOKE(oDot, \"Run\").");
    apply(&answer, &mut BTreeMap::new());
    let warning = run_time_warning(&shown).unwrap_or_else(|| panic!("{shown:?}"));
    assert!(
        warning.contains("1 string(s)") && warning.contains("dyn.p:5: a string holds `Run`"),
        "{warning}"
    );
}

#[test]
fn a_unit_that_reads_an_encrypted_include_is_skipped_with_its_names_that_do_not_resolve() {
    // `oOther` is declared in the encrypted include, so its call of `Run`
    // does not resolve. oxabl cannot read that text: the unit is skipped.
    let user = "DEFINE VARIABLE oBase AS CLASS app.Base NO-UNDO.\n\
        {secret.i}\n\
        oBase = NEW app.Base().\n\
        oBase:Run().\n\
        oOther:Run().\n";
    let ws = classes();
    std::fs::write(ws.path("user.p"), user).unwrap();
    std::fs::write(
        ws.path("secret.i"),
        synthetic_encrypted_bytes(0x0bad_cafe_dead_beef),
    )
    .unwrap();
    let caller = ws.path("caller.p");
    let mut session = Session::start(&ws.root);
    session.open(&caller, CALLER);
    let (answer, logged, _) = rename_with_messages(&mut session, &caller, CALLER, "Run()", 0, "Go");
    let mut files = BTreeMap::new();
    apply(&answer, &mut files);
    assert!(
        files[&ws.path("user.p")].contains("oBase:Go()."),
        "{files:?}"
    );
    assert!(
        logged
            .iter()
            .any(|line| line.contains("user.p: include `secret.i` could not be read")),
        "{logged:?}"
    );

    // With an include that oxabl reads, the name that does not resolve is a
    // doubt about text that it read.
    std::fs::write(ws.path("secret.i"), "MESSAGE \"plain\".\n").unwrap();
    let mut session = Session::start(&ws.root);
    session.open(&caller, CALLER);
    let message = refused(&mut session, &caller, CALLER, "Run()", 0, "Go");
    assert!(message.contains("did not resolve"), "{message}");
}

#[test]
fn a_method_that_implements_an_interface_is_renamed_in_each_implementation() {
    let ws = classes();
    let caller = ws.path("caller.p");
    let mut session = Session::start(&ws.root);
    session.open(&caller, CALLER);
    let files = renamed(&mut session, &caller, CALLER, "Execute()", 0, "Perform");
    for (name, needle) in [
        ("app/IRunner.cls", "Perform()."),
        ("app/Impl.cls", "VOID Perform():"),
        ("app/OtherImpl.cls", "VOID Perform():"),
    ] {
        assert!(files[&ws.path(name)].contains(needle), "{name}: {files:?}");
    }
    assert!(files[&caller].contains("oRun:Perform()."));
    assert!(
        files.values().all(|text| !text.contains("Execute")),
        "{files:?}"
    );
}

#[test]
fn each_overload_of_a_method_is_renamed_with_the_name() {
    let ws = classes();
    let caller = ws.path("caller.p");
    let mut session = Session::start(&ws.root);
    session.open(&caller, CALLER);
    let files = renamed(&mut session, &caller, CALLER, "Halt()", 0, "Cease");
    assert_eq!(files[&ws.path("app/Base.cls")].matches("Cease").count(), 2);
    assert_eq!(files[&caller].matches(":Cease(").count(), 2);
    assert!(
        files.values().all(|text| !text.contains("Halt")),
        "{files:?}"
    );
}

#[test]
fn a_member_name_that_a_class_of_the_hierarchy_has_is_refused() {
    let ws = classes();
    let derived = ws.path("app/Derived.cls");
    let mut session = Session::start(&ws.root);
    session.open(&derived, DERIVED);
    let message = refused(&mut session, &derived, DERIVED, "Run()", 0, "Halt");
    assert!(message.contains("already a member"), "{message}");
}

#[test]
fn a_method_of_progress_lang_object_is_refused() {
    let class = "CLASS app.Named:\n\
        \x20   METHOD PUBLIC OVERRIDE CHARACTER ToString():\n\
        \x20       RETURN \"n\".\n\
        \x20   END METHOD.\n\
        END CLASS.\n";
    let ws = Workspace::new(&[("app/Named.cls", class)]);
    let file = ws.path("app/Named.cls");
    let mut session = Session::start(&ws.root);
    session.open(&file, class);
    let message = refused(&mut session, &file, class, "ToString()", 0, "Describe");
    assert!(message.contains("Progress.Lang.Object"), "{message}");
}

#[test]
fn a_subclass_that_oxabl_cannot_resolve_makes_a_member_rename_refuse() {
    let broken = "CLASS app.Broken INHERITS app.Missing:\n\
        \x20   METHOD PUBLIC VOID Other():\n\
        \x20   END METHOD.\n\
        END CLASS.\n";
    let ws = Workspace::new(&[
        ("app/Base.cls", BASE),
        ("app/Derived.cls", DERIVED),
        ("app/Broken.cls", broken),
        ("caller.p", CALLER),
    ]);
    let caller = ws.path("caller.p");
    let mut session = Session::start(&ws.root);
    session.open(&caller, CALLER);
    let message = refused(&mut session, &caller, CALLER, "Run()", 0, "Go");
    assert!(
        message.contains("did not resolve") || message.contains("Missing"),
        "{message}"
    );
}

const PROP_IFACE: &str = "INTERFACE app.IHolder:\n\
    \x20   DEFINE PUBLIC PROPERTY Label AS CHARACTER NO-UNDO GET. SET.\n\
    END INTERFACE.\n";
const PROP_IMPL: &str = "CLASS app.Holder IMPLEMENTS app.IHolder:\n\
    \x20   DEFINE PUBLIC PROPERTY Label AS CHARACTER NO-UNDO GET. SET.\n\
    END CLASS.\n";
const PROP_USER: &str = "DEFINE VARIABLE oHolder AS CLASS app.IHolder NO-UNDO.\n\
    oHolder = NEW app.Holder().\n\
    oHolder:Label = \"x\".\n\
    MESSAGE oHolder:Label.\n";
const PLAIN: &str = "CLASS app.Plain:\n\
    \x20   DEFINE PUBLIC PROPERTY Size AS INTEGER NO-UNDO GET. SET.\n\
    \x20   METHOD PUBLIC VOID Grow():\n\
    \x20       THIS-OBJECT:Size = THIS-OBJECT:Size + 1.\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

#[test]
fn a_property_is_renamed_with_the_property_it_implements() {
    let ws = Workspace::new(&[
        ("app/IHolder.cls", PROP_IFACE),
        ("app/Holder.cls", PROP_IMPL),
        ("user.p", PROP_USER),
        ("app/Plain.cls", PLAIN),
    ]);
    let user = ws.path("user.p");
    let mut session = Session::start(&ws.root);
    session.open(&user, PROP_USER);
    let files = renamed(&mut session, &user, PROP_USER, "Label =", 0, "Caption");
    assert!(files[&ws.path("app/IHolder.cls")].contains("PROPERTY Caption AS"));
    assert!(files[&ws.path("app/Holder.cls")].contains("PROPERTY Caption AS"));
    assert_eq!(files[&user].matches(":Caption").count(), 2);
    assert!(
        files.values().all(|text| !text.contains("Label")),
        "{files:?}"
    );

    let plain = ws.path("app/Plain.cls");
    session.open(&plain, PLAIN);
    let files = renamed(&mut session, &plain, PLAIN, "Size AS", 0, "Girth");
    assert_eq!(files[&plain].matches("Girth").count(), 3, "{files:?}");
}

const SUBSTITUTED: &str = "DEFINE VARIABLE iCount AS INTEGER NO-UNDO.\n\
    &SCOPED-DEFINE target iCount\n\
    {&target} = 1.\n\
    iCount = iCount + 1.\n";

#[test]
fn a_use_that_a_preprocessor_name_writes_makes_the_rename_refuse() {
    let ws = Workspace::new(&[("s.p", SUBSTITUTED)]);
    let file = ws.path("s.p");
    let mut session = Session::start(&ws.root);
    session.open(&file, SUBSTITUTED);
    let message = refused(&mut session, &file, SUBSTITUTED, "iCount AS", 0, "iTotal");
    assert!(
        message.contains("writes") || message.contains("preprocessor"),
        "{message}"
    );
    assert_eq!(std::fs::read_to_string(&file).unwrap(), SUBSTITUTED);
}

/// Open `main` and refuse a rename of occurrence `occurrence` of `needle`:
/// the message of the refusal.
#[track_caller]
fn refused_in(
    files: &[(&str, &str)],
    main: &str,
    needle: &str,
    occurrence: usize,
    new_name: &str,
) -> String {
    let ws = Workspace::new(files);
    let file = ws.path(main);
    let text = files.iter().find(|(name, _)| *name == main).unwrap().1;
    let mut session = Session::start(&ws.root);
    session.open(&file, text);
    refused(&mut session, &file, text, needle, occurrence, new_name)
}

/// A refusal for the one reason under test: the message holds `reason` and no
/// other. A test that hides behind another reason (a default label, a name
/// that the unit writes) proves nothing about its own check.
#[track_caller]
fn refused_for(
    what: &str,
    files: &[(&str, &str)],
    main: &str,
    (needle, occurrence): (&str, usize),
    new_name: &str,
    reason: &str,
) {
    let message = refused_in(files, main, needle, occurrence, new_name);
    assert!(message.contains(reason), "{what}: {reason}: {message}");
    assert!(
        !message.contains("; "),
        "{what}: more than one reason: {message}"
    );
}

const FIELD_AND_VARIABLE: &str = "DEFINE TEMP-TABLE tt NO-UNDO FIELD custName AS CHARACTER.\n\
    DEFINE VARIABLE cX AS CHARACTER NO-UNDO.\n\
    CREATE tt.\n\
    custName = \"f\".\n\
    cX = \"v\".\n\
    FOR EACH tt:\n\
    \x20   MESSAGE custName cX.\n\
    END.\n";

#[test]
fn a_new_name_that_a_temp_table_field_has_is_refused() {
    let message = refused_in(
        &[("a.p", FIELD_AND_VARIABLE)],
        "a.p",
        "cX AS",
        0,
        "custName",
    );
    assert!(message.contains("is written in"), "{message}");
    // The temp-table is in an include.
    let message = refused_in(
        &[
            (
                "tt.i",
                "DEFINE TEMP-TABLE tt NO-UNDO FIELD custName AS CHARACTER.\n",
            ),
            (
                "a.p",
                "{tt.i}\nDEFINE VARIABLE cX AS CHARACTER NO-UNDO.\nCREATE tt.\ncX = \"v\".\n\
                 FOR EACH tt:\n    MESSAGE custName cX.\nEND.\n",
            ),
        ],
        "a.p",
        "cX AS",
        0,
        "custName",
    );
    assert!(message.contains("is written in"), "{message}");
    // A free name goes through.
    let ws = Workspace::new(&[("a.p", FIELD_AND_VARIABLE)]);
    let file = ws.path("a.p");
    let mut session = Session::start(&ws.root);
    session.open(&file, FIELD_AND_VARIABLE);
    let files = renamed(
        &mut session,
        &file,
        FIELD_AND_VARIABLE,
        "cX AS",
        0,
        "cValue",
    );
    assert_eq!(files[&file].matches("cValue").count(), 3);
}

#[test]
fn a_new_name_that_a_superclass_member_has_is_refused() {
    let a =
        "CLASS A:\n    DEFINE PUBLIC PROPERTY amount AS INTEGER NO-UNDO GET. SET.\nEND CLASS.\n";
    let b = "CLASS B INHERITS A:\n\
        \x20   METHOD PUBLIC VOID run1():\n\
        \x20       DEFINE VARIABLE cnt AS INTEGER NO-UNDO.\n\
        \x20       cnt = 1.\n\
        \x20       amount = 2.\n\
        \x20       MESSAGE cnt amount.\n\
        \x20   END METHOD.\n\
        END CLASS.\n";
    let message = refused_in(
        &[("A.cls", a), ("B.cls", b)],
        "B.cls",
        "cnt AS",
        0,
        "amount",
    );
    assert!(message.contains("is written in"), "{message}");
}

#[test]
fn a_new_field_name_that_abbreviates_another_field_is_refused() {
    let text = "DEFINE TEMP-TABLE tt NO-UNDO FIELD custNumber AS INTEGER FIELD code AS CHARACTER.\n\
        CREATE tt.\n\
        tt.custN = 5.\n\
        tt.code = \"a\".\n\
        MESSAGE tt.custN tt.code.\n";
    let message = refused_in(&[("a.p", text)], "a.p", "code AS", 0, "custN");
    assert!(message.contains("is written in"), "{message}");
    // A name that is a prefix of a field of the same table is refused even
    // when no use writes it yet.
    let plain = "DEFINE TEMP-TABLE tt NO-UNDO FIELD custNumber AS INTEGER FIELD code AS CHARACTER.\n\
        CREATE tt.\n\
        tt.code = \"a\".\n";
    let message = refused_in(&[("a.p", plain)], "a.p", "code AS", 0, "custN");
    assert!(message.contains("abbreviation"), "{message}");
}

#[test]
fn a_new_routine_name_that_a_run_or_a_program_already_has_is_refused() {
    let a = "PROCEDURE doWork:\n    MESSAGE \"w\".\nEND PROCEDURE.\nRUN doWork.\nRUN helper.\n";
    let message = refused_in(
        &[("a.p", a), ("helper.p", "MESSAGE \"external helper\".\n")],
        "a.p",
        "doWork:",
        0,
        "helper",
    );
    assert!(message.contains("is written in"), "{message}");
    // No run of it in the unit, but a program of that name is on the path.
    let b = "PROCEDURE doWork:\n    MESSAGE \"w\".\nEND PROCEDURE.\nRUN doWork.\n";
    let message = refused_in(
        &[("b.p", b), ("helper.p", "MESSAGE \"external helper\".\n")],
        "b.p",
        "doWork:",
        0,
        "helper",
    );
    assert!(message.contains("is the name of a program"), "{message}");
}

#[test]
fn a_use_in_a_branch_that_is_not_compiled_makes_the_rename_refuse() {
    // The variable has a label and `MESSAGE` shows none: the branch is the
    // one reason to refuse.
    let text = "&GLOBAL-DEFINE DEBUG NO\n\
        DEFINE VARIABLE iCount AS INTEGER NO-UNDO LABEL \"I\".\n\
        iCount = 1.\n\
        &IF \"{&DEBUG}\" = \"YES\" &THEN\n\
        MESSAGE iCount.\n\
        &ENDIF\n\
        MESSAGE iCount.\n";
    refused_for(
        "in the unit",
        &[("a.p", text)],
        "a.p",
        ("iCount AS", 0),
        "nTotal",
        "does not compile",
    );
    // The same name in the branch of an include.
    refused_for(
        "in an include",
        &[
            (
                "d.i",
                "&IF \"{&DEBUG}\" = \"YES\" &THEN\nMESSAGE iCount.\n&ENDIF\n",
            ),
            (
                "b.p",
                "&GLOBAL-DEFINE DEBUG NO\nDEFINE VARIABLE iCount AS INTEGER NO-UNDO LABEL \"I\".\n\
                 iCount = 1.\n{d.i}\n",
            ),
        ],
        "b.p",
        ("iCount AS", 0),
        "nTotal",
        "does not compile",
    );
}

#[test]
fn a_preprocessor_definition_that_holds_the_name_makes_the_rename_refuse() {
    for define in ["&GLOBAL-DEFINE", "&SCOPED-DEFINE"] {
        let text = format!(
            "DEFINE VARIABLE iCount AS INTEGER NO-UNDO.\n\
             {define} SHOW MESSAGE iCount.\niCount = 2.\n"
        );
        let message = refused_in(&[("a.p", &text)], "a.p", "iCount AS", 0, "nTotal");
        assert!(
            message.contains("preprocessor definition"),
            "{define}: {message}"
        );
    }
    // A body that goes on over lines.
    let text = "DEFINE VARIABLE iCount AS INTEGER NO-UNDO.\n\
        &SCOPED-DEFINE SHOW MESSAGE ~\n    iCount.\niCount = 2.\n";
    let message = refused_in(&[("a.p", text)], "a.p", "iCount AS", 0, "nTotal");
    assert!(message.contains("preprocessor definition"), "{message}");
}

#[test]
fn a_like_that_names_the_variable_makes_the_rename_refuse() {
    let text = "DEFINE VARIABLE iCount AS INTEGER NO-UNDO.\n\
        DEFINE VARIABLE iOther LIKE iCount NO-UNDO.\n\
        iOther = iCount.\n";
    let message = refused_in(&[("a.p", text)], "a.p", "iCount AS", 0, "nTotal");
    assert!(message.contains("LIKE"), "{message}");
}

const FORWARD: &str = "FUNCTION calcIt RETURNS INTEGER (INPUT p AS INTEGER) FORWARD.\n\
    MESSAGE calcIt(1).\n\
    FUNCTION calcIt RETURNS INTEGER (INPUT p AS INTEGER):\n\
    \x20   RETURN p + 1.\n\
    END FUNCTION.\n";

#[test]
fn a_function_prototype_is_renamed_with_the_function() {
    let ws = Workspace::new(&[("a.p", FORWARD)]);
    let file = ws.path("a.p");
    let mut session = Session::start(&ws.root);
    session.open(&file, FORWARD);
    // From the implementation, from the call and from the prototype.
    for occurrence in 0..3 {
        let files = renamed(
            &mut session,
            &file,
            FORWARD,
            "calcIt",
            occurrence,
            "calcThat",
        );
        let text = &files[&file];
        assert_eq!(text.matches("calcThat").count(), 3, "{occurrence}: {text}");
        assert!(!text.contains("calcIt"), "{occurrence}: {text}");
    }
}

const TT: &str = "DEFINE TEMP-TABLE tt NO-UNDO FIELD custName AS CHARACTER LABEL \"C\".\n";

#[test]
fn an_abbreviated_use_of_a_field_makes_the_rename_refuse() {
    // The field has a label and nothing shows it, so the abbreviation is the
    // one reason to refuse.
    let tt2 = "DEFINE TEMP-TABLE tt2 NO-UNDO FIELD cust AS CHARACTER LABEL \"D\".\n";
    for (what, body) in [
        ("qualified", "CREATE tt.\ntt.custNa = \"x\".\n"),
        (
            "unqualified in FOR EACH",
            "CREATE tt.\nFOR EACH tt:\n    MESSAGE custNa.\nEND.\n",
        ),
        // The first statement of a block body follows a colon.
        (
            "first statement of FOR EACH",
            "CREATE tt.\nFOR EACH tt:\n    custNa = \"x\".\nEND.\n",
        ),
        (
            "first statement of DO",
            "CREATE tt.\nDO:\n    tt.custNa = \"x\".\nEND.\n",
        ),
        (
            "first statement of THEN DO",
            "CREATE tt.\nIF TRUE THEN DO:\n    custNa = \"x\".\nEND.\n",
        ),
        // Another table has a field of the spelling.
        (
            "a field of another table",
            &format!("{tt2}CREATE tt.\ntt.cust = \"x\".\n"),
        ),
        // A variable of the spelling that is in scope: `tt.cust` is no use of it.
        (
            "a variable in scope",
            "DEFINE VARIABLE cust AS CHARACTER NO-UNDO.\nCREATE tt.\ntt.cust = \"x\".\n",
        ),
        // A variable of the spelling in another scope.
        (
            "a variable in another procedure",
            "PROCEDURE p:\n    DEFINE VARIABLE cust AS CHARACTER NO-UNDO.\n    cust = \"v\".\nEND PROCEDURE.\n\
             CREATE tt.\ntt.cust = \"x\".\n",
        ),
    ] {
        let text = format!("{TT}{body}");
        refused_for(
            what,
            &[("a.p", &text)],
            "a.p",
            ("custName AS", 0),
            "clientName",
            "abbreviation",
        );
    }
    // A field of another table that nothing writes as an abbreviation: the
    // declaration of `cust` is no use of `custName`.
    let text = format!("{TT}{tt2}CREATE tt.\nMESSAGE tt.custName.\n");
    let ws = Workspace::new(&[("a.p", &text)]);
    let file = ws.path("a.p");
    let mut session = Session::start(&ws.root);
    session.open(&file, &text);
    let files = renamed(&mut session, &file, &text, "custName AS", 0, "clientName");
    assert_eq!(files[&file].matches("clientName").count(), 2, "{files:?}");
    // A declared name that is no abbreviation: the rename goes through.
    let text = format!(
        "{TT}DEFINE VARIABLE cust AS CHARACTER NO-UNDO.\ncust = \"v\".\nMESSAGE cust tt.custName.\n"
    );
    let ws = Workspace::new(&[("a.p", &text)]);
    let file = ws.path("a.p");
    let mut session = Session::start(&ws.root);
    session.open(&file, &text);
    let files = renamed(&mut session, &file, &text, "custName AS", 0, "clientName");
    assert_eq!(files[&file].matches("clientName").count(), 2, "{files:?}");
}

#[test]
fn a_statement_that_matches_fields_by_name_makes_the_rename_of_a_field_refuse() {
    let t2 = "DEFINE TEMP-TABLE t2 NO-UNDO FIELD custName AS CHARACTER LABEL \"C\".\n";
    for (what, body) in [
        ("BUFFER-COPY", "BUFFER-COPY tt TO t2.\n"),
        (
            "BUFFER-COMPARE",
            "BUFFER-COMPARE tt TO t2 SAVE RESULT IN cR.\n",
        ),
        (
            "a method",
            "DEFINE VARIABLE hB AS HANDLE NO-UNDO.\nDEFINE VARIABLE hC AS HANDLE NO-UNDO.\n\
             hB:BUFFER-COPY(hC).\n",
        ),
    ] {
        let text = format!(
            "{TT}{t2}DEFINE VARIABLE cR AS CHARACTER NO-UNDO.\nCREATE tt.\n{body}MESSAGE t2.custName.\n"
        );
        refused_for(
            what,
            &[("a.p", &text)],
            "a.p",
            ("custName AS", 0),
            "clientName",
            "matches fields by name",
        );
    }
    // The rename of the table itself does not depend on the field names.
    let text = format!("{TT}{t2}CREATE tt.\nBUFFER-COPY tt TO t2.\nMESSAGE t2.custName.\n");
    let ws = Workspace::new(&[("a.p", &text)]);
    let file = ws.path("a.p");
    let mut session = Session::start(&ws.root);
    session.open(&file, &text);
    let files = renamed(&mut session, &file, &text, "tt NO-UNDO", 0, "ttMain");
    assert!(
        files[&file].contains("BUFFER-COPY ttMain TO t2"),
        "{files:?}"
    );
}

#[test]
fn a_buffer_argument_of_a_run_makes_the_rename_of_the_temp_table_refuse() {
    let a = format!("{TT}DEFINE BUFFER bt FOR tt.\nCREATE tt.\nRUN b.p (BUFFER bt).\n");
    let b = format!("{TT}DEFINE PARAMETER BUFFER bt FOR tt.\nMESSAGE bt.custName.\n");
    for (needle, new_name) in [("custName AS", "clientName"), ("tt NO-UNDO", "ttMain")] {
        refused_for(
            needle,
            &[("a.p", &a), ("b.p", &b)],
            "a.p",
            (needle, 0),
            new_name,
            "leaves the unit",
        );
    }
}

#[test]
fn an_include_that_another_unit_binds_to_another_declaration_makes_the_rename_refuse() {
    let a = "DEFINE VARIABLE iCount AS INTEGER NO-UNDO.\n{x.i}\nMESSAGE iCount.\n";
    let b = "DEFINE VARIABLE iCount AS INTEGER NO-UNDO.\n{x.i}\nDISPLAY iCount.\n";
    let message = refused_in(
        &[("x.i", "iCount = iCount + 1.\n"), ("a.p", a), ("b.p", b)],
        "a.p",
        "iCount AS",
        0,
        "nTotal",
    );
    assert!(message.contains("another declaration"), "{message}");
    assert!(message.contains("b.p"), "{message}");
    // An include whose name is the same declaration in each unit (a shared
    // include with the declaration) is renamed.
    let d = "DEFINE VARIABLE iCount AS INTEGER NO-UNDO.\niCount = 1.\n";
    let ws = Workspace::new(&[
        ("d.i", d),
        ("a.p", "{d.i}\nMESSAGE iCount.\n"),
        ("b.p", "{d.i}\nMESSAGE iCount.\n"),
    ]);
    let file = ws.path("a.p");
    let mut session = Session::start(&ws.root);
    session.open(&file, "{d.i}\nMESSAGE iCount.\n");
    let files = renamed(
        &mut session,
        &file,
        "{d.i}\nMESSAGE iCount.\n",
        "iCount.",
        0,
        "nTotal",
    );
    assert!(files.contains_key(&ws.path("d.i")), "{files:?}");
}

#[test]
fn a_super_procedure_in_the_workspace_makes_the_rename_of_a_routine_refuse() {
    let lib = "PROCEDURE doWork:\n    MESSAGE \"w\".\nEND PROCEDURE.\n";
    let main = "DEFINE VARIABLE hLib AS HANDLE NO-UNDO.\n\
        RUN lib.p PERSISTENT SET hLib.\n\
        SESSION:ADD-SUPER-PROCEDURE(hLib).\n\
        RUN doWork.\n";
    let message = refused_in(
        &[("lib.p", lib), ("main.p", main)],
        "lib.p",
        "doWork:",
        0,
        "doTask",
    );
    assert!(message.contains("super procedure"), "{message}");
    // A routine that no `RUN` of the workspace names without a declaration
    // is renamed.
    let lib = "PROCEDURE doWork:\n    MESSAGE \"w\".\nEND PROCEDURE.\n\
        PROCEDURE other:\n    MESSAGE \"o\".\nEND PROCEDURE.\n";
    let ws = Workspace::new(&[("lib.p", lib), ("main.p", main)]);
    let path = ws.path("lib.p");
    let mut session = Session::start(&ws.root);
    session.open(&path, lib);
    let files = renamed(&mut session, &path, lib, "other:", 0, "another");
    assert!(files[&path].contains("PROCEDURE another:"), "{files:?}");
}

#[test]
fn an_event_name_in_another_file_warns_the_rename_of_a_routine() {
    let a = "PROCEDURE onSaved:\n    MESSAGE \"saved\".\nEND PROCEDURE.\n";
    let subscribe = "SUBSCRIBE PROCEDURE h TO \"onSaved\" ANYWHERE.\n";
    let head = "DEFINE INPUT PARAMETER h AS HANDLE NO-UNDO.\n";
    // The statement alone and as the first statement of each kind of block
    // body: a block's colon is not the colon of a method call.
    for (what, body) in [
        ("SUBSCRIBE", subscribe.to_string()),
        ("PUBLISH", "PUBLISH \"onSaved\".\n".to_string()),
        (
            "DO",
            format!("IF VALID-HANDLE(h) THEN DO:\n  {subscribe}END.\n"),
        ),
        (
            "FOR EACH",
            format!("FOR EACH customer:\n  {subscribe}END.\n"),
        ),
        (
            "PROCEDURE",
            format!("PROCEDURE p:\n  {subscribe}END PROCEDURE.\n"),
        ),
    ] {
        let b = format!("{head}{body}");
        let edited = warned_in(
            &[("a.p", a), ("b.p", &b)],
            "a.p",
            ("onSaved:", 0),
            "onStored",
            &["b.p:", "a string holds `onSaved`"],
        );
        assert_eq!(edited.len(), 1, "{what}: {edited:?}");
    }
    // Another event name gives no warning.
    let b = "PUBLISH \"somethingElse\".\n";
    let ws = Workspace::new(&[("a.p", a), ("b.p", b)]);
    let path = ws.path("a.p");
    let mut session = Session::start(&ws.root);
    session.open(&path, a);
    let files = renamed(&mut session, &path, a, "onSaved:", 0, "onStored");
    assert!(files[&path].contains("PROCEDURE onStored:"), "{files:?}");
}

#[test]
fn an_event_statement_with_a_computed_name_warns_the_rename_of_a_routine() {
    // `RUN-PROCEDURE cProc` names the routine with an expression, which is no
    // name: any routine of a program whose handle another program holds.
    let a = "PROCEDURE onSaved:\n    MESSAGE \"saved\".\nEND PROCEDURE.\n\
        RUN b.p (INPUT THIS-PROCEDURE).\n";
    let head = "DEFINE INPUT PARAMETER h AS HANDLE NO-UNDO.\n\
        DEFINE VARIABLE cProc AS CHARACTER NO-UNDO.\n\
        cProc = SESSION:PARAMETER.\n";
    let computed = "SUBSCRIBE PROCEDURE h TO \"evt\" ANYWHERE RUN-PROCEDURE cProc.\n";
    for (what, body) in [
        ("plain", computed.to_string()),
        (
            "DO",
            format!("IF VALID-HANDLE(h) THEN DO:\n  {computed}END.\n"),
        ),
        (
            "FOR EACH",
            format!("FOR EACH customer:\n  {computed}END.\n"),
        ),
        (
            "VALUE",
            "SUBSCRIBE PROCEDURE h TO VALUE(cProc) ANYWHERE.\n".to_string(),
        ),
        (
            "VALUE in a block",
            "IF VALID-HANDLE(h) THEN DO:\n  SUBSCRIBE PROCEDURE h TO VALUE(cProc) ANYWHERE.\nEND.\n"
                .to_string(),
        ),
    ] {
        let b = format!("{head}{body}");
        let edited = warned_in(
            &[("a.p", a), ("b.p", &b)],
            "a.p",
            ("onSaved:", 0),
            "onStored",
            &["b.p:"],
        );
        assert!(
            edited.values().any(|text| text.contains("PROCEDURE onStored:")),
            "{what}: {edited:?}"
        );
    }
    // A subscription with no computed name is renamed.
    let a = "PROCEDURE onSaved:\n    MESSAGE \"saved\".\nEND PROCEDURE.\n";
    let b = format!("{head}SUBSCRIBE PROCEDURE h TO \"evt\" ANYWHERE.\n");
    let ws = Workspace::new(&[("a.p", a), ("b.p", &b)]);
    let path = ws.path("a.p");
    let mut session = Session::start(&ws.root);
    session.open(&path, a);
    let files = renamed(&mut session, &path, a, "onSaved:", 0, "onStored");
    assert!(files[&path].contains("PROCEDURE onStored:"), "{files:?}");
}

#[test]
fn a_string_that_names_the_routine_in_another_file_warns_its_rename() {
    let a = "PROCEDURE onEnd:\n    MESSAGE \"end\".\nEND PROCEDURE.\n";
    for (what, b) in [
        (
            "SET-CALLBACK",
            "hQ:SET-CALLBACK(\"OFF-END\", \"onEnd\", hA).\n",
        ),
        (
            "SET-CALLBACK-PROCEDURE",
            "hQ:SET-CALLBACK-PROCEDURE(\"OFF-END\", \"onEnd\", hA).\n",
        ),
        (
            "EVENT-PROCEDURE",
            "RUN c.p ASYNCHRONOUS EVENT-PROCEDURE \"onEnd\" IN hA.\n",
        ),
        (
            "SET-READ-RESPONSE-PROCEDURE",
            "hS:SET-READ-RESPONSE-PROCEDURE(\"onEnd\", hA).\n",
        ),
        (
            "INTERNAL-ENTRIES",
            "MESSAGE CAN-DO(hA:INTERNAL-ENTRIES, \"onEnd\").\n",
        ),
        (
            "a list of names",
            "hQ:SET-CALLBACK-PROCEDURE(\"OFF-END\", \"first,onEnd\", hA).\n",
        ),
    ] {
        let b = format!(
            "DEFINE INPUT PARAMETER hA AS HANDLE NO-UNDO.\n\
             DEFINE VARIABLE hQ AS HANDLE NO-UNDO.\nDEFINE VARIABLE hS AS HANDLE NO-UNDO.\n{b}"
        );
        let edited = warned_in(
            &[("a.p", a), ("b.p", &b)],
            "a.p",
            ("onEnd:", 0),
            "onStop",
            &["b.p:4: a string holds `onEnd`"],
        );
        assert_eq!(edited.len(), 1, "{what}: {edited:?}");
    }
}

#[test]
fn a_new_routine_name_that_a_string_of_the_workspace_has_is_warned_of() {
    // A later `PUBLISH "helper"` would run the renamed routine.
    let a = "PROCEDURE doWork:\n    MESSAGE \"w\".\nEND PROCEDURE.\nRUN doWork.\n";
    for b in [
        "SUBSCRIBE TO \"helper\" ANYWHERE.\n",
        "hQ:SET-CALLBACK(\"OFF-END\", \"helper\", hA).\n",
    ] {
        warned_in(
            &[("a.p", a), ("b.p", b)],
            "a.p",
            ("doWork:", 0),
            "helper",
            &["b.p:1: a string holds the new name `helper`"],
        );
    }
}

#[test]
fn a_temp_table_that_leaves_the_unit_makes_the_rename_of_it_and_its_fields_refuse() {
    let forms = [
        (
            "TABLE-HANDLE",
            "DEFINE TEMP-TABLE tt NO-UNDO FIELD custName AS CHARACTER.\n\
             DEFINE VARIABLE hT AS HANDLE NO-UNDO.\n\
             hT = TEMP-TABLE tt:HANDLE.\n\
             RUN b.p (INPUT TABLE-HANDLE hT).\n",
        ),
        (
            "TABLE",
            "DEFINE TEMP-TABLE tt NO-UNDO FIELD custName AS CHARACTER.\n\
             RUN b.p (INPUT TABLE tt).\n",
        ),
        (
            "DATASET",
            "DEFINE TEMP-TABLE tt NO-UNDO FIELD custName AS CHARACTER.\n\
             DEFINE DATASET ds FOR tt.\n\
             RUN b.p (INPUT DATASET ds).\n",
        ),
        (
            "WRITE-JSON",
            "DEFINE TEMP-TABLE tt NO-UNDO FIELD custName AS CHARACTER.\n\
             TEMP-TABLE tt:WRITE-JSON(\"FILE\", \"out.json\").\n",
        ),
        (
            "BUFFER-FIELD",
            "DEFINE TEMP-TABLE tt NO-UNDO FIELD custName AS CHARACTER.\n\
             DEFINE VARIABLE hB AS HANDLE NO-UNDO.\n\
             hB = BUFFER tt:HANDLE.\n\
             MESSAGE hB:BUFFER-FIELD(1):NAME.\n",
        ),
    ];
    for (what, text) in forms {
        let b = "MESSAGE \"b\".\n";
        let message = refused_in(
            &[("a.p", text), ("b.p", b)],
            "a.p",
            "custName AS",
            0,
            "clientName",
        );
        assert!(message.contains("leaves"), "{what} field: {message}");
        let message = refused_in(&[("a.p", text), ("b.p", b)], "a.p", "tt NO-UNDO", 0, "tt2");
        assert!(message.contains("leaves"), "{what} table: {message}");
    }
}

#[test]
fn a_default_label_that_a_widget_or_a_frame_shows_makes_the_rename_refuse() {
    let declare = "DEFINE VARIABLE cName AS CHARACTER NO-UNDO.\ncName = \"x\".\n";
    for (what, use_it) in [
        ("DISPLAY", "DISPLAY cName.\n"),
        ("UPDATE", "UPDATE cName.\n"),
        ("SET", "SET cName.\n"),
        ("PROMPT-FOR", "PROMPT-FOR cName.\n"),
        ("ENABLE", "ENABLE cName.\n"),
        ("INSERT", "INSERT cName.\n"),
        ("DEFINE FRAME", "DEFINE FRAME f cName WITH 1 DOWN.\n"),
        ("FORM", "FORM cName WITH FRAME f.\n"),
        (
            "a browse",
            "DEFINE QUERY q FOR customer.\nDEFINE BROWSE b QUERY q DISPLAY cName WITH 5 DOWN.\n",
        ),
        ("a nested DISPLAY", "IF cName = \"y\" THEN DISPLAY cName.\n"),
        ("a block", "DO:\n    DISPLAY cName.\nEND.\n"),
        (
            "a read of :LABEL",
            "DEFINE VARIABLE hW AS HANDLE NO-UNDO.\nMESSAGE cName:LABEL.\n",
        ),
        ("a read of :COLUMN-LABEL", "MESSAGE cName:COLUMN-LABEL.\n"),
    ] {
        let text = format!("{declare}{use_it}");
        let message = refused_in(&[("a.p", &text)], "a.p", "cName AS", 0, "cTitle");
        assert!(message.contains("default label"), "{what}: {message}");
        assert!(message.contains("a.p:"), "{what}: {message}");
    }
    // An include that shows the variable, in a unit that declares it.
    let message = refused_in(
        &[
            ("show.i", "DISPLAY cName.\n"),
            ("a.p", &format!("{declare}{{show.i}}\n")),
        ],
        "a.p",
        "cName AS",
        0,
        "cTitle",
    );
    assert!(message.contains("show.i:1"), "{message}");
}

#[test]
fn a_temp_table_field_with_a_default_label_that_a_unit_shows_makes_the_rename_refuse() {
    let text = "DEFINE TEMP-TABLE tt NO-UNDO FIELD custName AS CHARACTER FIELD other AS INTEGER.\n\
        CREATE tt.\nFOR EACH tt:\n    DISPLAY tt.custName.\nEND.\n";
    let message = refused_in(&[("a.p", text)], "a.p", "custName AS", 0, "clientName");
    assert!(message.contains("default label"), "{message}");
    // The other field is not shown.
    let ws = Workspace::new(&[("a.p", text)]);
    let file = ws.path("a.p");
    let mut session = Session::start(&ws.root);
    session.open(&file, text);
    let files = renamed(&mut session, &file, text, "other AS", 0, "second");
    assert!(
        files[&file].contains("FIELD second AS INTEGER"),
        "{files:?}"
    );
}

#[test]
fn a_name_with_a_label_of_its_own_or_that_nothing_shows_is_renamed() {
    for declare in [
        "DEFINE VARIABLE cName AS CHARACTER NO-UNDO LABEL \"Name\".\n",
        "DEFINE VARIABLE cName AS CHARACTER NO-UNDO COLUMN-LABEL \"Nm\".\n",
        "DEFINE VARIABLE cOther AS CHARACTER NO-UNDO LABEL \"Other\".\n\
         DEFINE VARIABLE cName LIKE cOther NO-UNDO.\n",
    ] {
        let text = format!("{declare}cName = \"x\".\nDISPLAY cName.\nUPDATE cName.\n");
        let ws = Workspace::new(&[("a.p", &text)]);
        let file = ws.path("a.p");
        let mut session = Session::start(&ws.root);
        session.open(&file, &text);
        let files = renamed(&mut session, &file, &text, "cName", 0, "cTitle");
        let renamed_text = &files[&file];
        assert_eq!(
            renamed_text.matches("cTitle").count(),
            4,
            "{declare}: {renamed_text}"
        );
    }
    // A variable that no statement shows has no visible label.
    let text = "DEFINE VARIABLE cName AS CHARACTER NO-UNDO.\ncName = \"x\".\nMESSAGE cName.\n";
    let ws = Workspace::new(&[("a.p", text)]);
    let file = ws.path("a.p");
    let mut session = Session::start(&ws.root);
    session.open(&file, text);
    let files = renamed(&mut session, &file, text, "cName", 0, "cTitle");
    assert_eq!(files[&file].matches("cTitle").count(), 3);
}

#[test]
fn an_include_that_a_unit_expands_twice_makes_the_rename_refuse() {
    // The second expansion is in a procedure that declares its own `iCount`:
    // an edit of `x.i` would change which variable it writes.
    let a = "DEFINE VARIABLE iCount AS INTEGER NO-UNDO.\n{x.i}\n\
        PROCEDURE p:\n    DEFINE VARIABLE iCount AS INTEGER NO-UNDO.\n    {x.i}\n    MESSAGE iCount.\n\
        END PROCEDURE.\nMESSAGE iCount.\n";
    refused_for(
        "twice",
        &[("x.i", "iCount = iCount + 1.\n"), ("a.p", a)],
        "a.p",
        ("iCount AS", 0),
        "nTotal",
        "expanded 2 times",
    );
}

#[test]
fn an_include_that_a_unit_of_the_search_includes_beside_another_declaration_makes_the_rename_refuse()
 {
    // `inc.i` is in `B`, which inherits `amount`. `C` includes it too and
    // declares a variable of the name: no search of the rename analyses `C`.
    let a =
        "CLASS A:\n    DEFINE PUBLIC PROPERTY amount AS INTEGER NO-UNDO GET. SET.\nEND CLASS.\n";
    let b = "CLASS B INHERITS A:\n    METHOD PUBLIC VOID m():\n        {inc.i}\n    END METHOD.\nEND CLASS.\n";
    let c = "CLASS C:\n    METHOD PUBLIC VOID m():\n        DEFINE VARIABLE amount AS INTEGER NO-UNDO.\n\
        \x20       {inc.i}\n        MESSAGE amount.\n    END METHOD.\nEND CLASS.\n";
    refused_for(
        "C includes inc.i",
        &[
            ("A.cls", a),
            ("B.cls", b),
            ("C.cls", c),
            ("inc.i", "amount = amount + 1.\n"),
        ],
        "A.cls",
        ("amount AS", 0),
        "qty",
        "no search of this rename read",
    );
}

#[test]
fn an_include_in_a_branch_that_is_not_compiled_is_read_for_the_name() {
    let head = "DEFINE VARIABLE iCount AS INTEGER NO-UNDO.\niCount = 1.\nMESSAGE iCount.\n";
    let inactive = |include: &str| format!("&IF FALSE &THEN\n{include}\n&ENDIF\n{head}");
    // The include holds the name; the message names the include file.
    let a = inactive("{dbg.i}");
    let message = refused_in(
        &[("a.p", &a), ("dbg.i", "MESSAGE iCount.\n")],
        "a.p",
        "iCount AS",
        0,
        "nTotal",
    );
    assert!(message.contains("dbg.i"), "{message}");
    assert!(message.contains("does not compile"), "{message}");
    assert!(!message.contains("; "), "{message}");
    // An include of that include.
    refused_for(
        "nested",
        &[
            ("a.p", &a),
            ("dbg.i", "{inner.i}\n"),
            ("inner.i", "MESSAGE iCount.\n"),
        ],
        "a.p",
        ("iCount AS", 0),
        "nTotal",
        "inner.i",
    );
    // An include with arguments, and one that is in a branch of an include.
    refused_for(
        "arguments",
        &[
            ("a.p", &inactive("{dbg.i &x=1}")),
            ("dbg.i", "MESSAGE iCount.\n"),
        ],
        "a.p",
        ("iCount AS", 0),
        "nTotal",
        "dbg.i",
    );
    // A name that a value builds cannot be read.
    refused_for(
        "computed",
        &[("a.p", &inactive("{{&dir}/dbg.i}"))],
        "a.p",
        ("iCount AS", 0),
        "nTotal",
        "named by a preprocessor value",
    );
    // An include that does not hold the name is no reason.
    let ws = Workspace::new(&[("a.p", &a), ("dbg.i", "MESSAGE \"debug\".\n")]);
    let file = ws.path("a.p");
    let mut session = Session::start(&ws.root);
    session.open(&file, &a);
    let files = renamed(&mut session, &file, &a, "iCount AS", 0, "nTotal");
    assert_eq!(files[&file].matches("nTotal").count(), 3, "{files:?}");
}

#[test]
fn the_reason_for_a_branch_of_an_include_names_the_include_file() {
    let d = "&IF \"{&DEBUG}\" = \"YES\" &THEN\nMESSAGE iCount.\n&ENDIF\n";
    let b =
        "&GLOBAL-DEFINE DEBUG NO\nDEFINE VARIABLE iCount AS INTEGER NO-UNDO.\niCount = 1.\n{d.i}\n";
    let message = refused_in(&[("d.i", d), ("b.p", b)], "b.p", "iCount AS", 0, "nTotal");
    assert!(message.contains("a branch of d.i"), "{message}");
}

#[test]
fn a_whole_record_that_a_statement_shows_makes_the_rename_of_a_field_refuse() {
    let table = "DEFINE TEMP-TABLE tt NO-UNDO FIELD custName AS CHARACTER FIELD other AS INTEGER.\n\
        DEFINE BUFFER bt FOR tt.\nCREATE tt.\ntt.custName = \"x\".\n";
    for (what, show) in [
        ("DISPLAY tt", "DISPLAY tt.\n"),
        ("UPDATE tt", "UPDATE tt.\n"),
        ("DISPLAY tt EXCEPT", "DISPLAY tt EXCEPT other.\n"),
        ("FORM tt", "FORM tt WITH FRAME f.\n"),
        ("a buffer of the table", "DISPLAY bt.\n"),
    ] {
        let text = format!("{table}{show}");
        refused_for(
            what,
            &[("a.p", &text)],
            "a.p",
            ("custName AS", 0),
            "clientName",
            "default label",
        );
    }
    // A statement with more than 400 tokens before the name.
    let items = "\"a\" AT 1 ".repeat(140);
    let text = format!(
        "DEFINE VARIABLE cName AS CHARACTER NO-UNDO.\ncName = \"x\".\nFORM {items}cName WITH FRAME f.\n"
    );
    refused_for(
        "a long FORM",
        &[("a.p", &text)],
        "a.p",
        ("cName AS", 0),
        "cTitle",
        "default label",
    );
}

#[test]
fn only_the_declaration_that_a_statement_shows_makes_the_label_rule_refuse() {
    // A local `iCount` of another procedure is shown. The program's `iCount`
    // is not, so its rename goes through.
    let text = "DEFINE VARIABLE iCount AS INTEGER NO-UNDO.\niCount = 1.\n\
        PROCEDURE p:\n    DEFINE VARIABLE iCount AS INTEGER NO-UNDO.\n    DISPLAY iCount.\nEND PROCEDURE.\n\
        MESSAGE iCount.\n";
    let ws = Workspace::new(&[("a.p", text)]);
    let file = ws.path("a.p");
    let mut session = Session::start(&ws.root);
    session.open(&file, text);
    let files = renamed(&mut session, &file, text, "iCount AS", 0, "nTotal");
    assert_eq!(files[&file].matches("nTotal").count(), 3, "{files:?}");
    // A frame with `NO-LABELS` shows no label.
    let text = "DEFINE VARIABLE cName AS CHARACTER NO-UNDO.\ncName = \"x\".\n\
        DISPLAY cName WITH NO-LABELS.\nUPDATE cName WITH NO-LABELS.\n";
    let ws = Workspace::new(&[("a.p", text)]);
    let file = ws.path("a.p");
    let mut session = Session::start(&ws.root);
    session.open(&file, text);
    let files = renamed(&mut session, &file, text, "cName AS", 0, "cTitle");
    assert_eq!(files[&file].matches("cTitle").count(), 4, "{files:?}");
}

#[test]
fn the_handle_of_a_procedure_or_a_frame_does_not_make_a_temp_table_leave_the_unit() {
    let text = "DEFINE TEMP-TABLE tt NO-UNDO FIELD custName AS CHARACTER LABEL \"C\".\n\
        DEFINE VARIABLE hP AS HANDLE NO-UNDO.\nDEFINE FRAME f WITH 1 DOWN.\n\
        hP = THIS-PROCEDURE:HANDLE.\nhP = FRAME f:HANDLE.\nCREATE tt.\ntt.custName = \"x\".\n";
    let ws = Workspace::new(&[("a.p", text)]);
    let file = ws.path("a.p");
    let mut session = Session::start(&ws.root);
    session.open(&file, text);
    let files = renamed(&mut session, &file, text, "tt NO-UNDO", 0, "ttMain");
    assert!(files[&file].contains("CREATE ttMain."), "{files:?}");
    let files = renamed(&mut session, &file, text, "custName AS", 0, "clientName");
    assert!(files[&file].contains("tt.clientName = "), "{files:?}");
    // The handle of the table itself does.
    let text = format!("{text}hP = TEMP-TABLE tt:HANDLE.\n");
    let message = refused_in(&[("a.p", &text)], "a.p", "tt NO-UNDO", 0, "ttMain");
    assert!(message.contains("leaves the unit"), "{message}");
}

#[test]
fn a_name_that_appbuilder_keeps_in_its_lists_is_refused_with_that_reason() {
    let w = "&ANALYZE-SUSPEND _VERSION-NUMBER AB_v10r12 GUI\n&ANALYZE-RESUME\n\
        &Scoped-define ENABLED-OBJECTS cName\n\
        DEFINE VARIABLE cName AS CHARACTER NO-UNDO LABEL \"N\".\n\
        &ANALYZE-SUSPEND _UIB-CODE-BLOCK _PROCEDURE doWork\n\
        PROCEDURE doWork:\n    MESSAGE cName.\nEND PROCEDURE.\n&ANALYZE-RESUME\n";
    let message = refused_in(&[("a.w", w)], "a.w", "cName AS", 0, "cTitle");
    assert!(message.contains("AppBuilder"), "{message}");
    assert!(!message.contains("expands it writes"), "{message}");
}

#[test]
fn a_fan_out_over_many_units_is_one_reason_with_a_count() {
    // Twenty-five programs include `x.i`, and each declares `iCount` too, so
    // each binds the place to its own declaration.
    let mut files: Vec<(String, String)> = vec![("x.i".into(), "iCount = iCount + 1.\n".into())];
    for n in 0..25 {
        files.push((
            format!("u{n:02}.p"),
            "DEFINE VARIABLE iCount AS INTEGER NO-UNDO.\n{x.i}\nMESSAGE iCount.\n".into(),
        ));
    }
    let refs: Vec<(&str, &str)> = files
        .iter()
        .map(|(n, t)| (n.as_str(), t.as_str()))
        .collect();
    let message = refused_in(&refs, "u00.p", "iCount AS", 0, "nTotal");
    assert!(message.contains("24 unit(s)"), "{message}");
    assert!(message.matches("; ").count() <= 1, "{message}");
    assert!(message.len() < 600, "{} bytes: {message}", message.len());
}

#[test]
fn a_run_value_of_an_external_program_in_another_unit_warns_the_rename_of_a_procedure() {
    let a = "PROCEDURE doWork:\n    MESSAGE \"w\".\nEND PROCEDURE.\nRUN doWork.\n";
    let other =
        "DEFINE VARIABLE cProg AS CHARACTER NO-UNDO.\ncProg = \"x.p\".\nRUN VALUE(cProg).\n";
    warned_in(
        &[("a.p", a), ("other.p", other)],
        "a.p",
        ("doWork:", 0),
        "doStuff",
        &["other.p:3"],
    );
    // A computed `DYNAMIC-FUNCTION` calls a function only.
    let other = "DEFINE VARIABLE cF AS CHARACTER NO-UNDO.\nMESSAGE DYNAMIC-FUNCTION(cF).\n";
    warned_in(
        &[("f.p", FUNCTIONS), ("other.p", other)],
        "f.p",
        ("fnTwice(3)", 0),
        "fnDouble",
        &["other.p:2"],
    );
}

#[test]
fn a_reason_that_many_units_give_is_one_reason_with_a_count() {
    // The new name is declared in each of twenty-five programs that include
    // the declaration.
    let mut files: Vec<(String, String)> = vec![(
        "d.i".into(),
        "DEFINE VARIABLE iCount AS INTEGER NO-UNDO LABEL \"I\".\niCount = 1.\n".into(),
    )];
    for n in 0..25 {
        files.push((
            format!("u{n:02}.p"),
            "{d.i}\nDEFINE VARIABLE iNew AS INTEGER NO-UNDO LABEL \"N\".\nMESSAGE iCount iNew.\n"
                .into(),
        ));
    }
    let refs: Vec<(&str, &str)> = files
        .iter()
        .map(|(n, t)| (n.as_str(), t.as_str()))
        .collect();
    let message = refused_in(&refs, "u00.p", "iCount iNew", 0, "iNew");
    assert!(message.contains("units, such as"), "{message}");
    assert!(message.len() < 700, "{} bytes: {message}", message.len());
}

/// A refusal whose message holds `reason`. The routine rule gives several
/// reasons for one call, so no other reason is ruled out.
#[track_caller]
fn refused_with(
    what: &str,
    files: &[(&str, &str)],
    main: &str,
    (needle, occurrence): (&str, usize),
    new_name: &str,
    reason: &str,
) {
    let message = refused_in(files, main, needle, occurrence, new_name);
    assert!(message.contains(reason), "{what}: {reason}: {message}");
}

#[test]
fn a_callee_that_computes_a_call_through_a_handle_it_is_given_warns_the_rename() {
    let head = "DEFINE VARIABLE cProc AS CHARACTER NO-UNDO.\ncProc = \"on\" + \"Saved\".\n";
    let a = "PROCEDURE onSaved: MESSAGE \"saved\". END PROCEDURE.\nRUN b.p.\n";
    let handle = "DEFINE INPUT PARAMETER h AS HANDLE NO-UNDO.\n";
    let cases = [
        (
            a.to_string(),
            format!("{head}RUN VALUE(cProc) IN SOURCE-PROCEDURE.\n"),
            "onSaved:",
        ),
        (
            "FUNCTION getIt RETURNS INTEGER ():\n  RETURN 1.\nEND FUNCTION.\nRUN b.p.\n"
                .to_string(),
            format!(
                "{head}DEFINE VARIABLE x AS INTEGER NO-UNDO.\nx = DYNAMIC-FUNCTION(cProc IN SOURCE-PROCEDURE).\n"
            ),
            "getIt RETURNS",
        ),
        (
            "PROCEDURE onSaved: MESSAGE \"saved\". END PROCEDURE.\nPUBLISH \"evt\".\n".to_string(),
            format!(
                "{head}PROCEDURE evt:\n  RUN VALUE(cProc) IN SOURCE-PROCEDURE.\nEND PROCEDURE.\n"
            ),
            "onSaved:",
        ),
        (
            "PROCEDURE onSaved: MESSAGE \"saved\". END PROCEDURE.\n\
             DEFINE VARIABLE hMe AS HANDLE NO-UNDO.\nhMe = THIS-PROCEDURE:HANDLE.\nRUN b.p (hMe).\n"
                .to_string(),
            format!("{handle}{head}RUN VALUE(cProc) IN h.\n"),
            "onSaved:",
        ),
    ];
    for (a, b, needle) in &cases {
        warned_in(
            &[("a.p", a), ("b.p", b)],
            "a.p",
            (needle, 0),
            "onStored",
            &["b.p:"],
        );
    }
}

#[test]
fn a_single_run_or_singleton_handle_with_a_computed_call_warns_the_rename() {
    let a = "PROCEDURE onSaved: MESSAGE \"saved\". END PROCEDURE.\n";
    for option in ["SINGLETON", "SINGLE-RUN"] {
        let b = format!(
            "DEFINE VARIABLE h AS HANDLE NO-UNDO.\nDEFINE VARIABLE cProc AS CHARACTER NO-UNDO.\n\
             RUN a.p {option} SET h.\ncProc = \"on\" + \"Saved\".\nRUN VALUE(cProc) IN h.\n"
        );
        warned_in(
            &[("a.p", a), ("b.p", &b)],
            "a.p",
            ("onSaved:", 0),
            "onStored",
            &["b.p:5"],
        );
    }
}

#[test]
fn a_callback_with_a_computed_name_warns_the_rename_of_a_routine() {
    let head = "DEFINE INPUT PARAMETER hA AS HANDLE NO-UNDO.\n\
        DEFINE VARIABLE cProc AS CHARACTER NO-UNDO.\nDEFINE VARIABLE hQ AS HANDLE NO-UNDO.\n\
        cProc = \"on\" + \"Saved\".\nCREATE QUERY hQ.\n";
    for (what, call) in [
        ("SET-CALLBACK", "hQ:SET-CALLBACK(\"OFF-END\", cProc, hA).\n"),
        (
            "SET-CALLBACK-PROCEDURE",
            "hQ:SET-CALLBACK-PROCEDURE(\"OFF-END\", cProc, hA).\n",
        ),
        (
            "EVENT-PROCEDURE",
            "RUN x.p ON SERVER hQ ASYNCHRONOUS SET hQ EVENT-PROCEDURE cProc IN hA.\n",
        ),
    ] {
        let a = "PROCEDURE onSaved: MESSAGE \"saved\". END PROCEDURE.\n";
        let b = format!("{head}{call}");
        let edited = warned_in(
            &[("a.p", a), ("b.p", &b)],
            "a.p",
            ("onSaved:", 0),
            "onStored",
            &["b.p:6"],
        );
        assert!(
            edited
                .values()
                .any(|text| text.contains("PROCEDURE onStored:")),
            "{what}: {edited:?}"
        );
    }
    // A callback that names its routine with a string is no computed name.
    let b = format!("{head}hQ:SET-CALLBACK(\"OFF-END\", \"other\", hA).\n");
    let a = "PROCEDURE onSaved: MESSAGE \"saved\". END PROCEDURE.\n";
    let ws = Workspace::new(&[("a.p", a), ("b.p", &b)]);
    let path = ws.path("a.p");
    let mut session = Session::start(&ws.root);
    session.open(&path, a);
    let files = renamed(&mut session, &path, a, "onSaved:", 0, "onStored");
    assert!(files[&path].contains("PROCEDURE onStored:"), "{files:?}");
}

#[test]
fn the_handle_of_a_query_a_browse_or_a_data_source_makes_a_temp_table_leave_the_unit() {
    let head = "DEFINE TEMP-TABLE tt NO-UNDO FIELD custName AS CHARACTER LABEL \"C\".\n\
        DEFINE VARIABLE h AS HANDLE NO-UNDO.\nCREATE tt.\ntt.custName = \"x\".\n\
        DEFINE QUERY q FOR tt.\n";
    for (what, form) in [
        ("QUERY q:HANDLE", "h = QUERY q:HANDLE.\n"),
        (
            "QUERY q:GET-BUFFER-HANDLE",
            "h = QUERY q:GET-BUFFER-HANDLE(1).\n",
        ),
        (
            "a query handle variable",
            "DEFINE VARIABLE hQ AS HANDLE NO-UNDO.\nh = hQ:GET-BUFFER-HANDLE(1).\n",
        ),
        (
            "BROWSE br:HANDLE",
            "DEFINE BROWSE br QUERY q DISPLAY tt.custName WITH 5 DOWN.\nh = BROWSE br:HANDLE.\n",
        ),
        (
            "DATA-SOURCE ds:HANDLE",
            "DEFINE DATA-SOURCE ds FOR tt.\nh = DATA-SOURCE ds:HANDLE.\n",
        ),
        (
            "a declared browse",
            "DEFINE BROWSE br QUERY q DISPLAY tt.custName WITH 5 DOWN.\nh = br:HANDLE.\n",
        ),
        (
            "a declared data-source",
            "DEFINE DATA-SOURCE ds FOR tt.\nh = ds:HANDLE.\n",
        ),
        (
            "BUFFER-HANDLE",
            "DEFINE VARIABLE hS AS HANDLE NO-UNDO.\nh = hS:BUFFER-HANDLE.\n",
        ),
    ] {
        let text = format!("{head}{form}");
        for (needle, new_name) in [("custName AS", "clientName"), ("tt NO-UNDO", "ttMain")] {
            refused_with(
                what,
                &[("a.p", &text)],
                "a.p",
                (needle, 0),
                new_name,
                "leaves the unit",
            );
        }
    }
}

#[test]
fn a_table_like_the_table_of_a_field_shows_its_default_label() {
    let tables = "DEFINE TEMP-TABLE tt NO-UNDO FIELD custName AS CHARACTER.\n\
        DEFINE TEMP-TABLE t2 NO-UNDO LIKE tt.\n\
        DEFINE TEMP-TABLE t3 NO-UNDO LIKE t2.\n\
        DEFINE BUFFER b3 FOR t3.\nDEFINE BUFFER b2 FOR t2.\n\
        DEFINE TEMP-TABLE t4 NO-UNDO LIKE b2.\nCREATE t3.\nCREATE t4.\n";
    for (what, show) in [
        ("a table LIKE the table", "DISPLAY t2.\n"),
        ("a table LIKE a table that is LIKE it", "DISPLAY t3.\n"),
        ("a buffer of such a table", "DISPLAY b3.\n"),
        ("a table LIKE a buffer of such a table", "DISPLAY t4.\n"),
    ] {
        let text = format!("{tables}{show}");
        refused_for(
            what,
            &[("a.p", &text)],
            "a.p",
            ("custName AS", 0),
            "clientName",
            "default label",
        );
    }
    // Each form that makes a table or a buffer of the field's table.
    let tt = "DEFINE TEMP-TABLE tt NO-UNDO FIELD custName AS CHARACTER.\n";
    for (what, body) in [
        (
            "a table LIKE-SEQUENTIAL the table",
            "DEFINE TEMP-TABLE t2 NO-UNDO LIKE-SEQUENTIAL tt.\nCREATE t2.\nDISPLAY t2.\n",
        ),
        (
            "a buffer FOR TEMP-TABLE the table",
            "DEFINE BUFFER bt FOR TEMP-TABLE tt.\nCREATE bt.\nDISPLAY bt.\n",
        ),
        (
            "a buffer parameter of the table",
            "CREATE tt.\nPROCEDURE p:\nDEFINE PARAMETER BUFFER bp FOR tt.\nDISPLAY bp.\n\
             END PROCEDURE.\n",
        ),
        (
            "a buffer FOR TEMP-TABLE of a LIKE table",
            "DEFINE TEMP-TABLE t2 NO-UNDO LIKE tt.\nDEFINE BUFFER b2 FOR TEMP-TABLE t2.\n\
             CREATE b2.\nDISPLAY b2.\n",
        ),
        (
            "a buffer of a buffer of the table",
            "DEFINE BUFFER b1 FOR tt.\nDEFINE BUFFER b2 FOR b1.\nCREATE b2.\nDISPLAY b2.\n",
        ),
        (
            "a buffer in a procedure that shows the table",
            "PROCEDURE p:\nDEFINE BUFFER bq FOR tt.\nCREATE bq.\nDISPLAY bq.\nEND PROCEDURE.\n",
        ),
    ] {
        let text = format!("{tt}{body}");
        refused_for(
            what,
            &[("a.p", &text)],
            "a.p",
            ("custName AS", 0),
            "clientName",
            "default label",
        );
    }
    let class = "CLASS C:\n\
        DEFINE PRIVATE TEMP-TABLE tt NO-UNDO FIELD custName AS CHARACTER.\n\
        DEFINE PRIVATE BUFFER bt FOR tt.\n\
        METHOD PUBLIC VOID m():\n\
        CREATE bt.\n\
        DISPLAY bt.\n\
        END METHOD.\n\
        END CLASS.\n";
    refused_for(
        "a private buffer of the table in a class",
        &[("C.cls", class)],
        "C.cls",
        ("custName AS", 0),
        "clientName",
        "default label",
    );
    // A buffer of a table that the analysis cannot resolve may be a buffer of
    // this one, so it shows the label.
    let text = format!("{tt}DEFINE BUFFER bx FOR unknowntable.\nDISPLAY bx.\n");
    refused_for(
        "a buffer of a table that does not resolve",
        &[("a.p", &text)],
        "a.p",
        ("custName AS", 0),
        "clientName",
        "default label",
    );
    // A table that is not LIKE it shows nothing of this field.
    let text = format!(
        "{tables}DEFINE TEMP-TABLE t9 NO-UNDO FIELD other AS INTEGER.\nCREATE t9.\nDISPLAY t9.\n\
         DEFINE BUFFER b9 FOR t9.\nDEFINE BUFFER c9 FOR b9.\nDEFINE BUFFER d9 FOR TEMP-TABLE t9.\n\
         DISPLAY b9 c9 d9.\n"
    );
    let ws = Workspace::new(&[("a.p", &text)]);
    let file = ws.path("a.p");
    let mut session = Session::start(&ws.root);
    session.open(&file, &text);
    let files = renamed(&mut session, &file, &text, "custName AS", 0, "clientName");
    assert!(files[&file].contains("clientName AS"), "{files:?}");
}

/// Synthetic encrypted bytes starting with `0x13` and the XCODE header, long
/// enough with pseudo-random non-text bytes to trigger both current and
/// stricter encrypted-source detectors.
fn synthetic_encrypted_bytes(seed: u64) -> Vec<u8> {
    let mut bytes = vec![0x13, 0x59, 0x2f, 0x25, 0x07, 0x09, 0x31, 0x49, 0x3b, 0x25];
    let mut state = seed;
    for _ in 0..512 {
        state ^= state << 13;
        state ^= state >> 7;
        state ^= state << 17;
        bytes.push((state >> 24) as u8);
    }
    bytes
}

/// Send `textDocument/rename` and collect any `window/logMessage` text sent
/// before its response.
fn rename_with_logs(
    session: &mut Session,
    file: &Path,
    text: &str,
    needle: &str,
    occurrence: usize,
    new_name: &str,
) -> (Value, Vec<String>) {
    let mut params = position(file, text, needle, occurrence);
    params["newName"] = json!(new_name);
    let id = 80_000 + occurrence as u64;
    session.send(json!({
        "jsonrpc": "2.0",
        "id": id,
        "method": "textDocument/rename",
        "params": params
    }));
    let mut logged = Vec::new();
    loop {
        let message = session.wait_for(|_| true);
        if message["method"] == json!("window/logMessage")
            && let Some(text) = message["params"]["message"].as_str()
        {
            logged.push(text.to_string());
        }
        if message["id"] == json!(id) && message.get("method").is_none() {
            return (message, logged);
        }
    }
}

/// The one warning, among the messages that a rename showed, of what can name
/// the renamed thing at run time and is not changed, if there is one.
#[track_caller]
pub(crate) fn run_time_warning(shown: &[String]) -> Option<&String> {
    let mut warnings = shown
        .iter()
        .filter(|text| text.contains("at run time and are not changed:"));
    let first = warnings.next();
    assert!(warnings.next().is_none(), "two warnings: {shown:?}");
    first
}

/// The rename of `needle` of `main` goes through, and its warning of what can
/// name it at run time holds each of `places`. The new texts.
#[track_caller]
fn warned_in(
    files: &[(&str, &str)],
    main: &str,
    (needle, occurrence): (&str, usize),
    new_name: &str,
    places: &[&str],
) -> BTreeMap<PathBuf, String> {
    let ws = Workspace::new(files);
    let file = ws.path(main);
    let text = files.iter().find(|(name, _)| *name == main).unwrap().1;
    let mut session = Session::start(&ws.root);
    session.open(&file, text);
    let (answer, _, shown) =
        rename_with_messages(&mut session, &file, text, needle, occurrence, new_name);
    let mut edited = BTreeMap::new();
    apply(&answer, &mut edited);
    let warning = run_time_warning(&shown).unwrap_or_else(|| panic!("no warning: {shown:?}"));
    for place in places {
        assert!(warning.contains(place), "`{place}` is not in: {warning}");
    }
    edited
}

/// The answer to `textDocument/rename`, the `window/logMessage` texts and the
/// `window/showMessage` texts that arrived before it.
pub(crate) fn rename_with_messages(
    session: &mut Session,
    file: &Path,
    text: &str,
    needle: &str,
    occurrence: usize,
    new_name: &str,
) -> (Value, Vec<String>, Vec<String>) {
    static NEXT_ID: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(90_000);
    let mut params = position(file, text, needle, occurrence);
    params["newName"] = json!(new_name);
    let id = NEXT_ID.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
    session.send(json!({
        "jsonrpc": "2.0",
        "id": id,
        "method": "textDocument/rename",
        "params": params
    }));
    let (mut logged, mut shown) = (Vec::new(), Vec::new());
    loop {
        let message = session.wait_for(|_| true);
        let text = message["params"]["message"].as_str().map(str::to_string);
        match (message["method"].as_str(), text) {
            (Some("window/logMessage"), Some(text)) => logged.push(text),
            (Some("window/showMessage"), Some(text)) => shown.push(text),
            _ => {}
        }
        if message["id"] == json!(id) && message.get("method").is_none() {
            return (message, logged, shown);
        }
    }
}

#[test]
fn a_rename_with_a_place_in_an_include_ignores_parse_recovered_and_unmodelled_files() {
    let program = "DEFINE VARIABLE cName AS CHARACTER NO-UNDO.\n{sub/test.i}\nMESSAGE cName.\n";
    let include = "cName = \"ok\".\n";
    let parse_recovered = "DO:\n  MESSAGE \"unclosed\".\n";
    let unmodelled = "UNDERLINE orders.nothere:two().\n";
    let ws = Workspace::new(&[
        ("test.p", program),
        ("sub/test.i", include),
        ("broken.p", parse_recovered),
        ("unmod.p", unmodelled),
    ]);
    let file = ws.path("test.p");
    let mut session = Session::start(&ws.root);
    session.open(&file, program);
    let files = renamed(&mut session, &file, program, "cName AS", 0, "cNameZ");
    assert!(files[&file].contains("cNameZ AS"), "{files:?}");
    assert!(files[&ws.path("sub/test.i")].contains("cNameZ = \"ok\"."));
    assert!(files.values().all(|text| !text.contains("cName ")));
}

#[test]
fn a_rename_with_a_place_in_an_include_skips_the_files_that_oxabl_cannot_read_and_names_them() {
    let program = "DEFINE VARIABLE cName AS CHARACTER NO-UNDO.\n{sub/test.i}\nMESSAGE cName.\n";
    let include = "cName = \"ok\".\n";
    let ws = Workspace::new(&[
        ("test.p", program),
        ("sub/test.i", include),
        ("c-bare.p", "{test.i}\nMESSAGE \"c\".\n"),
        ("e-unreadable.p", "{enc.i}\nMESSAGE \"e\".\n"),
    ]);
    std::fs::create_dir_all(ws.path("ms")).unwrap();
    std::fs::write(
        ws.path("ms/a-enc.p"),
        synthetic_encrypted_bytes(0x2545_f491_4f6c_dd1d),
    )
    .unwrap();
    std::fs::write(
        ws.path("enc.i"),
        synthetic_encrypted_bytes(0x7f4a_7c15_9e37_79b9),
    )
    .unwrap();
    let file = ws.path("test.p");
    let mut session = Session::start(&ws.root);
    session.open(&file, program);
    let (answer, logged, shown) =
        rename_with_messages(&mut session, &file, program, "cName AS", 0, "cNameZ");
    let mut files = BTreeMap::new();
    apply(&answer, &mut files);
    assert!(files[&file].contains("cNameZ AS"), "{files:?}");
    assert!(files[&ws.path("sub/test.i")].contains("cNameZ = \"ok\"."));
    // A file is named by its path below the root, with the separator of the system.
    let full_log = logged.join("\n").replace('\\', "/");
    for expected in [
        "skipped 3 file(s)",
        "ms/a-enc.p: could not be analysed (encrypted)",
        "c-bare.p: include `test.i` did not resolve",
        "e-unreadable.p: include `enc.i` could not be read",
    ] {
        assert!(
            full_log.contains(expected),
            "missing `{expected}` in {full_log}"
        );
    }
    let warnings = skip_warnings(&shown);
    assert_eq!(warnings.len(), 1, "{shown:?}");
    assert!(warnings[0].contains("skipped 3 file(s)"), "{warnings:?}");
}

#[test]
fn a_rename_with_a_place_in_an_include_refuses_files_that_can_hide_an_includer_and_logs_the_full_list()
 {
    let program = "DEFINE VARIABLE cName AS CHARACTER NO-UNDO.\n{sub/test.i}\nMESSAGE cName.\n";
    let include = "cName = \"ok\".\n";

    // Computed unresolved include: refuses and names the file and written name.
    let ws = Workspace::new(&[
        ("test.p", program),
        ("sub/test.i", include),
        ("x.p", "{{&name}.i}\nMESSAGE \"x\".\n"),
    ]);
    let file = ws.path("test.p");
    let mut session = Session::start(&ws.root);
    session.open(&file, program);
    let message = refused(&mut session, &file, program, "cName AS", 0, "cNameZ");
    assert!(
        message.contains("x.p: include `{&name}.i` did not resolve"),
        "{message}"
    );
    drop(session);

    // Four blocking files: error message names the first three and "and 1 more",
    // while window/logMessage records all four. The files that oxabl cannot
    // read are no reason and are not named.
    let ws = Workspace::new(&[
        ("test.p", program),
        ("sub/test.i", include),
        ("b-dyn.p", "{{&name}.i}\nMESSAGE \"b\".\n"),
        ("c-bare.p", "{test.i}\nMESSAGE \"c\".\n"),
        ("d-loss.p", "&IF TRUE &THEN\nMESSAGE \"d\".\n"),
        ("e-unreadable.p", "{enc.i}\nMESSAGE \"e\".\n"),
        ("f-dyn.p", "{{&other}.i}\nMESSAGE \"f\".\n"),
        ("g-loss.p", "&IF TRUE &THEN\nMESSAGE \"g\".\n"),
    ]);
    std::fs::write(
        ws.path("a-enc.p"),
        synthetic_encrypted_bytes(0x9e37_79b9_7f4a_7c15),
    )
    .unwrap();
    std::fs::write(
        ws.path("enc.i"),
        synthetic_encrypted_bytes(0x7f4a_7c15_9e37_79b9),
    )
    .unwrap();
    let file = ws.path("test.p");
    let mut session = Session::start(&ws.root);
    session.open(&file, program);
    let (answer, logged) = rename_with_logs(&mut session, &file, program, "cName AS", 0, "cNameZ");
    let message = refusal(&answer);
    assert!(
        message.contains("b-dyn.p: include `{&name}.i` did not resolve")
            && message.contains("d-loss.p: preprocessing was incomplete")
            && message.contains("f-dyn.p: include `{&other}.i` did not resolve")
            && message.contains("and 1 more"),
        "{message}"
    );
    for skipped in ["a-enc.p", "c-bare.p", "e-unreadable.p"] {
        assert!(!message.contains(skipped), "{message}");
    }
    let full_log = logged.join("\n");
    assert!(
        full_log.contains("g-loss.p: preprocessing was incomplete"),
        "{full_log}"
    );
    for skipped in ["a-enc.p", "c-bare.p", "e-unreadable.p"] {
        assert!(!full_log.contains(skipped), "{full_log}");
    }
}

#[test]
fn an_include_that_no_include_path_holds_is_skipped_by_a_rename_with_a_place_in_an_include() {
    // `sub/mid.i` is not on the include paths, so `y.p` does not compile with
    // them: oxabl cannot read it in full, skips it and names it.
    let program = "DEFINE VARIABLE cName AS CHARACTER NO-UNDO.\n{test.i}\nMESSAGE cName.\n";
    let ws = Workspace::configured(
        "[workspace]\nname = \"rename\"\n[workspace.sources]\ninclude_paths = [\"src\"]\n",
        &[
            ("src/test.p", program),
            ("src/test.i", "cName = \"x\".\n"),
            ("src/y.p", "{sub/mid.i}\nMESSAGE cName.\n"),
            (
                "hidden/sub/mid.i",
                "DEFINE VARIABLE cName AS CHARACTER NO-UNDO.\n{test.i}\n",
            ),
        ],
    );
    let file = ws.path("src/test.p");
    let mut session = Session::start(&ws.root);
    session.open(&file, program);
    let (answer, logged, _) =
        rename_with_messages(&mut session, &file, program, "cName AS", 0, "cNameZ");
    let mut files = BTreeMap::new();
    apply(&answer, &mut files);
    assert!(files[&ws.path("src/test.i")].contains("cNameZ = \"x\"."));
    assert!(
        logged.iter().any(|line| line
            .replace('\\', "/")
            .contains("src/y.p: include `sub/mid.i` did not resolve")),
        "{logged:?}"
    );
}

const BUILTIN_USER: &str = "DEFINE VARIABLE oErr AS Progress.Lang.AppError NO-UNDO.\n\
    DEFINE VARIABLE oOther AS CLASS app.Other NO-UNDO.\n\
    DEFINE VARIABLE c AS CHARACTER NO-UNDO.\n\
    oErr = NEW Progress.Lang.AppError(\"a\", 1).\n\
    c = oErr:GetMessage(1).\n\
    c = oErr:ToString().\n\
    oOther = NEW app.Other().\n\
    c = oOther:Describe(1).\n";

const BUILTIN_OTHER: &str = "CLASS app.Other:\n\
    \x20   METHOD PUBLIC CHARACTER Describe(INPUT piIndex AS INTEGER):\n\
    \x20       RETURN \"other\".\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

#[test]
fn a_built_in_type_or_member_is_not_renamed_and_the_reason_says_it_is_built_in() {
    let ws = Workspace::new(&[("user.p", BUILTIN_USER), ("app/Other.cls", BUILTIN_OTHER)]);
    let file = ws.path("user.p");
    let mut session = Session::start(&ws.root);
    session.open(&file, BUILTIN_USER);
    for (needle, name) in [
        ("AppError NO-UNDO", "AppError"),
        ("AppError(", "AppError"),
        ("GetMessage", "GetMessage"),
        ("ToString", "ToString"),
    ] {
        let message = refused(&mut session, &file, BUILTIN_USER, needle, 0, "Other");
        assert!(
            message.contains(&format!("`{name}` is built in")),
            "rename of `{needle}`: {message}"
        );
        // The question of `prepareRename` is answered the same way.
        let answer = prepare(&mut session, &file, BUILTIN_USER, needle, 0);
        assert!(
            answer["error"]["message"]
                .as_str()
                .is_some_and(|message| message.contains("is built in")),
            "prepareRename of `{needle}`: {answer}"
        );
    }
    // The refusal is for the built-in name only: a method of a workspace class that is used in
    // the same file is renamed.
    let files = renamed(&mut session, &file, BUILTIN_USER, "Describe", 0, "Explain");
    assert!(files[&ws.path("app/Other.cls")].contains("CHARACTER Explain("));
    assert!(files[&file].contains("oOther:Explain(1)"), "{files:?}");
    assert!(files[&file].contains("oErr:GetMessage(1)"), "{files:?}");
}

#[test]
fn a_workspace_method_named_like_a_built_in_member_is_renamed_and_the_built_in_call_stays() {
    let other = "CLASS app.Other:\n\
        \x20   METHOD PUBLIC CHARACTER GetMessage(INPUT piIndex AS INTEGER):\n\
        \x20       RETURN \"o\".\n\
        \x20   END METHOD.\n\
        END CLASS.\n";
    let user = "DEFINE VARIABLE oErr AS Progress.Lang.AppError NO-UNDO.\n\
        DEFINE VARIABLE oOther AS CLASS app.Other NO-UNDO.\n\
        DEFINE VARIABLE c AS CHARACTER NO-UNDO.\n\
        c = oErr:GetMessage(1).\n\
        oOther = NEW app.Other().\n\
        c = oOther:GetMessage(1).\n";
    let ws = Workspace::new(&[("user.p", user), ("app/Other.cls", other)]);
    let file = ws.path("user.p");
    let mut session = Session::start(&ws.root);
    session.open(&file, user);
    // The call of the built-in method is resolved: it is another referent, not a name that oxabl
    // failed to resolve, so it does not stop the rename.
    let files = renamed(&mut session, &file, user, "GetMessage(1)", 1, "Explain");
    assert!(files[&ws.path("app/Other.cls")].contains("CHARACTER Explain("));
    assert!(files[&file].contains("oOther:Explain(1)"), "{files:?}");
    assert!(files[&file].contains("oErr:GetMessage(1)"), "{files:?}");
}

// Members of a class: docs/design/rename.md, "Members of a class".

/// Rename occurrence 0 of `needle` in `main`, and each file of `files` after it.
#[track_caller]
fn edited(
    files: &[(&str, &str)],
    main: &str,
    needle: &str,
    new_name: &str,
) -> BTreeMap<String, String> {
    let ws = Workspace::new(files);
    let file = ws.path(main);
    let text = files.iter().find(|(name, _)| *name == main).unwrap().1;
    let mut session = Session::start(&ws.root);
    session.open(&file, text);
    let changed = renamed(&mut session, &file, text, needle, 0, new_name);
    files
        .iter()
        .map(|(name, before)| {
            let after = changed.get(&ws.path(name)).map_or(*before, String::as_str);
            (name.to_string(), after.to_string())
        })
        .collect()
}

#[track_caller]
fn assert_replaced(files: &[(&str, &str)], after: &BTreeMap<String, String>, old: &str, new: &str) {
    for (name, before) in files {
        assert_eq!(after[*name], before.replace(old, new), "{name}");
    }
}

const BASE_FOO: &str = "CLASS Base:\n    METHOD PUBLIC VOID Foo():\n    END METHOD.\nEND CLASS.\n";
const IFOO: &str = "INTERFACE IFoo:\n    METHOD PUBLIC VOID Foo().\nEND INTERFACE.\n";
const SUB_IMPLEMENTS: &str = "CLASS Sub INHERITS Base IMPLEMENTS IFoo:\nEND CLASS.\n";
const SIBLING: &str = "CLASS Other IMPLEMENTS IFoo:\n    METHOD PUBLIC VOID Foo():\n    \
    END METHOD.\nEND CLASS.\n";
const CALLS_FOO: &str = "DEFINE VARIABLE i AS CLASS IFoo NO-UNDO.\ni = NEW Sub().\ni:Foo().\n";

#[test]
fn a_method_that_a_subclass_inherits_to_implement_an_interface_is_renamed_with_it() {
    let files = [
        ("Base.cls", BASE_FOO),
        ("IFoo.cls", IFOO),
        ("Sub.cls", SUB_IMPLEMENTS),
        ("Other.cls", SIBLING),
        ("use.p", CALLS_FOO),
    ];
    for main in ["Base.cls", "IFoo.cls", "Other.cls"] {
        let after = edited(&files, main, "Foo()", "Bar");
        assert_replaced(&files, &after, "Foo()", "Bar()");
    }
}

#[test]
fn a_property_that_a_subclass_inherits_to_implement_an_interface_is_renamed_with_it() {
    let property = "DEFINE PUBLIC PROPERTY Total AS INTEGER NO-UNDO GET. SET.\n";
    let base = format!("CLASS Base:\n    {property}END CLASS.\n");
    let iface = format!("INTERFACE IFoo:\n    {property}END INTERFACE.\n");
    let files = [
        ("Base.cls", base.as_str()),
        ("IFoo.cls", iface.as_str()),
        ("Sub.cls", SUB_IMPLEMENTS),
    ];
    for main in ["Base.cls", "IFoo.cls"] {
        let after = edited(&files, main, "Total AS", "Amount");
        assert_replaced(&files, &after, "Total", "Amount");
    }
}

#[test]
fn a_subclass_that_only_inherits_and_implements_a_known_built_in_does_not_stop_a_member_rename() {
    let files = [
        ("Base.cls", BASE_FOO),
        (
            "Sub.cls",
            "CLASS Sub INHERITS Base IMPLEMENTS Progress.Collections.IIterator:\n\
             END CLASS.\n",
        ),
    ];
    let after = edited(&files, "Base.cls", "Foo()", "Bar");
    assert_replaced(&files, &after, "Foo()", "Bar()");
}

#[test]
fn a_private_member_of_another_class_of_the_hierarchy_is_not_renamed() {
    let base = "CLASS Base:\n    DEFINE PRIVATE VARIABLE total AS INTEGER NO-UNDO.\n    \
        METHOD PRIVATE VOID Reset():\n        total = 0.\n    END METHOD.\n    \
        METHOD PUBLIC VOID Go():\n        Reset().\n    END METHOD.\nEND CLASS.\n";
    let sub = "CLASS Sub INHERITS Base:\n    DEFINE PUBLIC VARIABLE total AS INTEGER NO-UNDO.\n    \
        METHOD PUBLIC VOID Reset():\n    END METHOD.\nEND CLASS.\n";
    let user = "DEFINE VARIABLE s AS CLASS Sub NO-UNDO.\ns = NEW Sub().\ns:total = 1.\n\
        s:Reset().\n";
    let files = [("Base.cls", base), ("Sub.cls", sub), ("use.p", user)];
    for (needle, old, new) in [
        ("total AS", "total", "amount"),
        ("Reset()", "Reset", "Zeroize"),
    ] {
        let after = edited(&files, "Sub.cls", needle, new);
        assert_eq!(after["Base.cls"], base, "{needle}");
        assert_eq!(after["Sub.cls"], sub.replace(old, new), "{needle}");
        assert_eq!(after["use.p"], user.replace(old, new), "{needle}");
    }
}

#[test]
fn a_private_member_renamed_to_a_name_that_a_superclass_has_is_refused() {
    let base = "CLASS Base:\n    DEFINE PUBLIC VARIABLE amount AS INTEGER NO-UNDO.\n    \
        METHOD PUBLIC VOID Bar():\n    END METHOD.\nEND CLASS.\n";
    let sub = "CLASS Sub INHERITS Base:\n    DEFINE PRIVATE VARIABLE total AS INTEGER NO-UNDO.\n    \
        METHOD PRIVATE VOID Foo():\n    END METHOD.\nEND CLASS.\n";
    let files = [("Base.cls", base), ("Sub.cls", sub)];
    for (needle, new) in [("total AS", "amount"), ("Foo()", "Bar")] {
        refused_for(
            needle,
            &files,
            "Sub.cls",
            (needle, 0),
            new,
            "already a member",
        );
    }
    // A protected member is not the private one of the superclass.
    let protected = base
        .replace("PUBLIC VARIABLE", "PROTECTED VARIABLE")
        .replace("PUBLIC VOID", "PROTECTED VOID");
    let files = [("Base.cls", protected.as_str()), ("Sub.cls", sub)];
    for (needle, new) in [("total AS", "amount"), ("Foo()", "Bar")] {
        refused_for(
            needle,
            &files,
            "Sub.cls",
            (needle, 0),
            new,
            "already a member",
        );
    }
}

#[test]
fn a_member_renamed_to_a_method_of_progress_lang_object_is_refused() {
    refused_for(
        "ToString",
        &[("Base.cls", BASE_FOO)],
        "Base.cls",
        ("Foo()", 0),
        "ToString",
        "Progress.Lang.Object",
    );
}

#[test]
fn a_data_member_below_a_superclass_that_does_not_resolve_is_refused() {
    let sub = "CLASS Sub INHERITS Lib.Missing:\n    \
        DEFINE PUBLIC VARIABLE total AS INTEGER NO-UNDO.\nEND CLASS.\n";
    let message = refused_in(&[("Sub.cls", sub)], "Sub.cls", "total AS", 0, "amount");
    assert!(message.contains("can declare `amount`"), "{message}");
}

#[test]
fn a_data_member_of_a_serializable_class_is_refused() {
    let members = "    DEFINE PUBLIC VARIABLE total AS INTEGER NO-UNDO.\n    \
        DEFINE PUBLIC PROPERTY Label AS CHARACTER NO-UNDO GET. SET.\n    \
        METHOD PUBLIC VOID Go():\n    END METHOD.\n";
    let base = format!("CLASS Base SERIALIZABLE:\n{members}END CLASS.\n");
    for needle in ["total AS", "Label AS"] {
        refused_for(
            needle,
            &[("Base.cls", &base)],
            "Base.cls",
            (needle, 0),
            "Amount",
            "SERIALIZABLE",
        );
    }
    // A subclass that is serializable has the member too.
    let plain = format!("CLASS Base:\n{members}END CLASS.\n");
    refused_for(
        "serializable subclass",
        &[
            ("Base.cls", &plain),
            (
                "Sub.cls",
                "CLASS Sub INHERITS Base SERIALIZABLE:\nEND CLASS.\n",
            ),
        ],
        "Base.cls",
        ("Label AS", 0),
        "Amount",
        "SERIALIZABLE",
    );
    // A method is not part of the serialized form, and a class that is not serializable has none.
    let after = edited(&[("Base.cls", &base)], "Base.cls", "Go()", "Run2");
    assert!(after["Base.cls"].contains("VOID Run2()"), "{after:?}");
    let after = edited(&[("Base.cls", &plain)], "Base.cls", "Label AS", "Caption");
    assert!(
        after["Base.cls"].contains("PROPERTY Caption AS"),
        "{after:?}"
    );
}

// Events: an event is named only before `:Publish`, `:Subscribe` and `:Unsubscribe`.

const PUBLISHER: &str = "CLASS Pub:\n    DEFINE PUBLIC EVENT Changed SIGNATURE VOID ().\n    \
    METHOD PUBLIC VOID Fire():\n        Changed:Publish().\n        \
    THIS-OBJECT:Changed:Publish().\n    END METHOD.\nEND CLASS.\n";
const LISTENER: &str = "CLASS Sub:\n    METHOD PUBLIC VOID Handle():\n    END METHOD.\n\
    END CLASS.\n";
const SUBSCRIBES: &str = "DEFINE VARIABLE p AS CLASS Pub NO-UNDO.\n\
    DEFINE VARIABLE s AS CLASS Sub NO-UNDO.\np = NEW Pub().\ns = NEW Sub().\n\
    p:Changed:Subscribe(s:Handle).\np:Changed:Unsubscribe(s:Handle).\np:Fire().\n";

#[test]
fn a_class_event_is_renamed_with_each_publish_and_subscribe() {
    let files = [
        ("Pub.cls", PUBLISHER),
        ("Sub.cls", LISTENER),
        ("use.p", SUBSCRIBES),
    ];
    for (main, needle) in [("Pub.cls", "Changed SIGNATURE"), ("use.p", "Changed:")] {
        let after = edited(&files, main, needle, "Moved");
        assert_replaced(&files, &after, "Changed", "Moved");
    }
}

#[test]
fn an_inherited_event_and_a_static_event_are_renamed_through_the_subclass() {
    let base = "CLASS Base:\n    DEFINE PUBLIC EVENT Changed SIGNATURE VOID ().\n    \
        DEFINE PUBLIC STATIC EVENT Reset SIGNATURE VOID ().\nEND CLASS.\n";
    let sub = "CLASS Sub INHERITS Base:\n    METHOD PUBLIC VOID Handle():\n    END METHOD.\n    \
        METHOD PUBLIC VOID Wire():\n        THIS-OBJECT:Changed:Subscribe(Handle).\n        \
        Changed:Unsubscribe(Handle).\n        Base:Reset:Subscribe(Handle).\n    \
        END METHOD.\nEND CLASS.\n";
    let user = "DEFINE VARIABLE s AS CLASS Sub NO-UNDO.\ns = NEW Sub().\n\
        s:Changed:Subscribe(s:Handle).\nSub:Reset:Subscribe(s:Handle).\n";
    let files = [("Base.cls", base), ("Sub.cls", sub), ("use.p", user)];
    for (needle, old, new) in [
        ("Changed SIGNATURE", "Changed", "Moved"),
        ("Reset SIGNATURE", "Reset", "Cleared"),
    ] {
        let after = edited(&files, "Base.cls", needle, new);
        assert_replaced(&files, &after, old, new);
    }
}

#[test]
fn an_interface_event_and_an_abstract_event_are_renamed_with_their_implementations() {
    let iface = "INTERFACE INotify:\n    DEFINE PUBLIC EVENT Changed SIGNATURE VOID ().\n\
        END INTERFACE.\n";
    let base = "CLASS Base ABSTRACT IMPLEMENTS INotify:\n    \
        DEFINE PUBLIC ABSTRACT EVENT Closed SIGNATURE VOID ().\n    \
        DEFINE PUBLIC EVENT Changed SIGNATURE VOID ().\nEND CLASS.\n";
    let user = "DEFINE VARIABLE n AS CLASS INotify NO-UNDO.\n\
        DEFINE VARIABLE b AS CLASS Base NO-UNDO.\nn = b.\n\
        n:Changed:Subscribe(THIS-PROCEDURE, \"onIt\").\n\
        b:Closed:Subscribe(THIS-PROCEDURE, \"onIt\").\nPROCEDURE onIt:\nEND PROCEDURE.\n";
    let files = [("INotify.cls", iface), ("Base.cls", base), ("use.p", user)];
    for (main, needle, old, new) in [
        ("INotify.cls", "Changed SIGNATURE", "Changed", "Moved"),
        ("Base.cls", "Changed SIGNATURE", "Changed", "Moved"),
        ("Base.cls", "Closed SIGNATURE", "Closed", "Shut"),
        ("use.p", "Closed:Subscribe", "Closed", "Shut"),
    ] {
        let after = edited(&files, main, needle, new);
        assert_replaced(&files, &after, old, new);
    }
}

#[test]
fn a_variable_that_has_the_name_of_an_event_is_not_renamed_with_it() {
    let publisher = "CLASS Pub:\n    DEFINE PUBLIC EVENT Changed SIGNATURE VOID ().\n    \
        METHOD PUBLIC VOID Fire():\n        THIS-OBJECT:Changed:Publish().\n    END METHOD.\n    \
        METHOD PUBLIC VOID Other():\n        DEFINE VARIABLE Changed AS CLASS Sub NO-UNDO.\n        \
        Changed:Publish().\n    END METHOD.\nEND CLASS.\n";
    let sub = "CLASS Sub:\n    METHOD PUBLIC VOID Publish():\n    END METHOD.\nEND CLASS.\n";
    let files = [("Pub.cls", publisher), ("Sub.cls", sub)];
    let after = edited(&files, "Pub.cls", "Changed SIGNATURE", "Moved");
    let expected = publisher
        .replace("EVENT Changed", "EVENT Moved")
        .replace("THIS-OBJECT:Changed", "THIS-OBJECT:Moved");
    assert_eq!(after["Pub.cls"], expected);
}

#[test]
fn an_event_that_reflection_can_name_is_warned_of() {
    let user = "DEFINE VARIABLE p AS CLASS Pub NO-UNDO.\np = NEW Pub().\n\
        MESSAGE p:GetClass():GetEvent(\"Changed\").\n";
    warned_in(
        &[("Pub.cls", PUBLISHER), ("use.p", user)],
        "Pub.cls",
        ("Changed SIGNATURE", 0),
        "Moved",
        &["use.p:3: a string holds `Changed`"],
    );
}

const EVENT_BASE: &str = "CLASS app.EventBase ABSTRACT:\n\
    \x20   DEFINE PUBLIC ABSTRACT EVENT Changed SIGNATURE VOID (INPUT i AS INTEGER).\n\
    END CLASS.\n";

const EVENT_OVERRIDE: &str = "CLASS app.EventDerived INHERITS app.EventBase:\n\
    \x20   DEFINE PUBLIC OVERRIDE EVENT Changed VOID (INPUT i AS INTEGER).\n\
    END CLASS.\n";

const EVENT_IFACE: &str = "INTERFACE app.ISaved:\n\
    \x20   DEFINE PUBLIC EVENT Saved VOID ().\n\
    END INTERFACE.\n";

const EVENT_IMPL: &str = "CLASS app.Saver IMPLEMENTS app.ISaved:\n\
    \x20   DEFINE PUBLIC EVENT Saved VOID ().\n\
    END CLASS.\n";

#[test]
fn an_event_is_renamed_with_the_event_that_overrides_or_implements_it() {
    let ws = Workspace::new(&[
        ("app/EventBase.cls", EVENT_BASE),
        ("app/EventDerived.cls", EVENT_OVERRIDE),
        ("app/ISaved.cls", EVENT_IFACE),
        ("app/Saver.cls", EVENT_IMPL),
    ]);
    let mut session = Session::start(&ws.root);
    for (file, text, name) in [
        ("app/EventBase.cls", EVENT_BASE, "Changed"),
        ("app/EventDerived.cls", EVENT_OVERRIDE, "Changed"),
        ("app/ISaved.cls", EVENT_IFACE, "Saved"),
        ("app/Saver.cls", EVENT_IMPL, "Saved"),
    ] {
        let path = ws.path(file);
        session.open(&path, text);
        let needle = format!("{name} ");
        let files = renamed(&mut session, &path, text, &needle, 0, "Renamed");
        assert_eq!(files.len(), 2, "{file}: {files:?}");
        for new_text in files.values() {
            assert!(new_text.contains("EVENT Renamed "), "{file}: {new_text}");
        }
    }
}

// What OpenEdge 12.8.9 compiles decides which new names are refused.

#[test]
fn a_private_member_may_take_the_name_of_a_private_member_of_a_superclass() {
    let base = "CLASS Base:\n    DEFINE PRIVATE VARIABLE amount AS INTEGER NO-UNDO.\n    \
        METHOD PRIVATE VOID Bar():\n    END METHOD.\nEND CLASS.\n";
    let sub = "CLASS Sub INHERITS Base:\n    DEFINE PRIVATE VARIABLE total AS INTEGER NO-UNDO.\n    \
        METHOD PRIVATE VOID Foo():\n    END METHOD.\nEND CLASS.\n";
    let files = [("Base.cls", base), ("Sub.cls", sub)];
    for (needle, old, new) in [("total AS", "total", "amount"), ("Foo()", "Foo", "Bar")] {
        let after = edited(&files, "Sub.cls", needle, new);
        assert_eq!(after["Base.cls"], base, "{needle}");
        assert_eq!(after["Sub.cls"], sub.replace(old, new), "{needle}");
    }
}

#[test]
fn a_data_member_may_take_the_name_of_a_method_of_its_hierarchy() {
    let base = "CLASS Base:\n    METHOD PUBLIC VOID Bar():\n    END METHOD.\nEND CLASS.\n";
    let sub = "CLASS Sub INHERITS Base:\n    DEFINE PUBLIC VARIABLE total AS INTEGER NO-UNDO.\n\
        END CLASS.\n";
    let files = [("Base.cls", base), ("Sub.cls", sub)];
    let after = edited(&files, "Sub.cls", "total AS", "Bar");
    assert_eq!(after["Base.cls"], base);
    assert_eq!(after["Sub.cls"], sub.replace("total", "Bar"));
}

#[test]
fn a_data_member_a_property_and_an_event_may_take_a_name_of_progress_lang_object() {
    let class = "CLASS Base:\n    DEFINE PUBLIC VARIABLE amount AS INTEGER NO-UNDO.\n    \
        DEFINE PUBLIC PROPERTY Caption AS CHARACTER NO-UNDO GET. SET.\n    \
        DEFINE PUBLIC EVENT Changed SIGNATURE VOID ().\nEND CLASS.\n";
    let user = "DEFINE VARIABLE b AS CLASS Base NO-UNDO.\nb = NEW Base().\n\
        MESSAGE b:amount b:Caption.\n";
    let other = "DEFINE VARIABLE o AS Progress.Lang.Object NO-UNDO.\nMESSAGE o:ToString().\n";
    let files = [("Base.cls", class), ("use.p", user), ("other.p", other)];
    for (needle, old) in [
        ("amount AS", "amount"),
        ("Caption AS", "Caption"),
        ("Changed SIGNATURE", "Changed"),
    ] {
        for new in ["ToString", "Clone"] {
            let after = edited(&files, "Base.cls", needle, new);
            assert_eq!(after["Base.cls"], class.replace(old, new), "{needle} {new}");
            assert_eq!(after["use.p"], user.replace(old, new), "{needle} {new}");
            // And back: the old name is one of `Progress.Lang.Object` now.
            let renamed = [
                ("Base.cls", after["Base.cls"].as_str()),
                ("use.p", after["use.p"].as_str()),
                ("other.p", other),
            ];
            let needle = needle.replace(old, new);
            let back = edited(&renamed, "Base.cls", &needle, old);
            assert_eq!(back["Base.cls"], class, "{needle}");
            assert_eq!(back["use.p"], user, "{needle}");
            assert_eq!(back["other.p"], other, "{needle}");
        }
    }
}

// `add` is a keyword and `+` is an operator: a call of a method `Add` is a
// call, with and without a qualifier.
#[test]
fn a_method_named_add_is_renamed_at_a_call_without_a_qualifier() {
    let class = "CLASS Cart:\n    DEFINE PUBLIC VARIABLE amount AS INTEGER NO-UNDO.\n    \
        METHOD PUBLIC VOID Add(n AS INTEGER):\n    END METHOD.\n    \
        METHOD PUBLIC VOID Fill():\n        Add(1).\n        add (+ amount).\n        \
        THIS-OBJECT:Add(amount + 1).\n    END METHOD.\nEND CLASS.\n";
    let user = "DEFINE VARIABLE c AS CLASS Cart NO-UNDO.\nc = NEW Cart().\nc:Add(+1).\n";
    let files = [("Cart.cls", class), ("use.p", user)];
    let after = edited(&files, "Cart.cls", "Add(n", "Put2");
    let expected = |text: &str| text.replace("Add(", "Put2(").replace("add (", "Put2 (");
    assert_eq!(after["Cart.cls"], expected(class));
    assert_eq!(after["use.p"], expected(user));
}

const INDEXED_PROPERTY: &str = "CLASS Holder:\n\
    \x20   DEFINE PUBLIC PROPERTY Names AS CHARACTER NO-UNDO EXTENT 3\n\
    \x20       GET(INPUT piAt AS INTEGER):\n\
    \x20           RETURN STRING(piAt) + STRING(piAt).\n\
    \x20       END GET.\n\
    \x20       SET(INPUT pcName AS CHARACTER, INPUT piAt AS INTEGER):\n\
    \x20           MESSAGE pcName piAt.\n\
    \x20       END SET.\n\
    END CLASS.\n";

#[test]
fn the_parameter_of_a_getter_is_renamed_and_found_in_the_getter_only() {
    let ws = Workspace::new(&[("Holder.cls", INDEXED_PROPERTY)]);
    let file = ws.path("Holder.cls");
    let mut session = Session::start(&ws.root);
    session.open(&file, INDEXED_PROPERTY);

    let hover = session.request(
        "textDocument/hover",
        position(&file, INDEXED_PROPERTY, "piAt)", 1),
    );
    let shown = hover["result"]["contents"]["value"]
        .as_str()
        .unwrap_or_else(|| panic!("no hover: {hover}"));
    assert!(
        shown.contains("piAt") && shown.contains("INTEGER"),
        "{shown}"
    );

    let mut params = position(&file, INDEXED_PROPERTY, "piAt)", 1);
    params["context"] = json!({"includeDeclaration": true});
    let found = session.request("textDocument/references", params);
    let lines: Vec<u64> = found["result"]
        .as_array()
        .unwrap_or_else(|| panic!("no references: {found}"))
        .iter()
        .map(|location| location["range"]["start"]["line"].as_u64().unwrap())
        .collect();
    assert_eq!(lines, [2, 3, 3], "{found}");

    let files = renamed(&mut session, &file, INDEXED_PROPERTY, "piAt)", 1, "piIndex");
    let text = &files[&file];
    assert_eq!(text.matches("piIndex").count(), 3, "{text}");
    assert_eq!(text.matches("piAt").count(), 2, "{text}");
}
