//! `textDocument/prepareRename` and `textDocument/rename` through the real
//! `oxabl lsp` and its daemon (`docs/design/rename.md`): each kind of name that
//! a rename supports, the edits across files and includes, and each reason that
//! makes a rename refuse. A rename that refuses must make no edit.

#![cfg(unix)]

#[path = "lsp/session.rs"]
mod session;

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
        let root = dir.path().canonicalize().unwrap();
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
            by_file.push((
                PathBuf::from(uri.trim_start_matches("file://")),
                edits.as_array().unwrap().clone(),
            ));
        }
    }
    if let Some(changes) = result["documentChanges"].as_array() {
        for change in changes {
            by_file.push((
                PathBuf::from(
                    change["textDocument"]["uri"]
                        .as_str()
                        .unwrap()
                        .trim_start_matches("file://"),
                ),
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
fn a_database_table_or_field_is_not_renamed_and_a_clashing_name_is_refused() {
    let ws = Workspace::configured(SHOP_CONFIG, &[("db/shop.df", SHOP), ("r.p", READS)]);
    let file = ws.path("r.p");
    let mut session = Session::start(&ws.root);
    session.open(&file, READS);
    let message = refused(&mut session, &file, READS, "Item NO-LOCK", 0, "Thing");
    assert!(message.contains("database table"), "{message}");
    let message = refused(&mut session, &file, READS, "ItemNum", 0, "Number");
    assert!(message.contains("database table or field"), "{message}");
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

const DYNAMIC: &str = "DEFINE VARIABLE cName AS CHARACTER NO-UNDO.\n\
    RUN VALUE(cName).\n";
const DYNAMIC_FUNCTION: &str = "DEFINE VARIABLE cName AS CHARACTER NO-UNDO.\n\
    MESSAGE DYNAMIC-FUNCTION(cName).\n";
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
fn a_dynamic_call_that_can_reach_the_name_makes_the_rename_refuse() {
    let ws = Workspace::new(&[
        ("lib.p", LIB),
        ("main.p", MAIN),
        ("dynamic.p", DYNAMIC),
        ("f.p", FUNCTIONS),
        ("dynamic-fn.p", DYNAMIC_FUNCTION),
    ]);
    let main = ws.path("main.p");
    let mut session = Session::start(&ws.root);
    session.open(&main, MAIN);
    let message = refused(&mut session, &main, MAIN, "doWork IN", 0, "doTask");
    assert!(message.contains("RUN VALUE"), "{message}");

    let f = ws.path("f.p");
    session.open(&f, FUNCTIONS);
    let message = refused(&mut session, &f, FUNCTIONS, "fnTwice(3)", 0, "fnDouble");
    assert!(message.contains("DYNAMIC-FUNCTION"), "{message}");

    // A local name is out of reach of a dynamic call in another unit.
    let files = renamed(&mut session, &main, MAIN, "hLib AS", 0, "hLibrary");
    assert!(files[&main].contains("RUN doWork IN hLibrary."));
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

const STRINGS: &str = "DEFINE TEMP-TABLE ttEmp NO-UNDO\n\
    \x20   FIELD empName AS CHARACTER.\n\
    DEFINE VARIABLE hBuf AS HANDLE NO-UNDO.\n\
    hBuf = BUFFER ttEmp:HANDLE.\n\
    MESSAGE hBuf:BUFFER-FIELD(\"empName\"):BUFFER-VALUE.\n";

#[test]
fn a_name_in_a_string_makes_the_rename_refuse() {
    let ws = Workspace::new(&[("s.p", STRINGS)]);
    let file = ws.path("s.p");
    let mut session = Session::start(&ws.root);
    session.open(&file, STRINGS);
    let message = refused(&mut session, &file, STRINGS, "empName AS", 0, "fullName");
    assert!(message.contains("string"), "{message}");
    // The variable is not named in any string.
    let files = renamed(&mut session, &file, STRINGS, "hBuf AS", 0, "hBuffer");
    assert!(files[&file].contains("hBuffer = BUFFER"));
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
fn a_program_and_a_class_are_not_renamed() {
    let class = "CLASS app.Calc:\n\
        \x20   METHOD PUBLIC INTEGER Add():\n\
        \x20       RETURN 1.\n\
        \x20   END METHOD.\n\
        END CLASS.\n";
    let user = "DEFINE VARIABLE oCalc AS CLASS app.Calc NO-UNDO.\n\
        oCalc = NEW app.Calc().\n\
        RUN lib.p.\n";
    let ws = Workspace::new(&[("app/Calc.cls", class), ("lib.p", LIB), ("u.p", user)]);
    let file = ws.path("u.p");
    let mut session = Session::start(&ws.root);
    session.open(&file, user);
    let message = refused(&mut session, &file, user, "lib.p", 0, "other");
    assert!(message.contains("is a program"), "{message}");
    let message = refused(&mut session, &file, user, "Calc()", 0, "Other");
    assert!(message.contains("is a class"), "{message}");
}

#[test]
fn a_shared_variable_and_a_file_that_cannot_be_read_make_the_rename_refuse() {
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

    // An encrypted program cannot be read, and can run anything.
    let mut encrypted = vec![0x13, 0x59, 0x2f, 0x25, 0x07, 0x09, 0x31, 0x49, 0x3b, 0x25];
    let mut state = 0x2545_f491_4f6c_dd1d_u64;
    for _ in 0..400 {
        state ^= state << 13;
        state ^= state >> 7;
        state ^= state << 17;
        encrypted.push((state >> 24) as u8);
    }
    std::fs::write(ws.path("enc.p"), encrypted).unwrap();
    let main = ws.path("main.p");
    let mut session = Session::start(&ws.root);
    session.open(&main, MAIN);
    let message = refused(&mut session, &main, MAIN, "doWork IN", 0, "doTask");
    assert!(message.contains("could not be analysed"), "{message}");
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
    let ws = Workspace::new(&[("a.p", LOCALS), ("lib.p", LIB), ("dynamic.p", DYNAMIC)]);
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
            .contains("RUN VALUE"),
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
