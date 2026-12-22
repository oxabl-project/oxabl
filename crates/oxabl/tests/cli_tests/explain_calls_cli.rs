//! `oxabl explain --calls`: the call map of one file.

use std::path::Path;
use std::process::{Command, Output};

use serde_json::Value;

const SCHEMA: &str = "ADD TABLE \"Order\"\n\nADD FIELD \"Num\" OF \"Order\" AS integer\n\nADD FIELD \"Total\" OF \"Order\" AS integer\n\nADD TABLE \"Item\"\n\nADD FIELD \"Num\" OF \"Item\" AS integer\n";

const CONFIG: &str = "[workspace]\nname = \"w\"\n[workspace.sources]\ninclude_paths = [\".\"]\n[workspace.schema]\nfiles = [\"schema.df\"]\n";

fn workspace(files: &[(&str, &str)]) -> tempfile::TempDir {
    let dir = tempfile::tempdir().unwrap();
    for (path, text) in [("oxabl.toml", CONFIG), ("schema.df", SCHEMA)]
        .iter()
        .chain(files)
    {
        std::fs::write(dir.path().join(path), text).unwrap();
    }
    dir
}

fn explain(root: &Path, arguments: &[&str]) -> Output {
    Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .arg("explain")
        .args(arguments)
        .env_remove("OXABL_DLC_SOURCES")
        .current_dir(root)
        .output()
        .unwrap()
}

fn text(root: &Path, file: &str) -> String {
    let output = explain(root, &["--calls", file]);
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    String::from_utf8(output.stdout).unwrap()
}

fn map(root: &Path, file: &str) -> Value {
    let output = explain(root, &["--calls", "--json", file]);
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    serde_json::from_slice(&output.stdout).unwrap()
}

fn routine<'a>(map: &'a Value, id: &str) -> &'a Value {
    map["routines"]
        .as_array()
        .unwrap()
        .iter()
        .find(|routine| routine["id"] == id)
        .unwrap_or_else(|| panic!("no routine {id}: {map:#}"))
}

/// Each row of `list` as its `key` fields and its lines: `a b @1,2`.
fn rows(routine: &Value, list: &str, keys: &[&str]) -> Vec<String> {
    routine[list]
        .as_array()
        .unwrap()
        .iter()
        .map(|row| {
            let words: Vec<String> = keys
                .iter()
                .filter_map(|key| match &row[*key] {
                    Value::String(word) => Some(word.clone()),
                    Value::Array(words) => Some(
                        words
                            .iter()
                            .map(|word| word.as_str().unwrap())
                            .collect::<Vec<_>>()
                            .join("+"),
                    ),
                    Value::Bool(true) => Some((*key).to_string()),
                    _ => None,
                })
                .collect();
            let lines: Vec<String> = row["lines"]
                .as_array()
                .unwrap()
                .iter()
                .map(|line| line.to_string())
                .collect();
            format!("{} @{}", words.join(" "), lines.join(","))
        })
        .collect()
}

const CLASS: &str = r#"CLASS Orders:
  DEFINE TEMP-TABLE ttLine FIELD Num AS INTEGER.
  DEFINE BUFFER bOrder FOR Order.
  METHOD PUBLIC VOID Recalc():
    Helper().
    THIS-OBJECT:Helper().
    FIND FIRST Order NO-LOCK.
    FOR EACH ttLine:
      DISPLAY ttLine.Num.
    END.
  END METHOD.
  METHOD PRIVATE VOID Helper():
    CREATE ttLine.
    ttLine.Num = 1.
    FIND FIRST bOrder EXCLUSIVE-LOCK.
    bOrder.Total = 2.
    RELEASE bOrder.
  END METHOD.
  METHOD PUBLIC VOID Lonely():
    DEFINE BUFFER bLocal FOR Item.
    FIND FIRST bLocal NO-LOCK.
    IF CAN-FIND(FIRST ttLine) THEN Recalc().
    IF CAN-FIND(FIRST Item) THEN Recalc().
  END METHOD.
END CLASS.
"#;

#[test]
fn each_method_lists_its_callees_and_callers_with_lines() {
    let dir = workspace(&[("Orders.cls", CLASS)]);
    let map = map(dir.path(), "Orders.cls");
    assert_eq!(map["version"], 1);
    assert_eq!(map["coordinates"], "file-lines");
    let ids: Vec<&str> = map["routines"]
        .as_array()
        .unwrap()
        .iter()
        .map(|routine| routine["id"].as_str().unwrap())
        .collect();
    // The file level of a class runs nothing, so it has no row.
    assert_eq!(ids, ["method:Recalc", "method:Helper", "method:Lonely"]);
    let recalc = routine(&map, "method:Recalc");
    assert_eq!(recalc["line"], 4);
    assert_eq!(rows(recalc, "calls", &["id"]), ["method:Helper @5,6"]);
    assert_eq!(rows(recalc, "called_by", &["id"]), ["method:Lonely @22,23"]);
    let helper = routine(&map, "method:Helper");
    assert_eq!(rows(helper, "called_by", &["id"]), ["method:Recalc @5,6"]);
    assert_eq!(rows(helper, "calls", &["id"]), [] as [&str; 0]);
}

#[test]
fn each_method_lists_the_shared_buffers_it_touches() {
    let dir = workspace(&[("Orders.cls", CLASS)]);
    let map = map(dir.path(), "Orders.cls");
    let keys = ["kind", "name", "table", "access"];
    assert_eq!(
        rows(routine(&map, "method:Recalc"), "buffers", &keys),
        [
            "buffer Order Order position+read @7",
            "temp-table ttLine ttLine position+read @8,9",
        ]
    );
    assert_eq!(
        rows(routine(&map, "method:Helper"), "buffers", &keys),
        [
            "temp-table ttLine ttLine position+write @13,14",
            "buffer bOrder Order position+read+write @15,16,17",
        ]
    );
    // A local buffer is no shared state, and `CAN-FIND` of a database table
    // reads with a buffer of its own. `CAN-FIND` of a temp-table reads it.
    assert_eq!(
        rows(routine(&map, "method:Lonely"), "buffers", &keys),
        ["temp-table ttLine ttLine read @22"]
    );
}

#[test]
fn the_text_form_prints_each_routine() {
    let dir = workspace(&[("Orders.cls", CLASS)]);
    let text = text(dir.path(), "Orders.cls");
    for expected in [
        "Orders.cls (file lines)",
        "method Recalc @4",
        "  calls: Helper @5,6",
        "  called by: Lonely @22,23",
        "  buffer Order (Order): position, read @7",
        "  temp-table ttLine: position, read @8,9",
        "method Helper @12",
        "  buffer bOrder (Order): position, read, write @15,16,17",
    ] {
        assert!(
            text.lines().any(|line| line == expected),
            "{expected}\n{text}"
        );
    }
}

const PROGRAM: &str = r#"DEFINE VARIABLE h AS HANDLE NO-UNDO.
DEFINE VARIABLE o AS Progress.Lang.Object NO-UNDO.
DEFINE VARIABLE n AS CHARACTER NO-UNDO.
RUN local.
RUN other.p.
RUN lib.p PERSISTENT SET h.
RUN entry IN h.
RUN VALUE(n).
o = NEW pkg.Thing().
o:toString().
PROCEDURE local:
  RUN other.p.
  DISPLAY twice(1).
END PROCEDURE.
FUNCTION twice RETURNS INTEGER (i AS INTEGER):
  RUN local.
  RETURN i * 2.
END FUNCTION.
PROCEDURE shared:
  DEFINE PARAMETER BUFFER bItem FOR Item.
  FIND FIRST bItem NO-LOCK.
  RUN local.
END PROCEDURE.
"#;

#[test]
fn programs_classes_and_unresolved_calls_are_listed_apart() {
    let dir = workspace(&[("main.p", PROGRAM)]);
    let map = map(dir.path(), "main.p");
    let main = routine(&map, "main");
    assert_eq!(main["name"], Value::Null);
    assert_eq!(rows(main, "calls", &["id"]), ["procedure:local @4"]);
    assert_eq!(
        rows(main, "programs", &["name", "procedure", "kind"]),
        [
            "other.p run @5",
            "lib.p persistent @6",
            "lib.p entry run @7",
        ]
    );
    assert_eq!(rows(main, "classes", &["name"]), ["pkg.Thing @9"]);
    assert_eq!(
        rows(main, "unresolved", &["name", "reason"]),
        ["dynamic @8", "toString method @10"]
    );
    let local = routine(&map, "procedure:local");
    assert_eq!(rows(local, "calls", &["id"]), ["function:twice @13"]);
    assert_eq!(
        rows(local, "called_by", &["id"]),
        ["main @4", "function:twice @16", "procedure:shared @22"]
    );
    // A buffer parameter is the caller's record, not state of the file.
    assert_eq!(
        rows(routine(&map, "procedure:shared"), "buffers", &["name"]),
        [] as [&str; 0]
    );
}

#[test]
fn overloads_have_their_own_ids_and_a_call_by_name_reaches_each() {
    let source = "CLASS Orders:\n  METHOD PUBLIC VOID Add(i AS INTEGER):\n  END METHOD.\n  METHOD PUBLIC VOID Add(c AS CHARACTER):\n  END METHOD.\n  METHOD PUBLIC VOID Use():\n    Add(1).\n  END METHOD.\nEND CLASS.\n";
    let dir = workspace(&[("Orders.cls", source)]);
    let map = map(dir.path(), "Orders.cls");
    assert_eq!(
        rows(routine(&map, "method:Use"), "calls", &["id", "one_of"]),
        ["method:Add one_of @7", "method:Add#2 one_of @7"]
    );
    assert_eq!(routine(&map, "method:Add#2")["line"], 4);
}

#[test]
fn a_line_selects_one_routine_with_its_callers() {
    let dir = workspace(&[("Orders.cls", CLASS)]);
    let map = map(dir.path(), "Orders.cls:13");
    assert_eq!(map["routines"].as_array().unwrap().len(), 1);
    let helper = routine(&map, "method:Helper");
    assert_eq!(rows(helper, "called_by", &["id"]), ["method:Recalc @5,6"]);
}

#[test]
fn a_routine_of_an_include_names_the_include_and_the_line_of_its_reference() {
    let dir = workspace(&[
        ("main.p", "/* one */\n{procs.i}\nRUN inc.\n"),
        (
            "procs.i",
            "\n\nPROCEDURE inc:\n  RUN other.p.\nEND PROCEDURE.\n",
        ),
    ]);
    let map = map(dir.path(), "main.p");
    let inc = routine(&map, "procedure:inc");
    assert_eq!(inc["line"], 2);
    assert_eq!(inc["include"]["line"], 3);
    assert!(
        inc["include"]["file"]
            .as_str()
            .unwrap()
            .ends_with("procs.i")
    );
    assert_eq!(rows(inc, "programs", &["name"]), ["other.p @2"]);
    assert_eq!(rows(inc, "called_by", &["id"]), ["main @3"]);
}

#[test]
fn a_file_with_missing_text_says_that_the_map_is_incomplete() {
    let dir = workspace(&[("main.p", "{absent.i}\nPROCEDURE p:\nEND PROCEDURE.\n")]);
    let map = map(dir.path(), "main.p");
    assert_eq!(map["incomplete"], serde_json::json!(["unexpanded-include"]));
    assert!(text(dir.path(), "main.p").contains("incomplete: unexpanded-include"));
    std::fs::write(dir.path().join("whole.p"), "RUN other.p.\n").unwrap();
    let whole = self::map(dir.path(), "whole.p");
    assert_eq!(whole["incomplete"], serde_json::json!([]));
}

const FORMS: &str = r#"DEFINE TEMP-TABLE ttOld FIELD Num AS INTEGER.
DEFINE TEMP-TABLE ttNew FIELD Num AS INTEGER.
DEFINE BUFFER bOrder FOR Order.
DEFINE TEMP-TABLE ttOnly FIELD Num AS INTEGER.
PROCEDURE copies:
  BUFFER-COPY ttOld TO ttNew.
END PROCEDURE.
PROCEDURE empties:
  EMPTY TEMP-TABLE ttOld.
  EMPTY TEMP-TABLE ttOnly NO-ERROR.
END PROCEDURE.
PROCEDURE locks:
  FIND FIRST bOrder EXCLUSIVE-LOCK.
END PROCEDURE.
PROCEDURE passes:
  RUN other.p (BUFFER bOrder).
END PROCEDURE.
PROCEDURE scopes:
  DO FOR bOrder, ttNew:
  END.
END PROCEDURE.
PROCEDURE deletes:
  FOR EACH ttOld:
    DELETE ttOld.
  END.
  VALIDATE bOrder.
END PROCEDURE.
PROCEDURE releases:
  RELEASE bOrder.
END PROCEDURE.
PROCEDURE raws:
  RAW-TRANSFER bOrder TO bOrder.
END PROCEDURE.
"#;

#[test]
fn each_statement_form_gives_its_access() {
    let dir = workspace(&[("forms.p", FORMS)]);
    let map = map(dir.path(), "forms.p");
    let buffers = |id| rows(routine(&map, id), "buffers", &["name", "access"]);
    assert_eq!(
        buffers("procedure:copies"),
        ["ttNew write @6", "ttOld read @6"]
    );
    assert_eq!(
        buffers("procedure:empties"),
        ["ttOld write @9", "ttOnly write @10"]
    );
    // The exclusive lock is no write of the record.
    assert_eq!(buffers("procedure:locks"), ["bOrder position+read @13"]);
    assert_eq!(buffers("procedure:passes"), ["bOrder passed @16"]);
    // `DO FOR` sets the scope of the buffer and reads nothing.
    assert_eq!(buffers("procedure:scopes"), [] as [&str; 0]);
    assert_eq!(
        buffers("procedure:deletes"),
        ["ttOld position+read+write @23,24", "bOrder read @26"]
    );
    assert_eq!(buffers("procedure:releases"), ["bOrder position @29"]);
    // A statement that the model does not know may change the record.
    assert_eq!(buffers("procedure:raws"), ["bOrder unmodelled @32"]);
    assert_eq!(
        routine(&map, "procedure:raws")["incomplete"],
        serde_json::json!(["skipped-statement"])
    );
}

#[test]
fn a_call_to_a_method_with_no_body_is_unresolved() {
    let shape = "CLASS Shape ABSTRACT:\n  METHOD PUBLIC ABSTRACT VOID Draw().\n  METHOD PUBLIC VOID Show():\n    Draw().\n  END METHOD.\nEND CLASS.\n";
    let dir = workspace(&[("Shape.cls", shape)]);
    let map = map(dir.path(), "Shape.cls");
    let show = routine(&map, "method:Show");
    assert_eq!(rows(show, "calls", &["id"]), [] as [&str; 0]);
    assert_eq!(
        rows(show, "unresolved", &["name", "reason"]),
        ["Draw no-routine @4"]
    );
}

#[test]
fn a_map_that_can_miss_calls_says_why() {
    let many = "PROCEDURE p:\nEND PROCEDURE.\n".to_string() + &"RUN p.\n".repeat(20_001);
    let dir = workspace(&[("broken.p", "RUN local.\nDEFINE ) .\n"), ("many.p", &many)]);
    let broken = map(dir.path(), "broken.p");
    assert_eq!(broken["incomplete"], serde_json::json!(["recovered-parse"]));
    let many = map(dir.path(), "many.p");
    assert_eq!(many["incomplete"], serde_json::json!(["too-many-calls"]));
}

#[test]
fn a_call_through_the_name_of_the_class_stays_in_the_file() {
    let class = "CLASS app.Stat:\n  METHOD PUBLIC STATIC VOID Twice():\n  END METHOD.\n  METHOD PUBLIC VOID Use():\n    Stat:Twice().\n    app.Stat:Twice().\n    other.Stat:Twice().\n    Stat:Inherited().\n  END METHOD.\nEND CLASS.\n";
    let dir = workspace(&[("Stat.cls", class)]);
    let map = map(dir.path(), "Stat.cls");
    let user = routine(&map, "method:Use");
    assert_eq!(rows(user, "calls", &["id"]), ["method:Twice @5,6"]);
    assert_eq!(
        rows(user, "unresolved", &["name", "reason"]),
        ["Twice method @7", "Inherited method @8"]
    );
}
