//! `textDocument/completion` of types after `AS`, `NEW`, `INHERITS` and the
//! other type positions, with the `USING` edit, through the real `oxabl lsp`
//! (`docs/design/completion.md`, "Types" and "The `USING` edit").
//!
//! The class listing is made on a worker thread, so a request that comes
//! first can miss the classes: a test asks again until the class it needs is
//! in the list. All fixtures are synthetic ABL.

use crate::session;

use crate::completion;

use crate::common::wait;

use completion::{Answer, CLASS, Case, Files, KEYWORD, List, Ws, label, new_text};
use serde_json::{Value, json};

const INTERFACE: u64 = 8;
const MODULE: u64 = 9;
const ENUM: u64 = 13;

const UTIL: &str = "CLASS app.Util:
END CLASS.
";

const PART: &str = "CLASS app.Part:
END CLASS.
";

const COLOR: &str = "ENUM app.Color:
    DEFINE ENUM Red Green Blue.
END ENUM.
";

fn files(case: Case) -> Files {
    Files::config_a(case)
        .shapes()
        .file("lib/app/Util.cls", UTIL)
        .file("lib/app/Part.cls", PART)
        .file("lib/app/Color.cls", COLOR)
        // The same simple name as `app.Util`.
        .file("lib/other/Util.cls", "CLASS other.Util:\nEND CLASS.\n")
        // A type of the root of an include path.
        .file("lib/Helper.cls", "CLASS Helper:\nEND CLASS.\n")
        // An include reference before the header: no kind is known.
        .file("lib/app/Odd.cls", "{inc.i}\nCLASS app.Odd:\nEND CLASS.\n")
        // The declared name is not the path.
        .file("lib/app/Wrong.cls", "CLASS elsewhere.Wrong:\nEND CLASS.\n")
}

/// Ask at the `|` of `marked` in `file` until the list holds an item named
/// `wanted`: the class listing comes from a worker thread.
#[track_caller]
fn until(ws: &mut Ws, file: &str, marked: &str, trigger: Option<&str>, wanted: &str) -> Answer {
    let cursor = ws.open_marked(file, marked);
    let mut last = None;
    wait::poll(|| {
        let answer = ws.complete_at(file, cursor, trigger);
        let found = match &answer {
            Answer::List(list) => list.items.iter().any(|item| label(item) == wanted),
            Answer::Null => false,
        };
        last = Some(answer);
        found
    });
    last.expect("one answer")
}

/// Ask until the listing of the include paths is whole: a dotted word that no
/// package has gives `null` then, and an incomplete empty list before.
#[track_caller]
fn wait_for_whole_listing(ws: &mut Ws) {
    wait::until("the listing is whole", || {
        let answer = ws.complete_trigger("whole.p", "x = NEW nopackage.|", ".");
        matches!(answer, Answer::Null)
    });
}

fn has(list: &List, name: &str) -> bool {
    list.items.iter().any(|item| label(item) == name)
}

#[track_caller]
fn item<'a>(list: &'a List, name: &str) -> &'a Value {
    list.items
        .iter()
        .find(|item| label(item) == name)
        .unwrap_or_else(|| panic!("no item `{name}` in {}", list.summary()))
}

/// The additional edits of an item: line, character and text of each insert.
fn edits(item: &Value) -> Vec<(u64, u64, String)> {
    item["additionalTextEdits"]
        .as_array()
        .map(|edits| {
            edits
                .iter()
                .map(|edit| {
                    assert_eq!(edit["range"]["start"], edit["range"]["end"], "an insert");
                    (
                        edit["range"]["start"]["line"].as_u64().unwrap(),
                        edit["range"]["start"]["character"].as_u64().unwrap(),
                        edit["newText"].as_str().unwrap().to_string(),
                    )
                })
                .collect()
        })
        .unwrap_or_default()
}

fn replace_start(item: &Value) -> u64 {
    let edit = &item["textEdit"];
    let range = if edit.get("replace").is_some() {
        &edit["replace"]
    } else {
        &edit["range"]
    };
    range["start"]["character"].as_u64().expect("a range start")
}

fn command(item: &Value) -> Option<&str> {
    item["command"]["command"].as_str()
}

/// T1: the data types of a declaration, and `BLOB` and `CLOB` only in a
/// field.
#[test]
fn as_in_a_declaration_gives_the_data_types() {
    let mut ws = files(Case::Upper).start();
    let answer = ws.complete("t.p", "DEFINE VARIABLE o AS |");
    let list = answer.list();
    for name in [
        "CHARACTER",
        "INTEGER",
        "INT64",
        "DECIMAL",
        "LOGICAL",
        "DATE",
    ] {
        let found = item(list, name);
        assert_eq!(found["kind"], json!(KEYWORD));
        assert_eq!(found["detail"], json!("data type"));
    }
    list.lacks(&["BLOB", "CLOB", "VOID"]);
    assert!(list.incomplete, "built-in classes are not listed");
    let field = ws.complete("t2.p", "DEFINE TEMP-TABLE tt FIELD f AS |");
    field
        .list()
        .contains(KEYWORD, &["BLOB", "CLOB", "CHARACTER"]);
    let param = ws.complete("t3.p", "PROCEDURE p:\n  DEFINE INPUT PARAMETER n AS |");
    param.list().contains(KEYWORD, &["LONGCHAR", "COM-HANDLE"]);
    let returns = ws.complete("t4.p", "FUNCTION f RETURNS |");
    returns.list().contains(KEYWORD, &["CHARACTER"]);
}

/// T2: the header of a method gives `VOID`; a position that takes no data
/// type gives none.
#[test]
fn the_return_type_of_a_method_gives_void_and_the_other_positions_give_no_data_type() {
    let mut ws = files(Case::Upper).start();
    let class = "CLASS app.Host:\n    METHOD PUBLIC |";
    ws.complete("app/Host.cls", class)
        .list()
        .contains(KEYWORD, &["VOID", "INTEGER"]);
    for (name, marked) in [
        ("a.p", "x = NEW |"),
        ("b.p", "DEFINE VARIABLE o AS CLASS |"),
        ("c.p", "x = CAST(y, |"),
        ("d.p", "IF TYPE-OF(y, |"),
        ("e.p", "CATCH e AS |"),
        ("f.p", "CLASS app.Foo INHERITS |"),
        ("g.p", "CLASS app.Foo IMPLEMENTS |"),
        ("h.p", "USING |"),
    ] {
        let answer = ws.complete(name, marked);
        answer.list().has_no_kind(KEYWORD);
    }
}

/// T3: a type of another package is offered by its simple name and adds a
/// `USING` at the start of the line of the first statement.
#[test]
fn a_type_of_another_package_adds_a_using_line() {
    let mut ws = files(Case::Upper).start();
    let answer = until(&mut ws, "t.p", "DEFINE VARIABLE o AS Pa|", None, "Part");
    let part = item(answer.list(), "Part");
    assert_eq!(part["kind"], json!(CLASS));
    assert_eq!(part["detail"], json!("app.Part"));
    assert_eq!(new_text(part), "Part");
    assert_eq!(edits(part), vec![(0, 0, "USING app.Part.\n".to_string())]);
    assert!(answer.list().incomplete);
}

/// T4: the first statement is after a header comment.
#[test]
fn the_using_line_goes_before_the_first_statement_after_a_header_comment() {
    let mut ws = files(Case::Upper).start();
    let marked = "/* header\n   comment */\n\nDEFINE VARIABLE o AS Pa|";
    let answer = until(&mut ws, "t.p", marked, None, "Part");
    assert_eq!(
        edits(item(answer.list(), "Part")),
        vec![(3, 0, "USING app.Part.\n".to_string())]
    );
}

/// T5: the edit goes after the last `USING`, in the line break of the file.
#[test]
fn the_using_line_goes_after_the_last_using_statement() {
    let mut ws = files(Case::Upper).start();
    let marked = "USING app.Color.\nUSING app.shapes.Shape.\nDEFINE VARIABLE o AS Pa|";
    let answer = until(&mut ws, "t.p", marked, None, "Part");
    assert_eq!(
        edits(item(answer.list(), "Part")),
        vec![(1, 23, "\nUSING app.Part.".to_string())]
    );
    let marked = "USING app.Color.\r\nDEFINE VARIABLE o AS Pa|";
    let answer = until(&mut ws, "u.p", marked, None, "Part");
    assert_eq!(
        edits(item(answer.list(), "Part")),
        vec![(0, 16, "\r\nUSING app.Part.".to_string())]
    );
}

/// T6: the keyword of the edit is in the project's case.
#[test]
fn the_using_keyword_is_in_the_keyword_case() {
    let mut ws = files(Case::Lower).start();
    let answer = until(&mut ws, "t.p", "define variable o as Pa|", None, "Part");
    assert_eq!(
        edits(item(answer.list(), "Part")),
        vec![(0, 0, "using app.Part.\n".to_string())]
    );
}

/// T7: a type that a `USING` already imports needs no edit, and with no word
/// the types the file writes by a simple name come.
#[test]
fn an_imported_type_needs_no_edit() {
    let mut ws = files(Case::Upper).start();
    let marked = "USING app.Util.\nUSING app.shapes.*.\nDEFINE VARIABLE o AS |";
    let answer = until(&mut ws, "t.p", marked, None, "Circle");
    let list = answer.list();
    for name in ["Util", "Circle", "Shape", "IDrawable", "Helper"] {
        let found = item(list, name);
        assert_eq!(edits(found), vec![], "{name}");
        assert_eq!(new_text(found), name);
    }
    // Not imported: no word, no list of every type of the workspace.
    list.lacks(&["Part", "Color"]);
    assert_eq!(item(list, "Circle")["detail"], json!("app.shapes.Circle"));
    assert_eq!(item(list, "IDrawable")["kind"], json!(INTERFACE));
}

/// T8: the kinds of the items.
#[test]
fn the_kind_and_detail_of_a_type_follow_its_header() {
    let mut ws = files(Case::Upper).start();
    let answer = until(&mut ws, "t.p", "DEFINE VARIABLE o AS Co|", None, "Color");
    let list = answer.list();
    assert_eq!(item(list, "Color")["kind"], json!(ENUM));
    let answer = until(
        &mut ws,
        "u.p",
        "DEFINE VARIABLE o AS ID|",
        None,
        "IDrawable",
    );
    assert_eq!(item(answer.list(), "IDrawable")["kind"], json!(INTERFACE));
}

/// T9: a simple name that means another type is written qualified.
#[test]
fn a_simple_name_that_means_another_type_is_written_qualified() {
    let mut ws = files(Case::Upper).start();
    let marked = "USING app.Util.\nDEFINE VARIABLE o AS Ut|";
    let answer = until(&mut ws, "t.p", marked, None, "Util");
    let list = answer.list();
    let utils: Vec<&Value> = list
        .items
        .iter()
        .filter(|item| label(item) == "Util")
        .collect();
    assert_eq!(utils.len(), 2, "{}", list.summary());
    let imported = utils.iter().find(|i| i["detail"] == json!("app.Util"));
    let other = utils.iter().find(|i| i["detail"] == json!("other.Util"));
    let (imported, other) = (imported.expect("app.Util"), other.expect("other.Util"));
    assert_eq!((new_text(imported), edits(imported)), ("Util", vec![]));
    assert_eq!((new_text(other), edits(other)), ("other.Util", vec![]));
    // The class of the file counts too.
    let marked = "CLASS app.Host:\n    DEFINE VARIABLE o AS Ho|";
    let answer = until(&mut ws, "app/Host.cls", marked, None, "Host");
    assert_eq!(new_text(item(answer.list(), "Host")), "Host");
    assert_eq!(edits(item(answer.list(), "Host")), vec![]);
}

/// T10: an include file has no `USING` of its own.
#[test]
fn an_include_file_writes_the_type_qualified() {
    let mut ws = files(Case::Upper).start();
    let marked = "x = 1.\nDEFINE VARIABLE o AS Pa|";
    let answer = until(&mut ws, "lib/inc/decl.i", marked, None, "Part");
    let part = item(answer.list(), "Part");
    assert_eq!(new_text(part), "app.Part");
    assert_eq!(edits(part), vec![]);
}

/// T11: an include reference or a directive before the first statement: no
/// one can tell where a `USING` is valid.
#[test]
fn a_directive_or_an_include_before_the_first_statement_writes_the_type_qualified() {
    let mut ws = files(Case::Upper).start();
    for (file, marked) in [
        ("a.p", "&SCOPED-DEFINE k 1\nDEFINE VARIABLE o AS Pa|"),
        ("b.p", "{inc.i}\nx = 1.\nDEFINE VARIABLE o AS Pa|"),
    ] {
        let answer = until(&mut ws, file, marked, None, "Part");
        let part = item(answer.list(), "Part");
        assert_eq!(new_text(part), "app.Part", "{file}");
        assert_eq!(edits(part), vec![], "{file}");
    }
}

/// T12: `NEW` offers the classes that are not abstract.
#[test]
fn new_offers_the_classes_that_are_not_abstract() {
    let mut ws = files(Case::Upper).start();
    let answer = until(&mut ws, "t.p", "x = NEW C|", None, "Circle");
    let list = answer.list();
    list.contains(CLASS, &["Circle"]);
    list.lacks(&["Color"]);
    // The listing is made: `Circle` came. An abstract class and an interface
    // are no `NEW` target.
    let answer = ws.complete("u.p", "x = NEW S|");
    answer.list().lacks(&["Shape", "IDrawable"]);
    let answer = ws.complete("w.p", "x = NEW I|");
    answer.list().lacks(&["IDrawable"]);
    // A type whose header holds an include reference has no known kind.
    let answer = until(&mut ws, "v.p", "x = NEW O|", None, "Odd");
    let odd = item(answer.list(), "Odd");
    assert_eq!(odd["detail"], json!("kind not known"));
    assert_eq!(edits(odd).len(), 1);
}

/// T13: `INHERITS` offers classes, an interface that inherits offers
/// interfaces.
#[test]
fn inherits_offers_classes_and_an_interface_offers_interfaces() {
    let mut ws = files(Case::Upper).start();
    // The listing is made once a class has come.
    until(&mut ws, "a.p", "CLASS app.Foo INHERITS S|", None, "Shape");
    let answer = ws.complete("b.p", "CLASS app.Foo INHERITS C|");
    answer.list().contains(CLASS, &["Circle"]);
    answer.list().lacks(&["Color"]);
    ws.complete("c.p", "CLASS app.Foo INHERITS I|")
        .list()
        .lacks(&["IDrawable"]);
    let answer = ws.complete("d.p", "INTERFACE app.IFoo INHERITS I|");
    answer.list().contains(INTERFACE, &["IDrawable"]);
    ws.complete("e.p", "INTERFACE app.IFoo INHERITS S|")
        .list()
        .lacks(&["Shape"]);
    let marked = "INTERFACE app.IFoo INHERITS app.shapes.IDrawable, I|";
    let answer = ws.complete("f.p", marked);
    answer.list().contains(INTERFACE, &["IDrawable"]);
    let marked = "INTERFACE app.IFoo INHERITS app.shapes.IDrawable, S|";
    ws.complete("g.p", marked).list().lacks(&["Shape"]);
}

/// T14: `IMPLEMENTS` and each `,` after it offer interfaces.
#[test]
fn implements_offers_interfaces_after_each_comma() {
    let mut ws = files(Case::Upper).start();
    let answer = until(
        &mut ws,
        "a.p",
        "CLASS app.Foo IMPLEMENTS I|",
        None,
        "IDrawable",
    );
    assert_eq!(item(answer.list(), "IDrawable")["kind"], json!(INTERFACE));
    for (file, word) in [("b.p", "S"), ("c.p", "C"), ("d.p", "U")] {
        let marked = format!("CLASS app.Foo IMPLEMENTS {word}|");
        ws.complete(file, &marked)
            .list()
            .lacks(&["Shape", "Circle", "Color", "Util"]);
    }
    let marked = "CLASS app.Foo IMPLEMENTS app.shapes.IDrawable, I|";
    let answer = ws.complete("e.p", marked);
    answer.list().contains(INTERFACE, &["IDrawable"]);
    let marked = "CLASS app.Foo IMPLEMENTS app.shapes.IDrawable, S|";
    ws.complete("f.p", marked).list().lacks(&["Shape"]);
}

/// T15: `AS CLASS`, `CAST(x,` and `TYPE-OF(x,` offer every type; `CATCH e AS`
/// the classes.
#[test]
fn the_other_type_positions_offer_every_type() {
    let mut ws = files(Case::Upper).start();
    for (file, marked) in [
        ("a.p", "DEFINE VARIABLE o AS CLASS Co|"),
        ("b.p", "x = CAST(y, Co|"),
        ("c.p", "IF TYPE-OF(y, Co|"),
        ("e.p", "FUNCTION f RETURNS CLASS Co|"),
    ] {
        let answer = until(&mut ws, file, marked, None, "Color");
        assert_eq!(item(answer.list(), "Color")["kind"], json!(ENUM), "{file}");
    }
}

/// T16: a word with a `.` lists what is under its package, written
/// qualified, and a package asks for the next list.
#[test]
fn a_dotted_word_lists_the_packages_and_types_under_it() {
    let mut ws = files(Case::Upper).start();
    let answer = until(&mut ws, "t.p", "x = NEW app.|", Some("."), "app.Util");
    let list = answer.list();
    list.contains(CLASS, &["app.Util", "app.Part"]);
    let package = item(list, "app.shapes");
    assert_eq!(package["kind"], json!(MODULE));
    assert_eq!(package["detail"], json!("package"));
    assert_eq!(new_text(package), "app.shapes.");
    assert_eq!(command(package), Some("editor.action.triggerSuggest"));
    assert_eq!(edits(item(list, "app.Util")), vec![]);
    list.lacks(&["Util", "other.Util", "app.shapes.Circle", "app.Wrong"]);
    // The word is the whole dotted name.
    assert_eq!(replace_start(item(list, "app.Util")), 8);

    let answer = until(
        &mut ws,
        "u.p",
        "x = NEW app.shapes.C|",
        None,
        "app.shapes.Circle",
    );
    let list = answer.list();
    assert_eq!(
        new_text(item(list, "app.shapes.Circle")),
        "app.shapes.Circle"
    );
    list.lacks(&["app.shapes.Shape", "app.shapes.IDrawable", "app.Util"]);
}

/// T17: `USING` offers packages and types written qualified, and `pkg.*`.
#[test]
fn using_offers_packages_and_types_qualified() {
    let mut ws = files(Case::Upper).start();
    let answer = until(&mut ws, "a.p", "USING |", None, "app");
    let list = answer.list();
    let package = item(list, "app");
    assert_eq!(package["kind"], json!(MODULE));
    assert_eq!(new_text(package), "app.");
    assert_eq!(command(package), Some("editor.action.triggerSuggest"));
    list.contains(CLASS, &["Helper"]);
    list.contains(MODULE, &["other"]);
    list.lacks(&["app.Util", "app.*"]);
    list.has_no_kind(KEYWORD);

    let answer = until(&mut ws, "b.p", "USING app.|", Some("."), "app.*");
    let list = answer.list();
    let star = item(list, "app.*");
    assert_eq!(star["kind"], json!(MODULE));
    assert_eq!(new_text(star), "app.*");
    assert_eq!(command(star), None);
    list.contains(CLASS, &["app.Util", "app.Part"]);
    assert_eq!(new_text(item(list, "app.shapes")), "app.shapes.");
    for found in &list.items {
        assert_eq!(edits(found), vec![], "USING adds no USING");
    }

    let answer = until(&mut ws, "c.p", "USING Ut|", None, "app.Util");
    answer.list().contains(CLASS, &["app.Util", "other.Util"]);
}

/// T18: a type of the file's own class is offered by its simple name.
#[test]
fn the_class_of_the_file_is_offered_by_its_simple_name() {
    let mut ws = files(Case::Upper).start();
    let marked = "CLASS app.Gadget:\n    METHOD PUBLIC Ga|";
    let answer = ws.complete("app/Gadget.cls", marked);
    let list = answer.list();
    let own = item(list, "Gadget");
    assert_eq!(own["detail"], json!("app.Gadget"));
    assert_eq!(new_text(own), "Gadget");
    assert_eq!(edits(own), vec![]);
    // Not as a parent of itself.
    let marked = "CLASS app.Gadget INHERITS Ga|";
    let answer = ws.complete("app/Gadget.cls", marked);
    answer.list().lacks(&["Gadget"]);
}

/// T19: a type in the header of a method of a class file adds its `USING` at
/// the top, before the `CLASS` statement.
#[test]
fn a_type_in_a_class_file_adds_its_using_before_the_class_statement() {
    let mut ws = files(Case::Upper).start();
    let marked = "/* a class */\nCLASS app.Gadget:\n    METHOD PUBLIC Pa|";
    let answer = until(&mut ws, "app/Gadget.cls", marked, None, "Part");
    assert_eq!(
        edits(item(answer.list(), "Part")),
        vec![(1, 0, "USING app.Part.\n".to_string())]
    );
}

/// T20: where the text is not a type, or the dotted word is no package, the
/// answer is `null`.
#[test]
fn no_type_prefix_gives_null() {
    let mut ws = files(Case::Upper).start();
    // The listing is whole once a class has come and its walk has ended.
    until(&mut ws, "z.p", "DEFINE VARIABLE o AS Pa|", None, "Part");
    wait_for_whole_listing(&mut ws);
    ws.complete_trigger("a.p", "DEFINE VARIABLE x AS CHARACTER.|", ".")
        .assert_null();
    ws.complete_trigger("b.p", "x = NEW nopackage.|", ".")
        .assert_null();
    ws.complete("c.p", "DEFINE VARIABLE x AS CHARACTER NO-UNDO.\n|")
        .list();
}

/// T21: with no include path, no class of the workspace is listed and the
/// list says so; the built-in classes still come.
#[test]
fn with_no_include_path_the_list_has_no_class_and_is_incomplete() {
    let mut ws = Files::config_n(Case::Upper)
        .file("app/Util.cls", UTIL)
        .start();
    let answer = ws.complete("t.p", "DEFINE VARIABLE o AS Ut|");
    let list = answer.list();
    list.lacks(&["Util"]);
    list.contains(CLASS, &["UtilityContext"]);
    assert!(list.incomplete);
    let answer = ws.complete("u.p", "DEFINE VARIABLE o AS INT|");
    answer.list().contains(KEYWORD, &["INTEGER", "INT64"]);
}

/// T22: a type does not need an analysis, so a trigger `.` for a record
/// qualifier still gives fields (the contexts do not collide).
#[test]
fn a_qualified_record_name_is_still_a_qualified_name() {
    let mut ws = files(Case::Upper).start();
    let answer = ws.complete_trigger("t.p", "DISPLAY Customer.|", ".");
    answer.list().contains(completion::FIELD, &["CustNum"]);
    let answer = ws.complete_trigger("u.p", "FIND FIRST Customer WHERE Customer.|", ".");
    answer.list().contains(completion::FIELD, &["Name"]);
    // The `USING` phrase of `FIND` and `BUFFER-COPY` takes fields, not types.
    for (file, marked) in [
        ("v.p", "FIND FIRST customer USING customer.|"),
        (
            "w.p",
            "DEFINE BUFFER b FOR Customer.\nBUFFER-COPY customer USING customer.| TO b.",
        ),
    ] {
        let answer = ws.complete_trigger(file, marked, ".");
        answer
            .list()
            .contains(completion::FIELD, &["CustNum", "Name"]);
    }
}

/// T22b: the record function `NEW` is no type position.
#[test]
fn the_new_record_function_is_no_type_position() {
    let mut ws = files(Case::Upper).start();
    until(&mut ws, "a.p", "x = NEW C|", None, "Circle");
    wait_for_whole_listing(&mut ws);
    for (file, marked) in [("b.p", "IF NEW Ci|"), ("c.p", "IF a AND NOT NEW Ci|")] {
        match ws.complete(file, marked) {
            Answer::Null => {}
            Answer::List(list) => list.lacks(&["Circle", "Util", "Part"]),
        }
    }
    // The class constructor still is one.
    ws.complete("d.p", "x = NEW C|")
        .list()
        .contains(CLASS, &["Circle"]);
}

/// T23: a class file that appears on disk and is reported is in the next
/// list, and one that goes is not.
#[test]
fn a_created_or_deleted_class_file_changes_the_list() {
    let mut ws = files(Case::Upper).start();
    let answer = until(&mut ws, "t.p", "DEFINE VARIABLE o AS Pa|", None, "Part");
    assert!(!has(answer.list(), "Parcel"));
    let path = ws.path("lib/app/Parcel.cls");
    std::fs::write(&path, "CLASS app.Parcel:\nEND CLASS.\n").unwrap();
    file_event(&mut ws, "lib/app/Parcel.cls", 1);
    let answer = until(&mut ws, "t.p", "DEFINE VARIABLE o AS Pa|", None, "Parcel");
    assert!(has(answer.list(), "Parcel"), "{}", answer.summary());
    std::fs::remove_file(&path).unwrap();
    file_event(&mut ws, "lib/app/Parcel.cls", 3);
    wait::until("Parcel is no longer listed", || {
        !has(
            ws.complete("t.p", "DEFINE VARIABLE o AS Pa|").list(),
            "Parcel",
        )
    });
}

fn file_event(ws: &mut Ws, rel: &str, kind: u8) {
    let uri = session::file_uri(&ws.path(rel));
    ws.session.send(json!({
        "jsonrpc": "2.0",
        "method": "workspace/didChangeWatchedFiles",
        "params": {"changes": [{"uri": uri, "type": kind}]}
    }));
}

/// T24: the repro of the issue: the members and `THIS-OBJECT` rows, and one
/// `this-object` item where a keyword and a name were two.
#[test]
fn the_rows_of_the_issue() {
    let util = "CLASS app.Util:
    DEFINE PUBLIC PROPERTY Count AS INTEGER NO-UNDO GET. SET.
    METHOD PUBLIC CHARACTER Greet(INPUT pcName AS CHARACTER, INPUT piTimes AS INTEGER):
        RETURN pcName.
    END METHOD.
    METHOD PUBLIC VOID Reset():
        THIS-OBJECT:Count = 0.
        |
    END METHOD.
END CLASS.
";
    let t =
        "DEFINE VARIABLE oUtil AS app.Util NO-UNDO.\noUtil = NEW app.Util().\nMESSAGE \"done\".\n";
    let mut ws = Files::config_n(Case::Unset)
        .file(
            "oxabl.toml",
            "[workspace]\nname = \"issue\"\n[workspace.sources]\ninclude_paths = [\".\"]\n",
        )
        .file("app/Util.cls", &util.replace("|", ""))
        .file("t.p", t)
        .start();
    let line = |text: &str| format!("{t}{text}|");
    ws.complete_trigger("t.p", &line("oUtil:"), ":")
        .list()
        .contains(completion::PROPERTY, &["Count"]);
    ws.complete_trigger("t.p", &line("oUtil:Gr"), ":")
        .list()
        .contains(completion::METHOD, &["Greet"]);
    ws.complete_trigger("app/Util.cls", &util.replace("|", "THIS-OBJECT:|"), ":")
        .list()
        .contains(completion::PROPERTY, &["Count"]);
    let invoked = ws.complete("app/Util.cls", &util.replace("|", "this-object|"));
    let matching: Vec<&Value> = invoked
        .list()
        .items
        .iter()
        .filter(|item| label(item).eq_ignore_ascii_case("this-object"))
        .collect();
    assert_eq!(matching.len(), 1, "{}", invoked.summary());
    let in_expression = ws.complete("app/Util.cls", &util.replace("|", "x = this-object|"));
    let matching = in_expression
        .list()
        .items
        .iter()
        .filter(|item| label(item).eq_ignore_ascii_case("this-object"))
        .count();
    assert_eq!(matching, 1, "{}", in_expression.summary());
}

/// T25: `BLOCK-LEVEL` and `ROUTINE-LEVEL` come before or after the `USING`
/// statements: the imports count in each order.
#[test]
fn block_level_and_using_in_either_order_give_no_duplicate_using() {
    let mut ws = files(Case::Upper).start();
    let block = "BLOCK-LEVEL ON ERROR UNDO, THROW.\n";
    until(&mut ws, "z.p", "DEFINE VARIABLE o AS Pa|", None, "Part");
    for (file, marked) in [
        (
            "a.p",
            format!("{block}USING app.*.\nDEFINE VARIABLE o AS Pa|"),
        ),
        (
            "b.p",
            format!("USING app.*.\n{block}DEFINE VARIABLE o AS Pa|"),
        ),
        (
            "c.cls",
            "ROUTINE-LEVEL ON ERROR UNDO, THROW.\nUSING app.*.\nCLASS b INHERITS Pa|".to_string(),
        ),
    ] {
        let answer = ws.complete(file, &marked);
        let part = item(answer.list(), "Part");
        assert_eq!(edits(part), vec![], "{file}");
        assert_eq!(new_text(part), "Part", "{file}");
    }
    // Another package: the line goes after the last `USING`.
    let marked = format!("{block}USING other.*.\nDEFINE VARIABLE o AS Pa|");
    let answer = ws.complete("d.p", &marked);
    assert_eq!(
        edits(item(answer.list(), "Part")),
        vec![(1, 14, "\nUSING app.Part.".to_string())]
    );
}

/// T26: a package or class name that lexes as a keyword (`query`) does not
/// end the list after a `,`; a final class is no parent, an enum no catch
/// type.
#[test]
fn keyword_names_final_classes_and_catch_types() {
    let mut ws = files(Case::Upper)
        .file(
            "lib/app/query/IFoo.cls",
            "INTERFACE app.query.IFoo:\nEND INTERFACE.\n",
        )
        .file("lib/app/Fin.cls", "CLASS app.Fin FINAL:\nEND CLASS.\n")
        .file("lib/app/Fine.cls", "CLASS app.Fine:\nEND CLASS.\n")
        .start();
    let marked = "CLASS app.Foo IMPLEMENTS app.query.IFoo, I|";
    let answer = until(&mut ws, "a.p", marked, None, "IDrawable");
    answer.list().contains(INTERFACE, &["IDrawable"]);
    let answer = until(&mut ws, "b.p", "CLASS app.Foo INHERITS Fi|", None, "Fine");
    assert!(!has(answer.list(), "Fin"), "{}", answer.summary());
    let answer = ws.complete("c.p", "DEFINE VARIABLE o AS Fi|");
    assert!(has(answer.list(), "Fin"));
    let answer = ws.complete("d.p", "CATCH e AS Co|");
    assert!(!has(answer.list(), "Color"), "{}", answer.summary());
    let answer = ws.complete("e.p", "DEFINE VARIABLE o AS Co|");
    assert!(has(answer.list(), "Color"));
    let answer = ws.complete("f.p", "CATCH e AS Ci|");
    assert!(has(answer.list(), "Circle"), "{}", answer.summary());
    let answer = ws.complete("g.p", "CATCH e AS ID|");
    assert!(has(answer.list(), "IDrawable"), "{}", answer.summary());
}

/// T27: a client that watches files (VS Code): a class file that was created
/// empty and then written is in the list after its change event.
#[test]
fn a_changed_class_file_refreshes_the_list_under_a_watched_client() {
    let mut ws = files(Case::Upper).start_watching();
    until(&mut ws, "a.p", "DEFINE VARIABLE o AS Pa|", None, "Part");
    wait_for_whole_listing(&mut ws);
    // A new, empty file: no header, so no class.
    std::fs::write(ws.path("lib/app/Fresh.cls"), "").unwrap();
    file_event(&mut ws, "lib/app/Fresh.cls", 1);
    let marked = "DEFINE VARIABLE o AS Fre|";
    let answer = ws.complete("b.p", marked);
    assert!(!has(answer.list(), "Fresh"));
    wait_for_whole_listing(&mut ws);
    std::fs::write(
        ws.path("lib/app/Fresh.cls"),
        "CLASS app.Fresh:\nEND CLASS.\n",
    )
    .unwrap();
    file_event(&mut ws, "lib/app/Fresh.cls", 2);
    let answer = until(&mut ws, "b.p", marked, None, "Fresh");
    assert!(has(answer.list(), "Fresh"), "{}", answer.summary());
    // A header that turns the class abstract takes it out of `NEW`.
    wait_for_whole_listing(&mut ws);
    let marked = "x = NEW Fre|";
    assert!(has(ws.complete("c.p", marked).list(), "Fresh"));
    std::fs::write(
        ws.path("lib/app/Fresh.cls"),
        "CLASS app.Fresh ABSTRACT:\nEND CLASS.\n",
    )
    .unwrap();
    file_event(&mut ws, "lib/app/Fresh.cls", 2);
    wait::until("the abstract class is no longer offered", || {
        !has(ws.complete("c.p", marked).list(), "Fresh")
    });
}

/// T27b: a save reads the one file and patches the list: the entry is not
/// walked again, so the answer stays whole while a second walk would be held.
#[test]
fn a_saved_class_file_patches_the_list_and_walks_nothing() {
    let dir = "OXABL-TEST-HOLD=daemon.class-listing-rewalk@600000";
    let config = format!(
        "[workspace]\nname = \"saved\"\n[workspace.sources]\ninclude_paths = [\"{dir}\"]\n"
    );
    let file = format!("{dir}/app/Fresh.cls");
    let mut ws = Files::config_n(Case::Upper)
        .file("oxabl.toml", &config)
        .file(&file, "CLASS app.Fresh:\nEND CLASS.\n")
        .start_watching();
    wait_for_whole_listing(&mut ws);
    let marked = "x = NEW Fre|";
    assert!(has(ws.complete("a.p", marked).list(), "Fresh"));
    let saved = |ws: &mut Ws, text: &str| {
        std::fs::write(ws.path(&file), text).unwrap();
        file_event(ws, &file, 2);
    };
    let whole = |ws: &mut Ws| {
        let answer = ws.complete_trigger("whole.p", "x = NEW nopackage.|", ".");
        assert!(matches!(answer, Answer::Null), "{}", answer.summary());
    };
    // The same header.
    saved(&mut ws, "CLASS app.Fresh:\n// saved\nEND CLASS.\n");
    whole(&mut ws);
    assert!(has(ws.complete("a.p", marked).list(), "Fresh"));
    // Another header: the first answer after the event has it.
    saved(&mut ws, "CLASS app.Fresh ABSTRACT:\nEND CLASS.\n");
    assert!(!has(ws.complete("a.p", marked).list(), "Fresh"));
    whole(&mut ws);
    // No header, so no class; and the class again.
    saved(&mut ws, "");
    let typed = "DEFINE VARIABLE o AS Fre|";
    assert!(!has(ws.complete("b.p", typed).list(), "Fresh"));
    saved(&mut ws, "CLASS app.Fresh:\nEND CLASS.\n");
    assert!(has(ws.complete("b.p", typed).list(), "Fresh"));
    whole(&mut ws);
}

/// T28: a client that reports only the folder of a deleted folder.
#[test]
fn a_deleted_folder_takes_its_classes_out_of_the_list() {
    let mut ws = files(Case::Upper)
        .file("lib/app/sub/Gone.cls", "CLASS app.sub.Gone:\nEND CLASS.\n")
        .start_watching();
    let answer = until(&mut ws, "a.p", "x = NEW app.sub.Go|", None, "app.sub.Gone");
    assert!(has(answer.list(), "app.sub.Gone"), "{}", answer.summary());
    std::fs::remove_dir_all(ws.path("lib/app/sub")).unwrap();
    file_event(&mut ws, "lib/app/sub", 3);
    wait::until("Gone is no longer listed", || {
        match ws.complete("a.p", "x = NEW app.sub.Go|") {
            Answer::List(list) => !has(&list, "app.sub.Gone"),
            Answer::Null => true,
        }
    });
}

/// T28b: a client that reports only a folder above an include path entry, for
/// a folder that was deleted or moved.
#[test]
fn a_deleted_folder_above_an_include_path_takes_its_classes_out_of_the_list() {
    let config =
        "[workspace]\nname = \"above\"\n[workspace.sources]\ninclude_paths = [\"deps/lib\"]\n";
    let mut ws = Files::config_n(Case::Upper)
        .file("oxabl.toml", config)
        .file("deps/lib/app/Gone.cls", "CLASS app.Gone:\nEND CLASS.\n")
        .start_watching();
    wait_for_whole_listing(&mut ws);
    let marked = "x = NEW app.Go|";
    let answer = ws.complete("a.p", marked);
    assert!(has(answer.list(), "app.Gone"), "{}", answer.summary());
    std::fs::remove_dir_all(ws.path("deps")).unwrap();
    file_event(&mut ws, "deps", 3);
    // The event dropped the list, so the first answer after it has no class.
    match ws.complete("a.p", marked) {
        Answer::List(list) => assert!(!has(&list, "app.Gone"), "{}", list.summary()),
        Answer::Null => {}
    }
}

/// The documented built-in classes are offered where the position takes them.
/// `Progress.Lang` is imported by every file, so its classes keep their
/// simple name; any other package adds its `USING`.
#[test]
fn the_built_in_classes_are_offered_in_the_type_slots() {
    let mut ws = files(Case::Upper).start();
    let answer = ws.complete("b1.p", "DEFINE VARIABLE o AS AppErr|");
    let list = answer.list();
    let app = item(list, "AppError");
    assert_eq!(new_text(app), "AppError");
    assert!(edits(app).is_empty(), "Progress.Lang needs no USING");
    assert_eq!(app["detail"], "Progress.Lang.AppError");

    // Two packages have a `HashMap`: one item for each.
    let answer = ws.complete("b2.p", "DEFINE VARIABLE m AS HashM|");
    let list = answer.list();
    let map = list
        .items
        .iter()
        .find(|i| i["detail"] == "Progress.Collections.HashMap")
        .unwrap_or_else(|| panic!("{}", list.summary()));
    assert_eq!(new_text(map), "HashMap");
    let added = edits(map);
    assert_eq!(added.len(), 1, "{added:?}");
    assert!(
        added[0].2.contains("USING Progress.Collections.HashMap."),
        "{added:?}"
    );

    // A qualified word lists the types of the package.
    let answer = ws.complete_trigger("b3.p", "DEFINE VARIABLE m AS Progress.Collections.|", ".");
    let list = answer.list();
    for name in ["Progress.Collections.HashMap", "Progress.Collections.IMap"] {
        assert!(has(list, name), "{name} in {}", list.summary());
    }

    // `USING` takes the packages and the types.
    let answer = ws.complete_trigger("b4.p", "USING Progress.|", ".");
    let list = answer.list();
    assert!(has(list, "Progress.Lang"), "{}", list.summary());
    assert!(has(list, "Progress.*"), "{}", list.summary());
}

/// `NEW` offers a built-in class that it can make: not an abstract class and not a class with no
/// public constructor. The other positions list them.
#[test]
fn new_offers_the_built_in_classes_that_have_a_public_constructor() {
    let mut ws = files(Case::Upper).start();
    let answer = ws.complete_trigger("n1.p", "x = NEW Progress.Lang.|", ".");
    let list = answer.list();
    assert!(has(list, "Progress.Lang.AppError"), "{}", list.summary());
    for name in [
        "Progress.Lang.Enum",
        "Progress.Lang.FlagsEnum",
        "Progress.Lang.Class",
    ] {
        assert!(!has(list, name), "{name} in {}", list.summary());
    }
    let answer = ws.complete_trigger("n2.p", "x = NEW OpenEdge.BusinessLogic.|", ".");
    let list = answer.list();
    assert!(
        !has(list, "OpenEdge.BusinessLogic.BusinessEntity"),
        "{}",
        list.summary()
    );

    // The same classes are offered where a type is declared.
    let answer = ws.complete_trigger("n3.p", "DEFINE VARIABLE o AS Progress.Lang.|", ".");
    let list = answer.list();
    for name in [
        "Progress.Lang.AppError",
        "Progress.Lang.Enum",
        "Progress.Lang.FlagsEnum",
        "Progress.Lang.Class",
    ] {
        assert!(has(list, name), "{name} in {}", list.summary());
    }
    let answer = ws.complete_trigger("n4.p", "DEFINE VARIABLE o AS OpenEdge.BusinessLogic.|", ".");
    let list = answer.list();
    assert!(
        has(list, "OpenEdge.BusinessLogic.BusinessEntity"),
        "{}",
        list.summary()
    );
}

/// The kinds that a position rejects are not offered among the built-in
/// classes: an interface after `NEW`, a class after `IMPLEMENTS`, a final
/// class or an enum after `INHERITS`, an enum after `CATCH ... AS`.
#[test]
fn the_built_in_classes_follow_the_rules_of_the_position() {
    let mut ws = files(Case::Upper).start();
    let (map, imap) = ("Progress.Collections.HashMap", "Progress.Collections.IMap");
    let answer = ws.complete_trigger("k1.p", "x = NEW Progress.Collections.|", ".");
    let list = answer.list();
    assert!(has(list, map) && !has(list, imap), "{}", list.summary());

    let answer = ws.complete_trigger("k2.cls", "CLASS Foo IMPLEMENTS Progress.Collections.|", ".");
    let list = answer.list();
    assert!(has(list, imap) && !has(list, map), "{}", list.summary());

    // `OpenEdge.Logging.Logger` is documented final.
    let answer = ws.complete_trigger("k3.cls", "CLASS Foo INHERITS OpenEdge.Logging.|", ".");
    let list = answer.list();
    assert!(!has(list, "OpenEdge.Logging.Logger"), "{}", list.summary());
    assert!(
        has(list, "OpenEdge.Logging.LogMessage"),
        "{}",
        list.summary()
    );

    let answer = ws.complete_trigger("k4.cls", "CLASS Foo INHERITS Progress.IO.|", ".");
    let list = answer.list();
    assert!(!has(list, "Progress.IO.ByteOrder"), "an enum is no parent");
    assert!(has(list, "Progress.IO.InputStream"), "{}", list.summary());

    let marked = "DO ON ERROR UNDO, LEAVE:\n    CATCH e AS Progress.IO.|";
    let answer = ws.complete_trigger("k5.p", marked, ".");
    let list = answer.list();
    assert!(!has(list, "Progress.IO.ByteOrder"), "{}", list.summary());
    assert!(has(list, "Progress.IO.InputStream"), "{}", list.summary());
}
