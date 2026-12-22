//! `oxabl unused`: the routines and members that nothing in the workspace
//! calls, and why an answer can be incomplete.

use std::path::Path;
use std::process::{Command, Output};

use serde_json::Value;

const CONFIG: &str = "[workspace]\nname = \"w\"\n[workspace.sources]\ninclude_paths = [\".\"]\n";

fn workspace(files: &[(&str, &str)]) -> tempfile::TempDir {
    let dir = tempfile::tempdir().unwrap();
    write(dir.path(), "oxabl.toml", CONFIG);
    for (path, text) in files {
        write(dir.path(), path, text);
    }
    dir
}

fn write(root: &Path, path: &str, text: &str) {
    let path = root.join(path);
    std::fs::create_dir_all(path.parent().unwrap()).unwrap();
    std::fs::write(path, text).unwrap();
}

fn unused(root: &Path, arguments: &[&str]) -> Output {
    Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .arg("unused")
        .args(arguments)
        .env_remove("OXABL_DLC_SOURCES")
        .current_dir(root)
        .output()
        .unwrap()
}

fn report(root: &Path, files: &[&str]) -> Value {
    let mut arguments = vec!["--json"];
    arguments.extend(files);
    let output = unused(root, &arguments);
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    serde_json::from_slice(&output.stdout).unwrap()
}

/// Each row as `path:kind:name`, with the class of a member before its name.
fn rows(report: &Value) -> Vec<String> {
    report["members"]
        .as_array()
        .unwrap()
        .iter()
        .map(|row| {
            let class = row["class"].as_str().map(|class| format!("{class}."));
            format!(
                "{}:{}:{}{}",
                row["path"].as_str().unwrap(),
                row["kind"].as_str().unwrap(),
                class.unwrap_or_default(),
                row["name"].as_str().unwrap()
            )
        })
        .collect()
}

/// The answer and the reasons, joined, of the one row of `name`.
fn row(report: &Value, name: &str) -> (String, String) {
    let found: Vec<&Value> = report["members"]
        .as_array()
        .unwrap()
        .iter()
        .filter(|row| row["name"] == name)
        .collect();
    assert_eq!(found.len(), 1, "{name}: {report:#}");
    let reasons: Vec<&str> = found[0]["reasons"]
        .as_array()
        .unwrap()
        .iter()
        .map(|reason| reason.as_str().unwrap())
        .collect();
    (
        found[0]["answer"].as_str().unwrap().to_string(),
        reasons.join("\n"),
    )
}

fn incomplete(report: &Value, name: &str, reason: &str) {
    let (answer, reasons) = row(report, name);
    assert_eq!(answer, "incomplete", "{name}: {reasons}");
    assert!(reasons.contains(reason), "{name}: {reasons}");
}

const SHOP: &str = "\
CLASS app.Shop:
  DEFINE PUBLIC PROPERTY readName AS CHARACTER NO-UNDO GET. SET.
  DEFINE PUBLIC PROPERTY deadName AS CHARACTER NO-UNDO GET. SET.
  DEFINE PUBLIC VARIABLE readTotal AS INTEGER NO-UNDO.
  DEFINE PROTECTED VARIABLE deadTotal AS INTEGER NO-UNDO.
  DEFINE VARIABLE hidden AS INTEGER NO-UNDO.
  CONSTRUCTOR PUBLIC Shop(): END CONSTRUCTOR.
  DESTRUCTOR PUBLIC Shop(): END DESTRUCTOR.
  METHOD PUBLIC VOID called(): END METHOD.
  METHOD PUBLIC VOID dead(): END METHOD.
  METHOD PROTECTED VOID deadGuarded(): END METHOD.
  METHOD PUBLIC VOID again(): again(). END METHOD.
  METHOD PRIVATE VOID secret(): END METHOD.
  METHOD PUBLIC VOID inside(): END METHOD.
  METHOD PUBLIC VOID outer(): inside(). END METHOD.
END CLASS.
";

const USER: &str = "\
DEFINE VARIABLE shop AS app.Shop NO-UNDO.
DEFINE VARIABLE n AS CHARACTER NO-UNDO.
shop = NEW app.Shop().
shop:called().
shop:outer().
n = shop:readName + STRING(shop:readTotal).
";

const UTIL: &str = "\
FUNCTION twice RETURNS INTEGER (n AS INTEGER) FORWARD.
PROCEDURE started:
  RUN inner.
END PROCEDURE.
PROCEDURE inner:
END PROCEDURE.
PROCEDURE shared:
END PROCEDURE.
FUNCTION twice RETURNS INTEGER (n AS INTEGER):
  RETURN n * 2.
END FUNCTION.
FUNCTION spare RETURNS INTEGER ():
  RETURN twice(1).
END FUNCTION.
";

/// `shared` here is a procedure of its own: a `RUN` of it is no call of the
/// one in `util.p`.
const CALLER: &str = "\
DEFINE VARIABLE h AS HANDLE NO-UNDO.
RUN util.p PERSISTENT SET h.
RUN started IN h.
RUN shared.
PROCEDURE shared:
END PROCEDURE.
";

#[test]
fn a_member_or_routine_with_no_use_is_reported_and_a_used_one_is_not() {
    let dir = workspace(&[
        ("app/Shop.cls", SHOP),
        ("user.p", USER),
        ("util.p", UTIL),
        ("caller.p", CALLER),
    ]);
    let report = report(dir.path(), &[]);
    assert_eq!(
        rows(&report),
        [
            "app/Shop.cls:property:app.Shop.deadName",
            "app/Shop.cls:variable:app.Shop.deadTotal",
            "app/Shop.cls:method:app.Shop.dead",
            "app/Shop.cls:method:app.Shop.deadGuarded",
            "app/Shop.cls:method:app.Shop.again",
            "util.p:procedure:shared",
            "util.p:function:spare",
        ],
        "{report:#}"
    );
    for member in report["members"].as_array().unwrap() {
        assert_eq!(member["answer"], "uncalled", "{member:#}");
    }
    assert!(
        report["notes"][0]
            .as_str()
            .unwrap()
            .contains("callers outside the workspace are not known")
    );
}

#[test]
fn the_text_output_names_the_place_the_kind_and_the_answer() {
    let dir = workspace(&[
        ("a.p", "PROCEDURE p:\nEND PROCEDURE.\n"),
        (
            "b.p",
            "DEFINE VARIABLE x AS CHARACTER NO-UNDO.\nRUN VALUE(x).\n",
        ),
        (
            "app/A.cls",
            "CLASS app.A:\n  METHOD PUBLIC VOID m(): END.\nEND CLASS.\n",
        ),
    ]);
    let output = unused(dir.path(), &[]);
    let text = String::from_utf8(output.stdout).unwrap();
    assert!(
        text.contains(
            "a.p:1:11: procedure p: nothing calls it, but the answer is incomplete\n    "
        ),
        "{text}"
    );
    assert!(
        text.contains("app/A.cls:2:22: method app.A.m: nothing calls it\n"),
        "{text}"
    );
    assert!(
        text.contains("note: callers outside the workspace are not known"),
        "{text}"
    );
}

#[test]
fn a_routine_that_a_call_can_reach_unseen_has_the_reason() {
    let dir = workspace(&[
        (
            "lib.p",
            "PROCEDURE byValue:\nEND PROCEDURE.\nPROCEDURE onSaved:\nEND PROCEDURE.\n\
             FUNCTION byName RETURNS INTEGER ():\n  RETURN 1.\nEND FUNCTION.\n",
        ),
        (
            "main.p",
            "DEFINE VARIABLE h AS HANDLE NO-UNDO.\nDEFINE VARIABLE n AS CHARACTER NO-UNDO.\n\
             RUN lib.p PERSISTENT SET h.\nRUN VALUE(n) IN h.\n\
             SUBSCRIBE TO \"onSaved\" ANYWHERE.\nDYNAMIC-FUNCTION(n IN h).\n",
        ),
    ]);
    let report = report(dir.path(), &[]);
    incomplete(&report, "byValue", "RUN VALUE");
    incomplete(&report, "onSaved", "string");
    incomplete(&report, "byName", "DYNAMIC-FUNCTION");
}

#[test]
fn a_member_that_a_call_can_reach_unseen_has_the_reason() {
    let dir = workspace(&[
        (
            "app/A.cls",
            "CLASS app.A:\n  DEFINE PUBLIC EVENT Saved SIGNATURE VOID ().\n\
             \x20 METHOD PUBLIC VOID onSaved(): END.\n\
             \x20 METHOD PUBLIC VOID plain(): END.\nEND CLASS.\n",
        ),
        (
            "main.p",
            "DEFINE VARIABLE a AS app.A NO-UNDO.\nDEFINE VARIABLE n AS CHARACTER NO-UNDO.\n\
             a = NEW app.A().\nDYNAMIC-INVOKE(a, n).\n",
        ),
    ]);
    let report = report(dir.path(), &[]);
    incomplete(&report, "plain", "DYNAMIC-INVOKE");
}

/// A procedure that an `ON` trigger runs is used. An event handler and a
/// routine that only a `SUBSCRIBE` string names have the reason.
#[test]
fn a_handler_is_a_use_or_has_the_reason() {
    let dir = workspace(&[
        (
            "app/A.cls",
            "CLASS app.A:\n  DEFINE PUBLIC EVENT Saved SIGNATURE VOID ().\n\
             \x20 CONSTRUCTOR PUBLIC A(): THIS-OBJECT:Saved:SUBSCRIBE(onSaved). END.\n\
             \x20 METHOD PUBLIC VOID onSaved(): END.\n\
             END CLASS.\n",
        ),
        (
            "ui.p",
            "PROCEDURE chosen:\nEND PROCEDURE.\nPROCEDURE published:\nEND PROCEDURE.\n\
             ON CHOOSE ANYWHERE RUN chosen.\n\
             SUBSCRIBE TO \"saved\" ANYWHERE RUN-PROCEDURE \"published\".\n",
        ),
    ]);
    let report = report(dir.path(), &[]);
    assert_eq!(
        rows(&report),
        ["app/A.cls:method:app.A.onSaved", "ui.p:procedure:published"],
        "{report:#}"
    );
    incomplete(&report, "onSaved", "did not resolve");
    incomplete(&report, "published", "string");
}

#[test]
fn an_override_an_implementation_and_an_overridden_method_have_the_reason() {
    let dir = workspace(&[
        (
            "app/Base.cls",
            "CLASS app.Base ABSTRACT:\n  METHOD PUBLIC VOID overridden(): END.\n\
             \x20 METHOD PUBLIC ABSTRACT VOID wanted().\n  METHOD PUBLIC VOID own(): END.\n\
             END CLASS.\n",
        ),
        (
            "app/IClose.cls",
            "INTERFACE app.IClose:\n  METHOD PUBLIC VOID close().\nEND INTERFACE.\n",
        ),
        (
            "app/Sub.cls",
            "CLASS app.Sub INHERITS app.Base IMPLEMENTS app.IClose:\n\
             \x20 METHOD PUBLIC OVERRIDE VOID overridden(): END.\n\
             \x20 METHOD PUBLIC OVERRIDE VOID wanted(): END.\n\
             \x20 METHOD PUBLIC VOID close(): END.\nEND CLASS.\n",
        ),
    ]);
    let report = report(dir.path(), &[]);
    let answers: Vec<(String, String)> = report["members"]
        .as_array()
        .unwrap()
        .iter()
        .map(|row| {
            let name = format!(
                "{}.{}",
                row["class"].as_str().unwrap(),
                row["name"].as_str().unwrap()
            );
            let reasons = row["reasons"].to_string();
            (name, reasons)
        })
        .collect();
    let reasons = |name: &str| {
        &answers
            .iter()
            .find(|(found, _)| found == name)
            .unwrap_or_else(|| panic!("{name}: {report:#}"))
            .1
    };
    assert!(
        reasons("app.Base.overridden").contains("overrides a method"),
        "{report:#}"
    );
    assert!(
        reasons("app.Base.wanted").contains("abstract"),
        "{report:#}"
    );
    assert!(
        reasons("app.Sub.overridden").contains("supertype"),
        "{report:#}"
    );
    assert!(
        reasons("app.Sub.wanted").contains("supertype"),
        "{report:#}"
    );
    assert!(reasons("app.Sub.close").contains("supertype"), "{report:#}");
    assert_eq!(reasons("app.Base.own"), "[]", "{report:#}");
}

#[test]
fn a_routine_that_a_framework_can_run_has_the_reason() {
    let dir = workspace(&[
        (
            "window.w",
            "&ANALYZE-SUSPEND _UIB-CODE-BLOCK _PROCEDURE local-initialize\n\
             PROCEDURE local-initialize:\nEND PROCEDURE.\n&ANALYZE-RESUME\n",
        ),
        ("ocx.p", "PROCEDURE CtrlFrame.Click .\nEND PROCEDURE.\n"),
        (
            "app/A.cls",
            "CLASS app.A:\n  @Test.\n  METHOD PUBLIC VOID checks(): END.\nEND CLASS.\n",
        ),
    ]);
    let report = report(dir.path(), &[]);
    incomplete(&report, "local-initialize", "AppBuilder");
    incomplete(&report, "CtrlFrame.Click", "OCX");
    incomplete(&report, "checks", "annotation");
}

#[test]
fn without_a_search_of_the_other_files_no_row_says_that_nothing_calls_it() {
    let dir = workspace(&[("a.p", "PROCEDURE p:\nEND PROCEDURE.\n")]);
    write(dir.path(), "oxabl.toml", "[workspace]\nname = \"w\"\n");
    let report = report(dir.path(), &[]);
    incomplete(&report, "p", "other files are not searched");
}

/// A file that oxabl cannot read can call every routine, so the report says
/// it once and no row does.
#[test]
fn a_file_that_cannot_be_read_is_said_once_for_the_report() {
    let dir = workspace(&[
        (
            "a.p",
            "PROCEDURE p:\nEND PROCEDURE.\nPROCEDURE q:\nEND PROCEDURE.\n",
        ),
        ("b.p", "{gone.i}\n"),
        ("c.p", "{lost.i}\n"),
    ]);
    let found = report(dir.path(), &[]);
    for name in ["p", "q"] {
        assert_eq!(row(&found, name), ("uncalled".to_string(), String::new()));
    }
    assert_eq!(
        found["unread_files"],
        serde_json::json!({"count": 2, "first": "b.p"}),
        "{found:#}"
    );
    let said = "2 file(s) of the workspace that oxabl cannot read in full can call any of \
                these, such as b.p";
    assert!(found["notes"].to_string().contains(said), "{found:#}");
    let text = String::from_utf8(unused(dir.path(), &[]).stdout).unwrap();
    assert!(
        text.contains("a.p:1:11: procedure p: nothing calls it\n"),
        "{text}"
    );
    assert!(text.contains(&format!("note: {said}\n")), "{text}");
}

#[test]
fn a_workspace_that_is_read_whole_has_no_unread_files() {
    let dir = workspace(&[("a.p", "PROCEDURE p:\nEND PROCEDURE.\n")]);
    let found = report(dir.path(), &[]);
    assert_eq!(found["unread_files"], Value::Null, "{found:#}");
    assert!(
        !found["notes"].to_string().contains("cannot read in full"),
        "{found:#}"
    );
}

#[test]
fn configured_entry_points_are_left_out() {
    let dir = workspace(&[
        ("api/public.p", "PROCEDURE served:\nEND PROCEDURE.\n"),
        (
            "app/Loaded.cls",
            "CLASS app.Loaded:\n  METHOD PUBLIC VOID m(): END.\nEND CLASS.\n",
        ),
        (
            "other.p",
            "PROCEDURE Local-Init:\nEND PROCEDURE.\nPROCEDURE stays:\nEND PROCEDURE.\n",
        ),
    ]);
    write(
        dir.path(),
        "oxabl.toml",
        &format!(
            "{CONFIG}[workspace.unused]\nentry_files = [\"api\"]\n\
             entry_names = [\"LOCAL-*\"]\n[build]\nentry_classes = [\"app/Loaded.cls\"]\n"
        ),
    );
    let report = report(dir.path(), &[]);
    assert_eq!(rows(&report), ["other.p:procedure:stays"], "{report:#}");
    assert_eq!(report["entry_points"], 3, "{report:#}");
    assert_eq!(report["declared"], 4, "{report:#}");
}

#[test]
fn a_file_argument_keeps_the_report_to_that_file() {
    let dir = workspace(&[
        ("a.p", "PROCEDURE p:\nEND PROCEDURE.\n{inc.i}\n"),
        (
            "b.p",
            "PROCEDURE q:\nEND PROCEDURE.\n{inc.i}\nRUN fromInclude.\n",
        ),
        (
            "inc.i",
            "PROCEDURE fromInclude:\nEND PROCEDURE.\nPROCEDURE never:\nEND PROCEDURE.\n",
        ),
    ]);
    assert_eq!(rows(&report(dir.path(), &["a.p"])), ["a.p:procedure:p"]);
    // Every file that expands the include counts, and a use in one is a use.
    let of_include = report(dir.path(), &["inc.i"]);
    assert_eq!(
        rows(&of_include),
        ["inc.i:procedure:never"],
        "{of_include:#}"
    );
    let whole = report(dir.path(), &[]);
    assert_eq!(
        rows(&whole),
        [
            "a.p:procedure:p",
            "b.p:procedure:q",
            "inc.i:procedure:never"
        ],
        "{whole:#}"
    );
}

/// Each file is analysed once for what it declares and once for what it can
/// use of other files, whatever the number of members.
#[test]
fn a_file_is_searched_once_for_all_members() {
    let analyses = |members: usize| {
        let methods: String = (0..members)
            .map(|n| format!("  METHOD PUBLIC VOID m{n}(): END.\n"))
            .collect();
        let class = format!("CLASS app.A:\n{methods}END CLASS.\n");
        let dir = workspace(&[
            ("app/A.cls", &class),
            ("one.p", "DEFINE VARIABLE a AS app.A NO-UNDO.\n"),
            ("two.p", "DEFINE VARIABLE a AS app.A NO-UNDO.\n"),
        ]);
        let report = report(dir.path(), &[]);
        assert_eq!(report["members"].as_array().unwrap().len(), members);
        (
            report["searched_files"].as_u64().unwrap(),
            report["analyses"].as_u64().unwrap(),
        )
    };
    let one = analyses(1);
    assert_eq!(one, (3, 5));
    assert_eq!(analyses(12), one);
}

#[test]
fn a_usage_or_configuration_error_exits_2() {
    let dir = workspace(&[("a.p", "PROCEDURE p:\nEND PROCEDURE.\n")]);
    let missing = unused(dir.path(), &["none.p"]);
    assert_eq!(missing.status.code(), Some(2));
    write(
        dir.path(),
        "oxabl.toml",
        "[workspace]\nname = \"w\"\n[workspace.unused]\nentry = []\n",
    );
    let rejected = unused(dir.path(), &[]);
    assert_eq!(rejected.status.code(), Some(2));
    assert!(String::from_utf8_lossy(&rejected.stderr).contains("entry"));
}
