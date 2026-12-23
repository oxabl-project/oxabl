//! The groups `strict.calls` and `rename` report each call that a routine rename
//! cannot follow: with the call there is a finding, and `oxabl rename` refuses
//! or, for a computed name, renames and warns. Without it there is neither.

use std::fs;
use std::path::Path;
use std::process::Command;

use tempfile::TempDir;

const CONFIG: &str = "[workspace]\nname = \"t\"\n[workspace.sources]\ninclude_paths = [\".\"]\n\
    [workspace.lint]\nenable = [\"strict.calls\", \"rename\"]\n";
const LIB: &str = "PROCEDURE total:\nEND PROCEDURE.\n";
const PRELUDE: &str = "DEFINE VARIABLE c AS CHARACTER NO-UNDO.\n\
    DEFINE VARIABLE h AS HANDLE NO-UNDO.\n\
    DEFINE INPUT PARAMETER hGiven AS HANDLE NO-UNDO.\n\
    DEFINE BUTTON b.\n";
/// The rules that report a call which a rename cannot follow.
const RULES: [&str; 5] = ["CL001", "CL002", "CL012", "CL013", "CL014"];

fn project(files: &[(&str, &str)]) -> TempDir {
    let dir = TempDir::new().unwrap();
    fs::write(dir.path().join("oxabl.toml"), CONFIG).unwrap();
    for (name, text) in files {
        fs::write(dir.path().join(name), text).unwrap();
    }
    dir
}

fn oxabl(root: &Path, args: &[&str]) -> std::process::Output {
    Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .args(args)
        .current_dir(root)
        .output()
        .unwrap()
}

/// `CODE file:line` of each finding of the rules.
fn findings(root: &Path) -> Vec<String> {
    let out = oxabl(root, &["check", "--json", "--no-format", "."]);
    let json: serde_json::Value = serde_json::from_slice(&out.stdout)
        .unwrap_or_else(|_| panic!("{}", String::from_utf8_lossy(&out.stderr)));
    let mut rows: Vec<String> = json["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .filter(|row| RULES.iter().any(|code| row["code"] == *code))
        .map(|row| {
            let file = Path::new(row["path"].as_str().unwrap());
            let file = file.file_name().unwrap().to_str().unwrap();
            let code = row["code"].as_str().unwrap();
            format!("{code} {file}:{}", row["start"]["line"])
        })
        .collect();
    rows.sort();
    rows
}

/// Whether the rename of `total` in `lib.p` is refused, with what it says.
fn refused(root: &Path) -> (bool, String) {
    let out = oxabl(root, &["rename", "--check", "lib.p:1:11", "sum2"]);
    let err = String::from_utf8_lossy(&out.stderr).into_owned();
    match out.status.code() {
        Some(0) => (false, err),
        Some(1) => (true, err),
        other => panic!("rename ended with {other:?}: {err}"),
    }
}

/// The findings and the rename of a `main.p` of `PRELUDE` and `body`.
fn outcome(body: &str) -> (Vec<String>, bool, String) {
    let main = format!("{PRELUDE}{body}\n");
    let dir = project(&[("lib.p", LIB), ("main.p", &main)]);
    let (refused, message) = refused(dir.path());
    (findings(dir.path()), refused, message)
}

struct Case {
    with: &'static str,
    without: &'static str,
    /// The finding, with the line of `main.p` counted from the first of `with`.
    code: &'static str,
    line: usize,
    rule: &'static str,
}

const fn case(with: &'static str, code: &'static str, line: usize, rule: &'static str) -> Case {
    Case {
        with,
        without: "",
        code,
        line,
        rule,
    }
}

const RUN_VALUE: &str = "run-value";
const EVENT: &str = "computed-event-name";
const HANDLE: &str = "unfollowed-handle-call";
const SUPER: &str = "super-procedure";

#[test]
fn each_call_that_a_rename_cannot_follow_has_a_finding() {
    let super_procedure = Case {
        without: "RUN total.",
        ..case(
            "SESSION:ADD-SUPER-PROCEDURE(h).\nRUN total.",
            "CL014",
            1,
            SUPER,
        )
    };
    let cases = [
        case("RUN VALUE(c).", "CL001", 1, RUN_VALUE),
        case("RUN VALUE(\"other.p\").", "CL001", 1, RUN_VALUE),
        case(
            "ON CHOOSE OF b PERSISTENT RUN VALUE(c).",
            "CL001",
            1,
            RUN_VALUE,
        ),
        case("CREATE CALL h.", "CL001", 1, RUN_VALUE),
        case(
            "CREATE BUTTON h TRIGGERS:\n  ON CHOOSE DO: RUN VALUE(c). END.\nEND TRIGGERS.",
            "CL001",
            2,
            RUN_VALUE,
        ),
        case(
            "PROMPT-FOR c EDITING:\n  RUN VALUE(c).\nEND.",
            "CL001",
            2,
            RUN_VALUE,
        ),
        case("SUBSCRIBE TO VALUE(c) ANYWHERE.", "CL012", 1, EVENT),
        case(
            "SUBSCRIBE \"e\" ANYWHERE RUN-PROCEDURE c.",
            "CL012",
            1,
            EVENT,
        ),
        case(
            "RUN other.p ON SERVER h ASYNCHRONOUS SET h EVENT-PROCEDURE c.",
            "CL012",
            1,
            EVENT,
        ),
        case("h:SET-CALLBACK-PROCEDURE(\"x\", c).", "CL012", 1, EVENT),
        case("RUN total IN hGiven.", "CL013", 1, HANDLE),
        case(
            "ON CHOOSE OF b PERSISTENT RUN total IN hGiven.",
            "CL013",
            1,
            HANDLE,
        ),
        case(
            "FUNCTION total RETURNS INTEGER () IN hGiven.\nc = STRING(total()).",
            "CL013",
            2,
            HANDLE,
        ),
        case(
            "PROCEDURE p:\n  RUN SUPER.\nEND PROCEDURE.",
            "CL013",
            2,
            HANDLE,
        ),
        case(
            "FUNCTION f RETURNS CHARACTER ():\n  RETURN SUPER().\nEND FUNCTION.",
            "CL013",
            2,
            HANDLE,
        ),
        case(
            "PROMPT-FOR c EDITING:\n  RUN total IN hGiven.\nEND.",
            "CL013",
            2,
            HANDLE,
        ),
        super_procedure,
    ];
    let first = PRELUDE.lines().count();
    for case in cases {
        let (found, was_refused, message) = outcome(case.with);
        let expected = format!("{} main.p:{}", case.code, first + case.line);
        assert!(found.contains(&expected), "{}: {found:?}", case.with);
        if case.rule == HANDLE || case.rule == SUPER {
            assert!(was_refused, "{}: {message}", case.with);
            let named = format!("(rule `{}`)", case.rule);
            assert!(message.contains(&named), "{}: {message}", case.with);
        } else {
            assert!(!was_refused, "{}: {message}", case.with);
            // A `RUN VALUE` of one string has no computed name.
            let computed = !case.with.contains("VALUE(\"");
            assert_eq!(
                message.contains("with a computed name"),
                computed,
                "{}: {message}",
                case.with
            );
        }

        let (found, was_refused, message) = outcome(case.without);
        assert!(found.is_empty(), "without {}: {found:?}", case.with);
        assert!(!was_refused, "without {}: {message}", case.with);
        assert!(!message.contains("computed name"), "{message}");
    }
}

/// `DYNAMIC-FUNCTION` calls functions only, so only a function rename warns of it.
#[test]
fn a_computed_dynamic_function_warns_the_rename_of_a_function_only() {
    let main = format!("{PRELUDE}c = DYNAMIC-FUNCTION(c).\n");
    let finding = format!("CL002 main.p:{}", PRELUDE.lines().count() + 1);
    let function = "FUNCTION total RETURNS INTEGER ():\nRETURN 1.\nEND FUNCTION.\n";
    let dir = project(&[("lib.p", function), ("main.p", &main)]);
    let out = oxabl(dir.path(), &["rename", "--check", "lib.p:1:10", "sum2"]);
    let message = String::from_utf8_lossy(&out.stderr);
    assert_eq!(out.status.code(), Some(0), "{message}");
    assert!(
        message.contains("main.p:5: DYNAMIC-FUNCTION with a computed name"),
        "{message}"
    );
    assert_eq!(findings(dir.path()), [finding.as_str()]);

    let dir = project(&[("lib.p", LIB), ("main.p", &main)]);
    let (refused, message) = refused(dir.path());
    assert!(!refused, "{message}");
    assert!(!message.contains("computed name"), "{message}");
    assert_eq!(findings(dir.path()), [finding.as_str()]);
}

#[test]
fn a_file_with_more_calls_than_are_followed_has_a_finding() {
    let calls = "RUN other.p.\n".repeat(20_001);
    let (found, was_refused, message) = outcome(&calls);
    let last = PRELUDE.lines().count() + 20_001;
    assert_eq!(found, [format!("CL013 main.p:{last}")]);
    assert!(was_refused && message.contains(HANDLE), "{message}");

    let (found, was_refused, message) = outcome(&"RUN other.p.\n".repeat(20_000));
    assert!(found.is_empty(), "{found:?}");
    assert!(!was_refused, "{message}");
}

#[test]
fn calls_that_oxabl_follows_have_no_finding() {
    let (found, was_refused, message) = outcome(
        "RUN lib.p PERSISTENT SET h.\nRUN total IN h.\nRUN total IN THIS-PROCEDURE.\n\
         SUBSCRIBE \"e\" ANYWHERE.\nPUBLISH c.",
    );
    assert!(found.is_empty(), "{found:?}");
    assert!(!was_refused, "{message}");
}

#[test]
fn a_call_in_an_include_is_judged_with_the_unit_that_includes_it() {
    let call = ("call.i", "RUN total IN hLib.\n");
    let declare = "DEFINE VARIABLE hLib AS HANDLE NO-UNDO.\n";
    let set = format!("{declare}RUN lib.p PERSISTENT SET hLib.\n{{call.i}}\n");
    let followed = project(&[("lib.p", LIB), call, ("main.p", &set)]);
    assert_eq!(findings(followed.path()), Vec::<String>::new());

    let unset = format!("{declare}{{call.i}}\n");
    let unfollowed = project(&[("lib.p", LIB), call, ("main.p", &unset)]);
    assert_eq!(findings(unfollowed.path()), ["CL013 main.p:2"]);
    assert!(refused(unfollowed.path()).0);
}
