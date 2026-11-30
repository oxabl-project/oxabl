//! `oxabl check` and `missing-return` (NL005): a method, function or property
//! getter with a return type whose body can reach its end without `RETURN`.
//!
//! All fixtures are synthetic ABL.

use std::fs;
use std::process::Command;

use serde_json::Value;
use tempfile::TempDir;

const CONFIG: &str = "[workspace]\nname = \"p\"\n[workspace.sources]\ninclude_paths = [\".\"]\n\
     [workspace.lint]\nenable = [\"strict.nulls\"]\n";

/// What one NL005 finding says and where it sits.
#[derive(Debug, PartialEq, Eq)]
struct Finding {
    line: u64,
    column: u64,
    message: String,
}

fn check_with(config: &str, files: &[(&str, &str)], target: &str) -> Vec<Finding> {
    check_args(config, files, &[target])
}

fn check_args(config: &str, files: &[(&str, &str)], args: &[&str]) -> Vec<Finding> {
    let dir = TempDir::new().unwrap();
    fs::write(dir.path().join("oxabl.toml"), config).unwrap();
    for (name, text) in files {
        fs::write(dir.path().join(name), text).unwrap();
    }
    let out = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .current_dir(dir.path())
        .args(["check", "--no-format", "--json"])
        .args(args)
        .output()
        .unwrap();
    let report: Value = serde_json::from_slice(&out.stdout)
        .unwrap_or_else(|e| panic!("{e}: {}", String::from_utf8_lossy(&out.stderr)));
    report["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .filter(|d| d["code"] == "NL005")
        .map(|d| Finding {
            line: d["start"]["line"].as_u64().unwrap(),
            column: d["start"]["column"].as_u64().unwrap(),
            message: d["message"].as_str().unwrap().to_string(),
        })
        .collect()
}

fn check(name: &str, source: &str) -> Vec<Finding> {
    check_with(CONFIG, &[(name, source)], name)
}

/// A class with one `LOGICAL` method whose body is `body`.
fn method(body: &str) -> String {
    format!(
        "CLASS M:\n  METHOD PUBLIC LOGICAL m(INPUT p AS INTEGER):\n{body}\n  END METHOD.\nEND CLASS.\n"
    )
}

/// `source` has no finding. The message names the source when it has one.
fn assert_none(what: &str, name: &str, source: &str) {
    let found = check(name, source);
    assert!(found.is_empty(), "{what}: {found:?}\n{source}");
}

#[test]
fn a_method_that_returns_on_one_path_only_is_reported_on_its_end() {
    let source = "class Flow:\n   method public logical hasLines(input piOrder as integer):\n      if piOrder = 0 then\n         return false.\n   end method.\nend class.\n";
    assert_eq!(
        check("flow.cls", source),
        [Finding {
            line: 5,
            column: 4,
            message: "`hasLines` returns LOGICAL, but a path reaches the end without RETURN \
                      and returns ?"
                .to_string(),
        }]
    );
}

#[test]
fn a_method_with_a_body_that_never_returns_is_reported() {
    let found = check("m.cls", &method("    p = 1."));
    assert_eq!(found.len(), 1, "{found:?}");
    assert_eq!(found[0].line, 4);
    assert!(
        found[0].message.starts_with("`m` returns LOGICAL"),
        "{found:?}"
    );
}

#[test]
fn the_message_names_the_declared_type() {
    let source = "CLASS M:\n  METHOD PUBLIC Progress.Json.ObjectModel.JsonObject o():\n  END METHOD.\n  \
                  METHOD PUBLIC CHARACTER EXTENT s():\n  END METHOD.\nEND CLASS.\n";
    let messages: Vec<String> = check("m.cls", source)
        .into_iter()
        .map(|f| f.message)
        .collect();
    assert_eq!(
        messages,
        [
            "`o` returns Progress.Json.ObjectModel.JsonObject, but a path reaches the end \
             without RETURN and returns ?",
            "`s` returns CHARACTER EXTENT, but a path reaches the end without RETURN and \
             returns ?",
        ]
    );
}

#[test]
fn a_path_that_leaves_the_routine_does_not_reach_the_end() {
    let cases = [
        ("return on every path", "    RETURN TRUE."),
        (
            "if and else both return",
            "    IF p = 1 THEN RETURN TRUE.\n    ELSE RETURN FALSE.",
        ),
        (
            "an early return then a final return",
            "    IF p = 1 THEN RETURN FALSE.\n    RETURN TRUE.",
        ),
        (
            "case with otherwise",
            "    CASE p:\n      WHEN 1 THEN RETURN TRUE.\n      OTHERWISE RETURN FALSE.\n    END CASE.",
        ),
        ("return error", "    RETURN ERROR \"no\"."),
        (
            "undo and throw",
            "    UNDO, THROW NEW Progress.Lang.AppError(\"no\", 1).",
        ),
        ("throw", "    THROW NEW Progress.Lang.AppError(\"no\", 1)."),
        (
            "undo and return",
            "    DO ON ERROR UNDO, RETURN:\n      p = 1 / p.\n      RETURN TRUE.\n    END.",
        ),
        ("stop", "    STOP."),
        ("quit", "    QUIT."),
        (
            "a loop that nothing leaves",
            "    REPEAT:\n      p = p + 1.\n    END.",
        ),
        (
            "a while loop with a constant true condition",
            "    DO WHILE TRUE:\n      IF p > 3 THEN RETURN TRUE.\n      p = p + 1.\n    END.",
        ),
        (
            "a return in a finally block",
            "    DO ON ERROR UNDO, THROW:\n      RETURN TRUE.\n      FINALLY:\n        p = 1.\n      END FINALLY.\n    END.",
        ),
        (
            "a catch block that returns",
            "    DO ON ERROR UNDO, THROW:\n      RETURN TRUE.\n      CATCH e AS Progress.Lang.Error:\n        RETURN FALSE.\n      END CATCH.\n    END.",
        ),
        (
            "a catch block that throws",
            "    DO ON ERROR UNDO, THROW:\n      RETURN TRUE.\n      CATCH e AS Progress.Lang.Error:\n        UNDO, THROW e.\n      END CATCH.\n    END.",
        ),
        (
            "a transaction block with the default error handling",
            "    DO TRANSACTION:\n      p = 1 / p.\n      RETURN TRUE.\n    END.",
        ),
        ("a bare return", "    RETURN."),
    ];
    for (what, body) in cases {
        assert_none(what, "m.cls", &method(body));
    }
}

#[test]
fn a_path_that_ends_without_a_return_is_reported() {
    let cases = [
        ("a missing else", "    IF p = 1 THEN RETURN TRUE."),
        (
            "an else that does not return",
            "    IF p = 1 THEN RETURN TRUE.\n    ELSE p = 2.",
        ),
        (
            "case without otherwise",
            "    CASE p:\n      WHEN 1 THEN RETURN TRUE.\n      WHEN 2 THEN RETURN FALSE.\n    END CASE.",
        ),
        (
            "case whose otherwise does not return",
            "    CASE p:\n      WHEN 1 THEN RETURN TRUE.\n      OTHERWISE p = 2.\n    END CASE.",
        ),
        ("an empty body", ""),
        (
            "a loop that can end before its return",
            "    DO WHILE p < 3:\n      RETURN TRUE.\n    END.",
        ),
        (
            "a for each that finds nothing",
            "    FOR EACH Item NO-LOCK:\n      RETURN TRUE.\n    END.",
        ),
        (
            "a catch block that falls through",
            "    DO ON ERROR UNDO, THROW:\n      RETURN TRUE.\n      CATCH e AS Progress.Lang.Error:\n        p = 1.\n      END CATCH.\n    END.",
        ),
        (
            "an error that the block leaves",
            "    DO ON ERROR UNDO, LEAVE:\n      p = 1 / p.\n      RETURN TRUE.\n    END.",
        ),
        (
            "a final return inside a block that a path skips",
            "    IF p = 1 THEN DO:\n      RETURN TRUE.\n    END.",
        ),
        (
            "a finally block after a body that falls through",
            "    DO ON ERROR UNDO, THROW:\n      p = 1.\n      FINALLY:\n        p = 2.\n      END FINALLY.\n    END.",
        ),
    ];
    for (what, body) in cases {
        let source = method(body);
        let found = check("m.cls", &source);
        assert_eq!(found.len(), 1, "{what}: {found:?}\n{source}");
        assert_eq!(found[0].column, 3, "{what}: {found:?}");
    }
}

#[test]
fn a_routine_without_a_return_value_is_not_reported() {
    let source = "CLASS M:\n  \
        CONSTRUCTOR PUBLIC M():\n    DEFINE VARIABLE x AS INTEGER NO-UNDO.\n  END CONSTRUCTOR.\n  \
        DESTRUCTOR PUBLIC M():\n    DEFINE VARIABLE x AS INTEGER NO-UNDO.\n  END DESTRUCTOR.\n  \
        METHOD PUBLIC VOID v():\n    DEFINE VARIABLE x AS INTEGER NO-UNDO.\n  END METHOD.\n  \
        METHOD PUBLIC ABSTRACT LOGICAL a().\n  \
        DEFINE PUBLIC PROPERTY P AS CHARACTER NO-UNDO GET. SET.\n  \
        DEFINE PUBLIC PROPERTY Q AS CHARACTER NO-UNDO GET:\n    RETURN \"q\".\n  END GET.\n  \
        SET(INPUT v AS CHARACTER):\n    DEFINE VARIABLE x AS INTEGER NO-UNDO.\n  END SET.\n\
        END CLASS.\n";
    assert_none("routines with no return value", "m.cls", source);
}

#[test]
fn a_user_function_is_reported_on_its_end_function() {
    let source = "FUNCTION f1 RETURNS LOGICAL (INPUT x AS INTEGER):\n  IF x = 1 THEN RETURN TRUE.\nEND FUNCTION.\n\
                  FUNCTION f2 RETURNS LOGICAL (INPUT x AS INTEGER):\n  RETURN x = 1.\nEND FUNCTION.\n\
                  FUNCTION f3 RETURNS LOGICAL (INPUT x AS INTEGER) FORWARD.\n\
                  FUNCTION f4 RETURNS LOGICAL (INPUT x AS INTEGER) IN SUPER.\n\
                  FUNCTION f5 RETURNS CHARACTER (INPUT x AS INTEGER):\n  x = 1.\nEND FUNCTION.\n";
    assert_eq!(
        check("f.p", source),
        [
            Finding {
                line: 3,
                column: 1,
                message: "`f1` returns LOGICAL, but a path reaches the end without RETURN and \
                          returns ?"
                    .to_string(),
            },
            Finding {
                line: 11,
                column: 1,
                message: "`f5` returns CHARACTER, but a path reaches the end without RETURN and \
                          returns ?"
                    .to_string(),
            },
        ]
    );
}

#[test]
fn a_computed_getter_that_can_end_without_a_return_is_reported() {
    let source = "CLASS M:\n  DEFINE PUBLIC PROPERTY P AS CHARACTER NO-UNDO\n    GET:\n      IF TRUE THEN\n        RETURN \"x\".\n    END GET.\n    SET.\nEND CLASS.\n";
    assert_eq!(
        check("m.cls", source),
        [Finding {
            line: 6,
            column: 5,
            message: "The getter of `P` returns CHARACTER, but a path reaches the end without \
                      RETURN and returns ?"
                .to_string(),
        }]
    );
}

#[test]
fn a_routine_that_the_analysis_cannot_see_whole_is_not_judged() {
    let files = [
        (
            "unseen.p",
            "FUNCTION f RETURNS LOGICAL (INPUT x AS INTEGER):\n  {missing.i}\nEND FUNCTION.\n\
             FUNCTION g RETURNS LOGICAL (INPUT x AS INTEGER):\n  IF x = 1 THEN RETURN TRUE.\n  {missing.i}\nEND FUNCTION.\n",
        ),
        (
            "macro.p",
            "FUNCTION f RETURNS LOGICAL (INPUT x AS INTEGER):\n  IF x = 1 THEN RETURN TRUE.\n  {&tail}\nEND FUNCTION.\n",
        ),
        (
            "recovered.p",
            "FUNCTION f RETURNS LOGICAL (INPUT x AS INTEGER):\n  IF x = 1 THEN RETURN TRUE.\n  IF THEN.\nEND FUNCTION.\n",
        ),
        (
            "unclosed.p",
            "FUNCTION f RETURNS LOGICAL (INPUT x AS INTEGER):\n  IF x = 1 THEN RETURN TRUE.\n",
        ),
    ];
    for (name, source) in files {
        assert_none("a routine of an unknown shape", name, source);
    }
}

#[test]
fn an_include_that_holds_a_whole_routine_reports_in_the_include() {
    let files = [
        (
            "fn.i",
            "FUNCTION f RETURNS LOGICAL (INPUT x AS INTEGER):\n  IF x = 1 THEN RETURN TRUE.\nEND FUNCTION.\n",
        ),
        ("main.p", "{fn.i}\nMESSAGE f(1).\n"),
    ];
    let found = check_with(CONFIG, &files, "fn.i");
    assert_eq!(found.len(), 1, "{found:?}");
    assert_eq!((found[0].line, found[0].column), (3, 1));
}

#[test]
fn the_rule_is_off_until_its_group_is_enabled() {
    let config = "[workspace]\nname = \"p\"\n";
    let source = method("    p = 1.");
    assert!(check_with(config, &[("m.cls", &source)], "m.cls").is_empty());
    let named = "[workspace]\nname = \"p\"\n[workspace.lint]\nmissing-return = \"warn\"\n";
    assert_eq!(check_with(named, &[("m.cls", &source)], "m.cls").len(), 1);
}

#[test]
fn an_if_directive_in_the_body_is_judged_only_when_the_preprocessor_decided_it() {
    let source = "FUNCTION f RETURNS LOGICAL (INPUT x AS INTEGER):\n&IF DEFINED(zzz) &THEN\n  RETURN TRUE.\n&ENDIF\nEND FUNCTION.\n";
    let files = [("f.p", source)];
    let decided = check_args(CONFIG, &files, &["f.p"]);
    assert_eq!(decided.len(), 1, "{decided:?}");
    let undecided = check_args(CONFIG, &files, &["--no-preprocess", "f.p"]);
    assert!(undecided.is_empty(), "{undecided:?}");
}

#[test]
fn an_include_that_was_not_expanded_hides_the_end_of_the_routine() {
    let source = "FUNCTION f RETURNS LOGICAL (INPUT x AS INTEGER):\n  IF x = 1 THEN RETURN TRUE.\n  {tail.i}\nEND FUNCTION.\n";
    let files = [("f.p", source), ("tail.i", "RETURN FALSE.\n")];
    let expanded = check_args(CONFIG, &files, &["f.p"]);
    assert!(expanded.is_empty(), "{expanded:?}");
    let unexpanded = check_args(CONFIG, &files, &["--no-preprocess", "f.p"]);
    assert!(unexpanded.is_empty(), "{unexpanded:?}");
}
