//! `set-parameter-output` (PF007).
//!
//! OpenEdge 12.8.9 ran `h:SET-PARAMETER(n, type, mode, value)` on a CALL
//! object, with these results for the mode `OUTPUT` (the modes `INPUT-OUTPUT`,
//! `output` and `Output` gave the same for `TEMP-TABLE tt:HANDLE`; `INPUT` works
//! with every value):
//!
//! - error 12777: `TEMP-TABLE tt:HANDLE`, `BUFFER tt:HANDLE`, `hq:NAME`,
//!   `hq:QUERY-OFF-END`, `hb:HANDLE`, `o:Prop` (a property), `o:Fld` (a public
//!   variable) and `o:Get()` (a method call);
//! - error 10060: a literal (also `-1` and `?`), `INTEGER(1)` and `i + 1`;
//! - no error: a variable, a field `tt.k`, an element `x[1]`, `hb::k`,
//!   `hf:BUFFER-VALUE`, a chain that ends in `:BUFFER-VALUE`, and `(x[1])`;
//! - error 7365: `hf:BUFFER-VALUE(1)` of a field with no extent.

use oxabl_lint::set_parameter_output::run;

use super::check;

fn program(body: &str) -> String {
    format!(
        "DEFINE TEMP-TABLE tt NO-UNDO FIELD k AS INTEGER.\n\
         DEFINE VARIABLE h AS HANDLE NO-UNDO.\n\
         DEFINE VARIABLE hb AS HANDLE NO-UNDO.\n\
         DEFINE VARIABLE hq AS HANDLE NO-UNDO.\n\
         DEFINE VARIABLE hf AS HANDLE NO-UNDO.\n\
         DEFINE VARIABLE o AS Some.Thing NO-UNDO.\n\
         DEFINE VARIABLE i AS INTEGER NO-UNDO.\n\
         DEFINE VARIABLE x AS INTEGER NO-UNDO EXTENT 3.\n\
         {body}\n"
    )
}

/// The text of each finding span, in order.
fn found(body: &str) -> Vec<String> {
    let source = program(body);
    check(run, &source)
        .iter()
        .map(|d| source[d.span.span.start as usize..d.span.span.end as usize].to_string())
        .collect()
}

#[test]
fn a_temp_table_handle_as_output_is_reported_on_the_value() {
    let source = program("h:SET-PARAMETER(1, \"TABLE-HANDLE\", \"OUTPUT\", TEMP-TABLE tt:HANDLE).");
    let diags = check(run, &source);
    assert_eq!(diags.len(), 1, "{diags:?}");
    assert_eq!(diags[0].severity, oxabl_common::Severity::Error);
    assert_eq!(
        diags[0].message,
        "an attribute or a member cannot be an OUTPUT argument of SET-PARAMETER: it fails with error 12777"
    );
    assert_eq!(
        &source[diags[0].span.span.start as usize..diags[0].span.span.end as usize],
        "TEMP-TABLE tt:HANDLE"
    );
}

#[test]
fn every_confirmed_value_and_mode_is_reported() {
    for (value, mode) in [
        ("TEMP-TABLE tt:HANDLE", "OUTPUT"),
        ("TEMP-TABLE tt:HANDLE", "INPUT-OUTPUT"),
        ("TEMP-TABLE tt:HANDLE", "output"),
        ("TEMP-TABLE tt:HANDLE", "Output"),
        ("BUFFER tt:HANDLE", "OUTPUT"),
        ("hq:NAME", "OUTPUT"),
        ("hq:QUERY-OFF-END", "OUTPUT"),
        ("hb:HANDLE", "OUTPUT"),
        ("o:Prop", "OUTPUT"),
        ("o:Fld", "OUTPUT"),
        ("o:Get()", "OUTPUT"),
        ("\"abc\"", "OUTPUT"),
        ("-1", "OUTPUT"),
        ("?", "OUTPUT"),
        ("INTEGER(1)", "OUTPUT"),
        ("i + 1", "OUTPUT"),
    ] {
        let body = format!("h:SET-PARAMETER(1, \"INTEGER\", \"{mode}\", {value}).");
        assert_eq!(found(&body), [value], "{body}");
    }
}

#[test]
fn what_works_is_silent() {
    let control = "h:SET-PARAMETER(1, \"TABLE-HANDLE\", \"OUTPUT\", TEMP-TABLE tt:HANDLE).";
    assert_eq!(found(control).len(), 1);
    for value in [
        "hb",
        "tt.k",
        "x[1]",
        "(x[1])",
        "hb::k",
        "hf:BUFFER-VALUE",
        "hb:BUFFER-FIELD(1):BUFFER-VALUE",
        "hf:buffer-value",
        // OpenEdge fails this one with error 7365 for a field with no extent:
        // another defect than the one of the rule.
        "hf:BUFFER-VALUE(1)",
    ] {
        let body = format!("h:SET-PARAMETER(1, \"INTEGER\", \"OUTPUT\", {value}).");
        assert_eq!(found(&body), Vec::<String>::new(), "{body}");
    }
    for body in [
        // The mode INPUT takes any value.
        "h:SET-PARAMETER(1, \"TABLE-HANDLE\", \"INPUT\", TEMP-TABLE tt:HANDLE).",
        "h:SET-PARAMETER(1, \"INTEGER\", \"INPUT\", 5).",
        // A mode that the program computes.
        "h:SET-PARAMETER(1, \"TABLE-HANDLE\", c, TEMP-TABLE tt:HANDLE).",
        // The method of a class has no hyphen.
        "o:SetParameter(1, \"TABLE-HANDLE\", \"OUTPUT\", TEMP-TABLE tt:HANDLE).",
        // Fewer arguments than the four of the call.
        "h:SET-PARAMETER(1, \"TABLE-HANDLE\", \"OUTPUT\").",
    ] {
        assert_eq!(found(body), Vec::<String>::new(), "{body}");
    }
}
