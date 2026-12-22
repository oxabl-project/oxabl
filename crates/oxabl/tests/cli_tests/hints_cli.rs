//! Hints on findings (`docs/design/finding-hints.md`), through `oxabl check`.
//! Synthetic ABL only.

use serde_json::{Value, json};

use crate::project::{Project, apply_fix, fix_titles, rows};

const CONF: &str = "[workspace]\nname = \"hints\"\n\n[workspace.schema]\nfiles = [\"schema.df\"]\n";
const CONF_INCLUDE: &str = "[workspace]\nname = \"hints\"\n\n[workspace.sources]\ninclude_paths = [\".\"]\n\n[workspace.schema]\nfiles = [\"schema.df\"]\n";

const SCHEMA: &str = "ADD SEQUENCE \"Next-Order\"\n\
ADD TABLE \"Customer\"\n\
ADD FIELD \"Cust-Num\" OF \"Customer\" AS integer\n\
ADD FIELD \"Price-A\" OF \"Customer\" AS decimal\n\
ADD FIELD \"Price-B\" OF \"Customer\" AS decimal\n\
ADD FIELD \"Addr1\" OF \"Customer\" AS character\n\
ADD FIELD \"Zip\" OF \"Customer\" AS character\n\
ADD FIELD \"Contact-Name\" OF \"Customer\" AS character\n\
ADD FIELD \"Contact-Names\" OF \"Customer\" AS character\n\
ADD TABLE \"Supplier\"\n\
ADD FIELD \"Supp-Num\" OF \"Supplier\" AS integer\n";

fn project(config: &str, main: &str) -> Project {
    let project = Project::new(config);
    project.write("schema.df", SCHEMA);
    project.write("main.p", main);
    project
}

/// The one LINT0003 row of `main.p` whose whole source is `text`.
fn field_row(text: &str) -> Value {
    let report = project(CONF, text).report(&["main.p"]);
    let found = rows(&report, "LINT0003");
    assert_eq!(found.len(), 1, "{report}");
    found[0].clone()
}

#[track_caller]
fn assert_no_hint(row: &Value) {
    assert_eq!(row["help"], Value::Null, "{row}");
    assert_eq!(fix_titles(row), Vec::<(&str, bool)>::new(), "{row}");
}

#[test]
fn a_misspelled_field_gets_the_near_field_and_a_fix() {
    let text = "DISPLAY customer.custnum.\n";
    let row = field_row(text);
    assert_eq!(row["message"], json!("unknown field `custnum`"));
    assert_eq!(row["help"], json!("did you mean `Cust-Num`?"));
    assert_eq!(fix_titles(&row), vec![("Change to `Cust-Num`", false)]);
    assert_eq!(
        apply_fix(text, &row["fixes"][0]),
        "DISPLAY customer.Cust-Num.\n"
    );
}

#[test]
fn a_fix_of_a_guess_is_not_applied_by_fix() {
    let text = "DISPLAY customer.custnum.\n";
    let project = project(CONF, text);
    let run = project.run(&["--fix", "--no-format", "main.p"]);
    assert_eq!(project.read("main.p"), text, "{}", run.stderr);
}

#[test]
fn two_equal_candidates_are_both_named_and_get_no_fix() {
    let row = field_row("DISPLAY customer.price-c.\n");
    assert_eq!(row["help"], json!("did you mean `Price-A` or `Price-B`?"));
    assert_eq!(fix_titles(&row), Vec::<(&str, bool)>::new());
}

#[test]
fn a_name_that_is_not_clearly_near_gets_no_hint() {
    // No near field, another digit, a short name, an ambiguous abbreviation.
    for name in ["balance", "addr2", "zap", "contact-nam"] {
        assert_no_hint(&field_row(&format!("DISPLAY customer.{name}.\n")));
    }
}

#[test]
fn an_unknown_sequence_gets_the_near_sequence() {
    let row = field_row("DISPLAY NEXT-VALUE(next-ordr).\n");
    assert_eq!(row["help"], json!("did you mean `Next-Order`?"));
}

#[test]
fn an_except_entry_gets_a_field_of_the_displayed_record() {
    let row = field_row("DISPLAY customer EXCEPT custnum.\n");
    assert_eq!(row["help"], json!("did you mean `Cust-Num`?"));
}

#[test]
fn the_text_output_shows_the_hint() {
    let run = project(CONF, "DISPLAY customer.custnum.\n").run(&["--no-format", "main.p"]);
    let all = format!("{}{}", run.stdout, run.stderr);
    assert!(all.contains("  help: did you mean `Cust-Num`?\n"), "{all}");
}

#[test]
fn an_include_finding_keeps_a_hint_that_every_expansion_shares() {
    let project = project(CONF_INCLUDE, "{show.i customer}\n{show.i customer}\n");
    project.write("show.i", "DISPLAY {1}.custnum.\n");
    let report = project.report(&["--include-findings", "main.p"]);
    let found = report["include_diagnostics"].as_array().unwrap();
    assert_eq!(found.len(), 1, "{report}");
    assert_eq!(
        found[0]["help"],
        json!("did you mean `Cust-Num`?"),
        "{report}"
    );
    // A fix never edits an include file.
    assert_eq!(fix_titles(&found[0]), Vec::<(&str, bool)>::new());
}

#[test]
fn an_include_finding_drops_a_hint_that_the_expansions_do_not_share() {
    let project = project(CONF_INCLUDE, "{show.i customer}\n{show.i supplier}\n");
    project.write("show.i", "DISPLAY {1}.custnum.\n");
    let report = project.report(&["--include-findings", "main.p"]);
    let found = report["include_diagnostics"].as_array().unwrap();
    assert_eq!(found.len(), 1, "{report}");
    assert_eq!(found[0]["help"], Value::Null, "{report}");
}

/// The LINT0001 row of `name` in `main.p`, checked with `config`.
#[track_caller]
fn undefined_row(config: &str, text: &str, name: &str) -> Value {
    let project = project(config, text);
    let report = project.report(&["main.p"]);
    let found = rows(&report, "LINT0001");
    let start = text.rfind(name).unwrap();
    let row = found
        .iter()
        .find(|row| row["span"]["start"] == json!(start));
    (*row.unwrap_or_else(|| panic!("no finding on `{name}`: {report}"))).clone()
}

#[track_caller]
fn assert_hint(text: &str, name: &str, hint: &str) {
    let row = undefined_row(CONF, text, name);
    assert_eq!(row["help"], json!(hint), "{row}");
}

#[test]
fn a_misspelled_variable_gets_the_near_one_and_a_fix() {
    let text = "DEFINE VARIABLE orderTotal AS INTEGER.\nDISPLAY ordrTotal.\n";
    let row = undefined_row(CONF, text, "ordrTotal");
    assert_eq!(row["message"], json!("undefined symbol `ordrTotal`"));
    assert_eq!(row["help"], json!("did you mean `orderTotal`?"));
    assert_eq!(fix_titles(&row), vec![("Change to `orderTotal`", false)]);
    assert_eq!(
        apply_fix(text, &row["fixes"][0]),
        "DEFINE VARIABLE orderTotal AS INTEGER.\nDISPLAY orderTotal.\n"
    );
}

#[test]
fn a_record_and_a_function_get_their_own_kind_of_name() {
    assert_hint(
        "DISPLAY custmer.cust-num.\n",
        "custmer",
        "did you mean `Customer`?",
    );
    assert_hint(
        "DEFINE TEMP-TABLE ttOrder FIELD n AS INTEGER.\nDISPLAY ttOrdr.n.\n",
        "ttOrdr",
        "did you mean `ttOrder`?",
    );
    // A function is used before its text.
    assert_hint(
        "DISPLAY totalOf(1).\nFUNCTION totalsOf RETURNS INTEGER (n AS INTEGER):\n  RETURN n.\nEND.\n",
        "totalOf",
        "did you mean `totalsOf`?",
    );
}

#[test]
fn a_name_of_another_routine_says_where_it_is() {
    assert_hint(
        "PROCEDURE p1:\n  DEFINE VARIABLE cOut AS CHARACTER.\nEND.\nPROCEDURE p2:\n  DISPLAY cOut.\nEND.\n",
        "cOut",
        "`cOut` is defined in procedure `p1`, not here",
    );
    // The routine that holds it comes after the use.
    assert_hint(
        "DISPLAY cOut.\nFUNCTION f1 RETURNS INTEGER (cOut AS INTEGER):\n  RETURN cOut.\nEND.\n",
        "cOut.\nFUNCTION",
        "`cOut` is defined in function `f1`, not here",
    );
    assert_hint(
        "DO ON ERROR UNDO, THROW:\n  CATCH oops AS Progress.Lang.Error:\n  END CATCH.\nEND.\nDISPLAY oops.\n",
        "oops.\n",
        "`oops` is the variable of a `CATCH` block and ends with it",
    );
}

#[test]
fn a_name_that_the_use_cannot_see_is_no_candidate() {
    for text in [
        "PROCEDURE p1:\n  DEFINE VARIABLE orderTotal AS INTEGER.\nEND.\nDISPLAY ordrTotal.\n",
        "DISPLAY ordrTotal.\nDEFINE VARIABLE orderTotal AS INTEGER.\n",
    ] {
        assert_no_hint(&undefined_row(CONF, text, "ordrTotal"));
    }
}

#[test]
fn a_file_that_can_lack_a_declaration_gets_no_hint() {
    let declared = "DEFINE VARIABLE orderTotal AS INTEGER.\nDISPLAY ordrTotal.\n";
    let broken = format!("{declared}DISPLAY (.\n");
    assert_no_hint(&undefined_row(CONF, &broken, "ordrTotal"));
    let missing = format!("{{absent.i}}\n{declared}");
    assert_no_hint(&undefined_row(CONF_INCLUDE, &missing, "ordrTotal"));
    let project = project(CONF, "");
    project.write("part.i", declared);
    let report = project.report(&["part.i"]);
    for row in rows(&report, "LINT0001") {
        assert_no_hint(row);
    }
}

#[test]
fn two_equal_names_are_both_named_and_no_near_name_gets_no_hint() {
    let declared = "DEFINE VARIABLE totalA AS INTEGER.\nDEFINE VARIABLE totalB AS INTEGER.\n";
    let text = format!("{declared}DISPLAY totalC.\n");
    let row = undefined_row(CONF, &text, "totalC");
    assert_eq!(row["help"], json!("did you mean `totalA` or `totalB`?"));
    assert_eq!(fix_titles(&row), Vec::<(&str, bool)>::new());
    let text = format!("{declared}DISPLAY balance.\n");
    assert_no_hint(&undefined_row(CONF, &text, "balance"));
}

const CONF_CALLS: &str =
    "[workspace]\nname = \"hints\"\n\n[workspace.lint]\nenable = [\"strict.calls\"]\n";

/// The one CL007 row of `use_` after the declaration of `o` as `class`.
#[track_caller]
fn member_row(class: &str, use_: &str) -> Value {
    let text = format!("DEFINE VARIABLE o AS {class} NO-UNDO.\nMESSAGE {use_}.\n");
    let report = project(CONF_CALLS, &text).report(&["main.p"]);
    let found = rows(&report, "CL007");
    assert_eq!(found.len(), 1, "{report}");
    found[0].clone()
}

const CHECK: &str = "Check the name in the Progress documentation.";

#[test]
fn an_unknown_member_gets_the_near_member_that_the_use_can_reach() {
    let error = "Progress.Lang.AppError";
    for (use_, near) in [
        // A method of the type, one of every object, and a property.
        ("o:GetMesage(1)", "GetMessage"),
        ("o:GetClas()", "GetClass"),
        ("o:ReturnValu", "ReturnValue"),
        // A value of an enum, written after its type name.
        ("Progress.Reflect.AccessMode:Publc", "Public"),
    ] {
        let row = member_row(error, use_);
        assert_eq!(
            row["help"],
            json!(format!("did you mean `{near}`? {CHECK}")),
            "{use_}"
        );
        assert_eq!(
            fix_titles(&row),
            vec![(format!("Change to `{near}`").as_str(), false)],
            "{use_}"
        );
    }
    // A method is no candidate for a use with no parentheses, and nothing is near.
    for use_ in ["o:GetMesage", "o:Recalculate()"] {
        let row = member_row(error, use_);
        assert_eq!(row["help"], json!(CHECK), "{use_}");
        assert_eq!(fix_titles(&row), Vec::<(&str, bool)>::new(), "{use_}");
    }
}

#[test]
fn a_near_protected_member_is_named_as_one_and_gets_no_fix() {
    let runner = "OpenEdge.ABLUnit.Runner.ABLRunner";
    let row = member_row(runner, "o:RecursDir()");
    assert_eq!(
        row["help"],
        json!(format!(
            "did you mean `RecurseDir`, which is `PROTECTED`? {CHECK}"
        ))
    );
    assert_eq!(fix_titles(&row), Vec::<(&str, bool)>::new());

    let list = "OpenEdge.ABLUnit.Results.TestResultList";
    let row = member_row(list, "o:InsertElementz()");
    assert_eq!(
        row["help"],
        json!(format!(
            "did you mean `InsertElement` (`PROTECTED`) or `InsertElements` (`PROTECTED`)? {CHECK}"
        ))
    );
    assert_eq!(fix_titles(&row), Vec::<(&str, bool)>::new());
}

#[test]
fn a_wrong_count_names_the_first_argument_or_parameter_that_does_not_fit() {
    const HELP: &str = "Pass one argument for each `DEFINE ... PARAMETER`, in order.";
    let callee = "PROCEDURE p:\n    \
        DEFINE INPUT PARAMETER iOrder AS INTEGER NO-UNDO.\n    \
        DEFINE OUTPUT PARAMETER dTotal AS DECIMAL NO-UNDO.\n\
        END PROCEDURE.\n";
    let calls = [
        (
            "RUN p (1).",
            "parameter 2 is the first with no argument: it is `OUTPUT`, of type DECIMAL.",
        ),
        (
            "RUN p (OUTPUT d).",
            "argument 1 is the first that does not fit: it is passed as `OUTPUT`, and the \
             parameter is `INPUT`.",
        ),
        (
            "RUN p (1, OUTPUT d, 2).",
            "argument 3 is the first with no parameter.",
        ),
    ];
    for (call, hint) in calls {
        let text = format!("DEFINE VARIABLE d AS DECIMAL NO-UNDO.\n{call}\n{callee}");
        let report = project(CONF_CALLS, &text).report(&["main.p"]);
        let found = rows(&report, "CL003");
        assert_eq!(found.len(), 1, "{report}");
        assert_eq!(found[0]["help"], json!(format!("{hint} {HELP}")), "{call}");
        assert_eq!(fix_titles(found[0]), Vec::<(&str, bool)>::new(), "{call}");
    }
}

#[test]
fn a_member_call_names_the_counts_or_the_first_argument_that_no_overload_takes() {
    const HELP: &str = "Check the parameters of the method in the Progress documentation.";
    let report = project(
        CONF_CALLS,
        "DEFINE VARIABLE oIn AS Progress.IO.InputStream NO-UNDO.\n\
         DEFINE VARIABLE oErr AS Progress.Lang.AppError NO-UNDO.\n\
         MESSAGE oErr:GetMessage().\n\
         MESSAGE NEW Progress.Lang.AppError(1, 2, 3, 4).\n\
         oIn:Read(\"f\", 0).\n\
         oIn:Read(0, \"x\").\n",
    )
    .report(&["main.p"]);
    let found = rows(&report, "CL006");
    let helps: Vec<&str> = found
        .iter()
        .filter_map(|row| row["help"].as_str())
        .collect();
    assert_eq!(
        helps,
        vec![
            format!("`GetMessage` takes 1 argument. {HELP}"),
            format!("`NEW Progress.Lang.AppError` takes 0, 1 or 2 arguments. {HELP}"),
            format!(
                "argument 2 is the first that does not fit: it is `INTEGER`, and `CHARACTER` \
                 or `LONGCHAR` is taken there. {HELP}"
            ),
            format!(
                "argument 1 is the first that does not fit: it is `INTEGER`, and `CHARACTER` \
                 is taken there. {HELP}"
            ),
        ],
        "{report}"
    );
}
