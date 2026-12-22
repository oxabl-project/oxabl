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
