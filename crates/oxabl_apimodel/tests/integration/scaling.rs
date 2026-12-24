//! The list entries that the model reads grow with the size of a file, not with
//! its square. The model counts them for each file (`test_tally`).

use oxabl_common::test_tally::{MODEL_STEP, counts};

use super::{model_of, root_path};

/// An include that declares a method, with a name that the includer gives.
const METHOD: &str = "  METHOD PUBLIC VOID {1}():\n  END METHOD.\n";
/// An include for the body of a procedure.
const BODY: &str = "  MESSAGE {1}.\n";

/// A class of `members` members of each kind that the model looks things up
/// for.
fn class(name: &str, members: usize) -> String {
    let fields: String = (0..members / 8)
        .map(|i| format!("\n    FIELD f{i} AS INTEGER"))
        .collect();
    let last = members / 8 - 1;
    let declared: String = (0..members)
        .map(|i| match i % 6 {
            0 => format!("  @Note.\n  METHOD PUBLIC VOID m{i}():\n  END METHOD.\n"),
            1 => format!("  METHOD PUBLIC {{&type}} m{i}():\n  END METHOD.\n"),
            2 => format!("  METHOD PUBLIC VOID m{i}({{&none}}):\n  END METHOD.\n"),
            3 => format!("  {{scale/method.i m{i}}}\n"),
            4 => {
                format!("  DEFINE TEMP-TABLE t{i} NO-UNDO\n    FIELD a LIKE big.f{last}.\n")
            }
            _ => {
                format!("  DEFINE VARIABLE v{i} AS INTEGER NO-UNDO VIEW-AS FILL-IN SIZE 1 BY 1.\n")
            }
        })
        .collect();
    format!(
        "CLASS scale.{name}:\n  &GLOBAL-DEFINE type INTEGER\n  &GLOBAL-DEFINE none\n  \
         DEFINE TEMP-TABLE big NO-UNDO{fields}.\n{declared}END CLASS.\n"
    )
}

/// A procedure file of `routines` routines.
fn procedure(routines: usize) -> String {
    let declared = (0..routines).map(|i| match i % 3 {
        0 => format!("FUNCTION f{i} RETURNS INTEGER () FORWARD.\n"),
        1 => format!("PROCEDURE p{i}:\n  {{scale/body.i {i}}}\nEND PROCEDURE.\n"),
        _ => format!("@Note.\nPROCEDURE q{i}:\nEND PROCEDURE.\n"),
    });
    let defined = (0..routines)
        .step_by(3)
        .map(|i| format!("FUNCTION f{i} RETURNS INTEGER ():\nEND FUNCTION.\n"));
    declared.chain(defined).collect()
}

/// The steps that the model of `text` at `path` takes.
fn steps(path: &str, text: &str) -> usize {
    let model = model_of(
        &[
            (path, text),
            ("src/scale/method.i", METHOD),
            ("src/scale/body.i", BODY),
        ],
        1,
    );
    assert!(
        model.types.iter().map(|t| t.members.len()).sum::<usize>()
            + model
                .programs
                .iter()
                .map(|p| p.routines.len())
                .sum::<usize>()
            > 500
    );
    counted_steps(path)
}

/// The steps that a model counted for the file at `path`.
fn counted_steps(path: &str) -> usize {
    let label = root_path(path).display().to_string();
    let counted = counts().unwrap_or_else(|| panic!("no counts in this build"));
    counted
        .iter()
        .filter(|(of, event, _)| *of == label && *event == MODEL_STEP)
        .map(|(_, _, n)| n)
        .sum()
}

/// Four times the file costs about four times the steps.
fn assert_linear(small: usize, large: usize) {
    assert!(small > 0, "the model counted nothing");
    assert!(
        large * 2 <= small * 9,
        "{small} steps for the small file and {large} for the large one"
    );
}

#[test]
fn a_class_of_four_times_the_members_costs_about_four_times_the_steps() {
    let small = steps("src/scale/A.cls", &class("A", 1000));
    let large = steps("src/scale/B.cls", &class("B", 4000));
    assert_linear(small, large);
}

#[test]
fn a_program_of_four_times_the_routines_costs_about_four_times_the_steps() {
    let small = steps("src/scale/a.p", &procedure(1000));
    let large = steps("src/scale/b.p", &procedure(4000));
    assert_linear(small, large);
}

/// An include with one string that holds `braces` references, each in the one
/// before it, and no end for any but the last.
#[test]
fn a_string_of_four_times_the_braces_costs_about_four_times_the_steps() {
    let steps = |path: &str, braces: usize| {
        let text = format!("MESSAGE \"{}&name}}\".\n", "{".repeat(braces));
        let model = model_of(&[(path, &text)], 1);
        assert_eq!(model.includes[0].named_references[0].name, "name");
        counted_steps(path)
    };
    let small = steps("src/scale/a.i", 1000);
    let large = steps("src/scale/b.i", 4000);
    assert_linear(small, large);
}
