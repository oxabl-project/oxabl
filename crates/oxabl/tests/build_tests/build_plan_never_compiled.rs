//! `oxabl build --plan` and a unit that no build has compiled: every plan
//! says `rebuild`, whatever the plans before it did, and the build compiles
//! the units the plan lists. The worker is the fake AVM.

use crate::common;

use std::collections::BTreeSet;

use common::built::{Built, unit};
use serde_json::Value;

fn three_units() -> Built {
    let workspace = Built::new();
    workspace.write("src/inc/a.i", "DEFINE VARIABLE x AS INTEGER NO-UNDO.\n");
    workspace.write("src/one.p", "{inc/a.i}\n");
    workspace.write("src/two.p", "MESSAGE \"two\".\n");
    workspace.write("src/three.p", "MESSAGE \"three\".\n");
    workspace
}

fn rebuild_set(plan: &Value) -> BTreeSet<String> {
    plan["units"]
        .as_array()
        .unwrap()
        .iter()
        .filter(|unit| unit["action"] == "rebuild")
        .map(|unit| {
            unit["path"]
                .as_str()
                .unwrap()
                .trim_start_matches("src/")
                .to_string()
        })
        .collect()
}

/// `src/ok.p` compiles; `off/off.p` is under a unit directory that is not on
/// the PROPATH, so no compile can find it where it is.
fn one_unit_off_the_propath() -> Built {
    let workspace = Built::with(
        "directories = [\"src\", \"off\"]\ninclude_paths = [\"src\"]",
        "",
    );
    workspace.write("src/ok.p", "MESSAGE \"ok\".\n");
    workspace.write("off/off.p", "MESSAGE \"off\".\n");
    workspace
}

fn compiled_set(workspace: &Built) -> BTreeSet<String> {
    workspace.compiled().into_iter().collect()
}

#[test]
fn two_plans_with_no_build_between_both_say_rebuild() {
    let workspace = Built::new();
    workspace.write("src/a.p", "MESSAGE \"a\".\n");

    let first = workspace.plan();
    let second = workspace.plan();

    for plan in [&first, &second] {
        assert_eq!(unit(plan, "src/a.p")["action"], "rebuild", "{plan}");
        assert_eq!(Built::reasons(plan, "src/a.p"), ["new"], "{plan}");
    }
    assert!(
        !workspace.exists("build/r"),
        "a plan must not create the output directory"
    );
}

#[test]
fn a_plan_after_a_build_with_no_change_says_up_to_date() {
    let workspace = three_units();
    workspace.plan();
    workspace.build().succeeded();

    let plan = workspace.plan();

    assert_eq!(rebuild_set(&plan), BTreeSet::new(), "{plan}");
    assert_eq!(unit(&plan, "src/one.p")["action"], "up-to-date", "{plan}");
}

#[test]
fn the_build_compiles_the_units_that_the_plans_before_it_listed() {
    let workspace = three_units();
    workspace.plan();
    let planned = rebuild_set(&workspace.plan());
    assert_eq!(planned.len(), 3, "{planned:?}");

    workspace.build().succeeded();

    assert_eq!(compiled_set(&workspace), planned);
}

#[test]
fn the_plan_and_the_build_agree_after_an_edit() {
    let workspace = three_units();
    workspace.build().succeeded();
    workspace.write("src/inc/a.i", "DEFINE VARIABLE x AS CHARACTER NO-UNDO.\n");
    workspace.plan();
    let planned = rebuild_set(&workspace.plan());
    assert_eq!(planned, BTreeSet::from(["one.p".to_string()]));
    workspace.clear_log();

    workspace.build().succeeded();

    assert_eq!(compiled_set(&workspace), planned);
}

#[test]
fn two_unkeyed_plans_with_no_build_between_both_say_rebuild() {
    let workspace = three_units();

    for plan in [workspace.plan_unkeyed(), workspace.plan_unkeyed()] {
        assert_eq!(rebuild_set(&plan).len(), 3, "{plan}");
        assert_eq!(Built::reasons(&plan, "src/one.p"), ["new"], "{plan}");
    }
    assert!(!workspace.exists("build/r"));
}

#[test]
fn an_unkeyed_plan_with_no_build_skips_the_unit_that_no_compile_can_find() {
    let workspace = one_unit_off_the_propath();

    let plans = [workspace.plan_unkeyed(), workspace.plan_unkeyed()];
    for plan in &plans {
        assert_eq!(unit(plan, "off/off.p")["action"], "skip", "{plan}");
        assert_eq!(
            unit(plan, "off/off.p")["unkeyable"],
            serde_json::json!(["not-on-propath"]),
            "{plan}"
        );
        assert_eq!(unit(plan, "src/ok.p")["action"], "rebuild", "{plan}");
    }
    workspace.build().succeeded();

    let planned = rebuild_set(&plans[1]);
    assert_eq!(planned, BTreeSet::from(["ok.p".to_string()]));
    assert_eq!(compiled_set(&workspace), planned);
}
