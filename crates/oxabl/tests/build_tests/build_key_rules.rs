//! The fail-closed rules of the compile key: a unit that cannot be keyed has
//! `key: null` and each reason in `unkeyable`; a unit that cannot compile
//! where it is has the action `skip`. The tests drive `oxabl build --plan
//! --probe` with the fake AVM.

use crate::common;

use common::keyed::Keyed;
use common::{run, stderr, stdout};
use serde_json::json;

fn assert_unkeyable(plan: &common::keyed::Plan, unit: &str, reasons: &[&str]) {
    assert_eq!(plan.key(unit), None, "{unit} has a key");
    let listed = plan.unkeyable(unit);
    for reason in reasons {
        assert!(
            listed.iter().any(|l| l == reason),
            "{unit}: no `{reason}` in {listed:?}"
        );
    }
}

#[test]
fn a_degraded_edge_set_gives_no_key_k1() {
    let workspace = Keyed::simple();
    workspace.write("src/a.p", "DEFINE VARIABLE x AS .\nMESSAGE \"a\".\n");
    workspace.write("src/ok.p", "MESSAGE \"ok\".\n");

    let plan = workspace.plan();

    assert_unkeyable(&plan, "src/a.p", &["degraded: src/a.p: parse-recovered"]);
    assert!(plan.key("src/ok.p").is_some());
}

#[test]
fn an_unmodelled_statement_names_its_file_line_and_column_k1() {
    let workspace = Keyed::simple();
    workspace.write(
        "src/a.p",
        "MESSAGE \"a\".
UNDERLINE orders.nothere:two().
",
    );

    let plan = workspace.plan();

    assert_unkeyable(
        &plan,
        "src/a.p",
        &["degraded: src/a.p: unmodelled-statement (src/a.p:2:11)"],
    );

    // The places survive the store, so the next plan gives the same reason.
    let again = workspace.plan();
    assert_unkeyable(
        &again,
        "src/a.p",
        &["degraded: src/a.p: unmodelled-statement (src/a.p:2:11)"],
    );

    let mut text = std::process::Command::new(env!("CARGO_BIN_EXE_oxabl"));
    text.current_dir(workspace.root())
        .args(["build", "--plan", "--probe"]);
    let output = run(text);
    assert_eq!(output.status.code(), Some(0), "{}", stderr(&output));
    let out = stdout(&output);
    assert!(
        out.contains("degraded: src/a.p: unmodelled-statement (src/a.p:2:11)"),
        "{out}"
    );
}

#[test]
fn an_unmodelled_statement_in_an_include_names_the_include_k1() {
    let workspace = Keyed::simple();
    workspace.write(
        "src/inc/bad.i",
        "UNDERLINE orders.nothere:two().
",
    );
    workspace.write(
        "src/a.p",
        "{inc/bad.i}
",
    );

    let plan = workspace.plan();

    assert_unkeyable(
        &plan,
        "src/a.p",
        &["degraded: src/a.p: unmodelled-statement (src/inc/bad.i:1:11)"],
    );
}

#[test]
fn an_unmodelled_statement_in_a_class_names_the_class_k1() {
    let workspace = Keyed::simple();
    workspace.write(
        "src/a.p",
        "DEFINE VARIABLE o AS pkg.Foo NO-UNDO.
o = NEW pkg.Foo().
",
    );
    workspace.write(
        "src/pkg/Foo.cls",
        "CLASS pkg.Foo:
  UNDERLINE orders.nothere:two().
END CLASS.
",
    );

    let plan = workspace.plan();

    assert_unkeyable(
        &plan,
        "src/a.p",
        &["degraded: src/pkg/Foo.cls: unmodelled-statement (src/pkg/Foo.cls:2:13)"],
    );
}

#[test]
fn a_degraded_include_in_the_closure_gives_no_key_k1() {
    let workspace = Keyed::simple();
    workspace.write("src/a.p", "{inc/b.i}\n");
    workspace.write("src/ok.p", "{inc/c.i}\n");
    workspace.write("src/inc/c.i", "MESSAGE \"c\".\n");
    workspace.write("src/inc/b.i", "{inc/c.i}\nDEFINE VARIABLE x AS .\n");

    let plan = workspace.plan();

    assert_eq!(plan.key("src/a.p"), None, "{}", plan.unit("src/a.p"));
    assert!(plan.key("src/ok.p").is_some());
}

#[test]
fn an_unresolved_include_gives_no_key_k2() {
    let workspace = Keyed::simple();
    workspace.write("src/a.p", "{inc/b.i}\nMESSAGE \"a\".\n");
    workspace.write("src/inc/b.i", "{missing.i}\n");

    let plan = workspace.plan();

    assert_unkeyable(
        &plan,
        "src/a.p",
        &["unresolved-include: missing.i in src/a.p"],
    );
}

#[test]
fn an_unresolved_conditional_include_gives_no_key_k2() {
    let workspace = Keyed::simple();
    // The branch is a guess: `SEARCH` asks whether a file exists. A branch that
    // oxabl decides keeps no such reason (`build_plan_preprocessor`).
    workspace.write(
        "src/a.p",
        "&IF SEARCH(\"flag.txt\") = ? &THEN\n{missing.i}\n&ENDIF\nMESSAGE \"a\".\n",
    );

    let plan = workspace.plan();

    assert_eq!(plan.key("src/a.p"), None, "{}", plan.unit("src/a.p"));
}

#[test]
fn an_unresolved_class_gives_no_key_k3() {
    let workspace = Keyed::simple();
    workspace.write(
        "src/a.p",
        "DEFINE VARIABLE o AS Acme.Missing NO-UNDO.\no = NEW Acme.Missing().\n",
    );

    let plan = workspace.plan();

    assert_unkeyable(
        &plan,
        "src/a.p",
        &["unresolved-class: acme.missing in src/a.p"],
    );
}

#[test]
fn a_computed_name_in_a_conditional_include_gives_no_key_k4() {
    let workspace = Keyed::simple();
    workspace.write(
        "src/a.p",
        "&IF SEARCH(\"flag.txt\") = ? &THEN\n{{&prefix}.i}\n&ENDIF\nMESSAGE \"a\".\n",
    );

    let plan = workspace.plan();

    assert_unkeyable(&plan, "src/a.p", &["computed-name: {&prefix}.i in src/a.p"]);
}

#[test]
fn a_computed_include_name_in_the_code_gives_no_key() {
    let workspace = Keyed::simple();
    workspace.write("src/a.p", "{{&prefix}.i}\nMESSAGE \"a\".\n");

    let plan = workspace.plan();

    assert_unkeyable(&plan, "src/a.p", &["computed-name: {&prefix}.i in src/a.p"]);
}

/// A class whose name comes from a preprocessor definition.
fn defined_class(name: &str) -> String {
    format!("&GLOBAL-DEFINE n {name}\nCLASS {{&n}}:\nEND CLASS.\n")
}

#[test]
fn a_class_whose_statement_comes_from_an_include_gets_the_name_of_its_path() {
    let workspace = Keyed::simple();
    workspace.write("src/pkg/stmt.i", "CLASS pkg.Inc:\nEND CLASS.\n");
    workspace.write("src/pkg/Inc.cls", "{pkg/stmt.i}\n");

    let plan = workspace.plan();

    assert_eq!(plan.unit("src/pkg/Inc.cls")["compile_name"], "pkg/Inc.cls");
    assert!(
        plan.key("src/pkg/Inc.cls").is_some(),
        "{}",
        plan.unit("src/pkg/Inc.cls")
    );
}

#[test]
fn a_class_named_by_a_define_gets_the_name_of_its_path() {
    let workspace = Keyed::simple();
    workspace.write(
        "src/pkg/Pp.cls",
        "&GLOBAL-DEFINE n pkg.Pp\nCLASS {&n}:\nEND CLASS.\n",
    );

    let plan = workspace.plan();

    assert_eq!(plan.unit("src/pkg/Pp.cls")["compile_name"], "pkg/Pp.cls");
    assert!(
        plan.key("src/pkg/Pp.cls").is_some(),
        "{}",
        plan.unit("src/pkg/Pp.cls")
    );
}

#[test]
fn a_derived_class_name_gives_a_key_and_an_output_collision_still_skips() {
    let workspace = Keyed::new(
        "directories = [\"a\", \"b\"]\ninclude_paths = [\"a\", \"b\"]",
        "",
    );
    workspace.write("a/pkg/Pp.cls", &defined_class("pkg.Pp"));
    workspace.write("b/pkg/Pp.cls", &defined_class("pkg.Pp"));
    workspace.write("a/pkg/Qq.cls", &defined_class("pkg.Qq"));

    let plan = workspace.plan();

    assert_eq!(plan.unit("a/pkg/Qq.cls")["compile_name"], "pkg/Qq.cls");
    assert!(plan.key("a/pkg/Pp.cls").is_some());
    assert!(plan.key("a/pkg/Qq.cls").is_some());
    assert_eq!(plan.action("b/pkg/Pp.cls"), "skip");
}

#[test]
fn a_class_with_a_derived_name_is_a_class_in_the_closure_of_its_users() {
    let workspace = Keyed::simple();
    workspace.write(
        "src/use.p",
        "DEFINE VARIABLE o AS pkg.Thin NO-UNDO.\no = NEW pkg.Thin().\n",
    );
    workspace.write("src/pkg/Thin.cls", &defined_class("pkg.Thin"));
    let before = workspace.plan();
    assert!(
        before.key("src/use.p").is_some(),
        "{}",
        before.unit("src/use.p")
    );

    workspace.write(
        "src/pkg/Thin.cls",
        "&GLOBAL-DEFINE n pkg.Thin\nCLASS {&n}:\nMETHOD PUBLIC VOID Go():\nEND METHOD.\nEND CLASS.\n",
    );
    let after = workspace.plan();

    assert_ne!(before.key("src/use.p"), after.key("src/use.p"));
    assert!(after.key("src/use.p").is_some());
    assert!(after.key("src/pkg/Thin.cls").is_some());
}

#[test]
fn a_derived_class_name_that_two_entries_could_give_keeps_the_reason() {
    let workspace = Keyed::new("include_paths = [\"src\", \"src/pkg\"]", "");
    workspace.write("src/pkg/Amb.cls", &defined_class("pkg.Amb"));
    workspace.write(
        "src/pkg/Cond.cls",
        "&IF DEFINED(web_variant) = 0 &THEN\nCLASS pkg.Cond:\n&ELSE\nCLASS pkg.WebCond:\n&ENDIF\nEND CLASS.\n",
    );

    let plan = workspace.plan();

    assert_unkeyable(
        &plan,
        "src/pkg/Amb.cls",
        &["computed-name: class statement in src/pkg/Amb.cls"],
    );
    assert_unkeyable(
        &plan,
        "src/pkg/Cond.cls",
        &["conditional-name: class statement in src/pkg/Cond.cls"],
    );
}

#[test]
fn a_path_that_no_class_name_can_spell_keeps_the_reason() {
    let workspace = Keyed::simple();
    workspace.write("src/my.dir/Foo.cls", &defined_class("my.dir.Foo"));

    let plan = workspace.plan();

    assert_unkeyable(
        &plan,
        "src/my.dir/Foo.cls",
        &["computed-name: class statement in src/my.dir/Foo.cls"],
    );
}

#[test]
fn with_root_relative_include_paths_a_derived_class_name_keeps_the_reason() {
    let workspace = Keyed::new(
        "directories = [\"a\"]\nroot_relative_include_paths = [\".\"]",
        "",
    );
    workspace.write("a/pkg/Foo.cls", &defined_class("pkg.Foo"));

    let plan = workspace.plan();

    assert_unkeyable(
        &plan,
        "a/pkg/Foo.cls",
        &["computed-name: class statement in a/pkg/Foo.cls"],
    );
}

// On a file system that ignores case the unit `src/q.p` is keyed, and an edit of the workspace
// class moves its key: the class is part of what the unit compiles against.
fn assert_the_workspace_class_supplies_the_name(workspace: &Keyed, plan: &common::keyed::Plan) {
    assert!(!plan.stderr.contains("warning"), "{}", plan.stderr);
    let before = plan.key_of("src/q.p");
    workspace.write(
        "src/Acme/Util/X.cls",
        &format!("{}\n/* edited */\n", defined_class("Acme.Util.X")),
    );
    let after = workspace.plan();
    assert_eq!(after.unkeyable("src/q.p"), Vec::<String>::new());
    assert_ne!(after.key_of("src/q.p"), before);
}

// The conflict needs a file system that tells `acme.util.x` from `Acme/Util/X.cls`. A
// case-insensitive one (Windows, macOS by default) finds the workspace class for that name, so the
// library never supplies it and there is no conflict to find: the unit has a key that holds the
// class, and the build says nothing.
#[test]
fn a_derived_class_name_that_collides_with_an_external_class_is_a_class_conflict_k8() {
    let workspace = acme_workspace(false);
    workspace.write("src/Acme/Util/X.cls", &defined_class("Acme.Util.X"));

    let plan = workspace.plan();

    if common::ignores_case(workspace.root()) {
        assert_the_workspace_class_supplies_the_name(&workspace, &plan);
        return;
    }
    assert_unkeyable(&plan, "src/q.p", &["class-conflict: Acme.Util.X"]);
}

#[test]
fn a_class_statement_after_an_endif_gets_its_declared_name() {
    let workspace = Keyed::simple();
    workspace.write(
        "src/pkg/Price.cls",
        "&IF DEFINED(order) = 0 &THEN\n  &SCOPED-DEFINE order web-order\n&ENDIF\n\nCLASS pkg.Price:\nEND CLASS.\n",
    );

    let plan = workspace.plan();

    assert_eq!(
        plan.unit("src/pkg/Price.cls")["compile_name"],
        "pkg/Price.cls"
    );
    assert!(
        plan.key("src/pkg/Price.cls").is_some(),
        "{}",
        plan.unit("src/pkg/Price.cls")
    );
}

#[test]
fn a_type_statement_after_a_directive_gets_its_declared_name() {
    let workspace = Keyed::simple();
    let sources = [
        (
            "src/pkg/Api.cls",
            "&SCOPED-DEFINE x true\nINTERFACE pkg.Api:\nEND INTERFACE.\n",
        ),
        (
            "src/pkg/Color.cls",
            "&UNDEFINE x\nENUM pkg.Color:\nEND ENUM.\n",
        ),
        (
            "src/pkg/Base.cls",
            "&MESSAGE hi\nFINAL CLASS pkg.Base:\nEND CLASS.\n",
        ),
        (
            "src/pkg/Lead.cls",
            "&IF 1 = 1 &THEN\n&ENDIF CLASS pkg.Lead:\nEND CLASS.\n",
        ),
    ];
    for (path, body) in sources {
        workspace.write(path, body);
    }

    let plan = workspace.plan();

    for (path, _) in sources {
        assert!(plan.key(path).is_some(), "{}", plan.unit(path));
    }
}

#[test]
fn a_class_name_chosen_by_a_condition_gets_the_name_of_its_path() {
    let workspace = Keyed::simple();
    workspace.write(
        "src/pkg/Order.cls",
        "&IF DEFINED(web_variant) = 0 &THEN\nCLASS pkg.Order:\n&ELSE\nCLASS pkg.WebOrder:\n&ENDIF\nEND CLASS.\n",
    );
    workspace.write(
        "src/pkg/Only.cls",
        "&IF DEFINED(web_variant) = 0 &THEN\nCLASS pkg.Only:\n&ENDIF\nEND CLASS.\n",
    );
    workspace.write(
        "src/pkg/Part.cls",
        "CLASS pkg.&IF DEFINED(web_variant) = 0 &THEN Part &ELSE WebPart &ENDIF:\nEND CLASS.\n",
    );

    let plan = workspace.plan();

    for unit in ["Order", "Only", "Part"] {
        let path = format!("src/pkg/{unit}.cls");
        assert_eq!(plan.unit(&path)["compile_name"], format!("pkg/{unit}.cls"));
        assert!(plan.key(&path).is_some(), "{}", plan.unit(&path));
    }
}

#[test]
fn a_closure_file_outside_the_workspace_gives_no_key_k5() {
    let outside = tempfile::TempDir::new().unwrap();
    let external = outside.path().join("ext.i");
    std::fs::write(&external, "MESSAGE \"ext\".\n").unwrap();
    let workspace = Keyed::simple();
    workspace.write(
        "src/a.p",
        &format!("{{{}}}\nMESSAGE \"a\".\n", external.display()),
    );

    let plan = workspace.plan();

    assert_unkeyable(
        &plan,
        "src/a.p",
        &[&format!(
            "outside-workspace: {}",
            external.display().to_string().replace('\\', "/")
        )],
    );
}

#[cfg(unix)]
#[test]
fn a_unit_that_cannot_be_read_gives_no_key_k5() {
    use std::os::unix::fs::PermissionsExt;
    let workspace = Keyed::simple();
    workspace.write("src/a.p", "MESSAGE \"a\".\n");
    workspace.write("src/ok.p", "MESSAGE \"ok\".\n");
    let path = workspace.path("src/a.p");
    std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o000)).unwrap();
    if std::fs::read(&path).is_ok() {
        return;
    }

    let plan = workspace.plan();

    std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o644)).unwrap();
    assert_unkeyable(&plan, "src/a.p", &["unreadable: src/a.p"]);
    assert!(plan.key("src/ok.p").is_some());
}

#[test]
fn without_a_probe_no_unit_has_a_key_and_the_reason_is_environment_unknown_k6() {
    let workspace = Keyed::simple();
    workspace.write("src/a.p", "MESSAGE \"a\".\n");

    let plan = workspace.plan_without_probe();

    assert_eq!(plan.key("src/a.p"), None);
    assert_eq!(plan.unkeyable("src/a.p"), ["environment-unknown"]);
    assert_eq!(plan.document["environment"]["source"], "none");
    assert_eq!(plan.document["summary"]["unkeyable"], 0);
}

#[test]
fn a_startup_parameter_that_names_a_directory_makes_every_unit_unkeyable_k6() {
    let workspace = Keyed::simple();
    workspace.write("src/a.p", "MESSAGE \"a\".\n");
    workspace.write("assemblies/readme.txt", "x");
    workspace.edit_environment(|e| e["parameters"] = json!(["-assemblies assemblies"]));

    let plan = workspace.plan();

    assert_unkeyable(&plan, "src/a.p", &["unhashable-parameter: -assemblies"]);
}

#[test]
fn the_trigger_directory_is_not_part_of_the_key() {
    let workspace = Keyed::simple();
    workspace.write("src/a.p", "MESSAGE \"a\".\n");
    let without = workspace.plan();
    workspace.write("triggers/t1c.p", "TRIGGER PROCEDURE FOR CREATE OF t1.\n");
    workspace.edit_environment(|e| e["parameters"] = json!(["-trig triggers"]));

    let plan = workspace.plan();

    assert!(
        plan.key("src/a.p").is_some(),
        "{:?}",
        plan.unkeyable("src/a.p")
    );
    assert_eq!(plan.key("src/a.p"), without.key("src/a.p"));
}

#[test]
fn a_library_entry_that_is_a_directory_makes_its_users_unkeyable_k6() {
    let workspace = Keyed::new(
        "include_paths = [\"src\", \"$LIB:acme\"]",
        "[build.libraries]\nacme = \"acme-r-code\"",
    );
    workspace.write("src/a.p", "MESSAGE \"a\".\n");
    workspace.write("acme-r-code/x.r", "r-code");

    let plan = workspace.plan();

    assert_unkeyable(&plan, "src/a.p", &["unhashable-library: $LIB:acme"]);
}

#[test]
fn a_library_directory_stays_unkeyable_when_a_package_prefix_maps_to_it_k6() {
    let workspace = Keyed::new(
        "include_paths = [\"src\", \"$LIB:acme\"]",
        "[build.libraries]\nacme = \"acme-r-code\"\n[build.external_packages]\n\"Acme.Util.\" = [\"$LIB:acme\"]",
    );
    workspace.write("acme-r-code/x.r", "r-code");
    workspace.write(
        "src/a.p",
        "DEFINE VARIABLE o AS Acme.Util.Thing NO-UNDO.\no = NEW Acme.Util.Thing().\n",
    );

    let plan = workspace.plan();

    assert_unkeyable(
        &plan,
        "src/a.p",
        &[
            "unhashable-library: $LIB:acme",
            "unresolved-class: acme.util.thing in src/a.p",
        ],
    );
}

#[test]
fn a_dlc_include_that_differs_from_the_worker_copy_makes_its_users_unkeyable_k6() {
    let workspace = Keyed::example();
    workspace.write(
        "worker-dlc/src/adecomm/x.i",
        "DEFINE VARIABLE other AS INTEGER NO-UNDO.\n",
    );
    workspace.write("worker-dlc/tty/netlib/OpenEdge.Net.pl", "library bytes");
    workspace.edit_environment(|e| e["dlc_dir"] = json!("worker-dlc"));

    let plan = workspace.plan();

    assert_unkeyable(
        &plan,
        "src/ar/post.p",
        &["dlc-mirror-mismatch: $DLC/src/adecomm/x.i"],
    );
}

#[test]
fn a_dlc_include_that_both_copies_change_together_changes_the_key() {
    let workspace = Keyed::example();
    workspace.write(
        "worker-dlc/src/adecomm/x.i",
        "DEFINE VARIABLE y AS CHARACTER NO-UNDO.\n",
    );
    workspace.write("worker-dlc/tty/netlib/OpenEdge.Net.pl", "library bytes");
    let host_key = workspace.plan().key_of("src/ar/post.p");

    workspace.edit_environment(|e| e["dlc_dir"] = json!("worker-dlc"));
    workspace.write(
        "dlc/src/adecomm/x.i",
        "DEFINE VARIABLE y AS CHARACTER NO-UNDO.\n",
    );
    let agreed = workspace.plan().key_of("src/ar/post.p");
    assert_eq!(host_key, agreed, "equal copies, equal bytes, equal key");

    let changed = "DEFINE VARIABLE y AS LOGICAL NO-UNDO.\n";
    workspace.write("worker-dlc/src/adecomm/x.i", changed);
    workspace.write("dlc/src/adecomm/x.i", changed);
    assert_ne!(agreed, workspace.plan().key_of("src/ar/post.p"));
}

#[test]
fn a_unit_that_no_propath_entry_holds_is_skipped_k7() {
    let workspace = Keyed::simple();
    workspace.write("src/a.p", "MESSAGE \"a\".\n");
    workspace.write("src/elsewhere/b.p", "MESSAGE \"b\".\n");
    workspace.reconfigure("include_paths = [\"src/other\"]", "");
    workspace.write("src/other/c.p", "MESSAGE \"c\".\n");

    let plan = workspace.plan();

    assert_eq!(plan.action("src/a.p"), "skip");
    assert_unkeyable(&plan, "src/a.p", &["not-on-propath"]);
    assert_eq!(plan.unit("src/a.p")["compile_name"], json!(null));
    assert_eq!(plan.action("src/other/c.p"), "rebuild");
    assert_eq!(plan.unit("src/other/c.p")["compile_name"], "c.p");
}

#[test]
fn a_unit_that_an_earlier_entry_shadows_is_skipped_k7() {
    let workspace = Keyed::new("include_paths = [\"src/other\", \"src\"]", "");
    workspace.write("src/ar/post.p", "MESSAGE \"a\".\n");
    workspace.write("src/other/ar/post.p", "MESSAGE \"b\".\n");

    let plan = workspace.plan();

    assert_eq!(plan.action("src/ar/post.p"), "skip");
    assert_unkeyable(
        &plan,
        "src/ar/post.p",
        &["shadowed-by: src/other/ar/post.p"],
    );
    assert_eq!(
        plan.unit("src/other/ar/post.p")["compile_name"],
        "ar/post.p"
    );
    assert!(plan.key("src/other/ar/post.p").is_some());
}

#[test]
fn two_units_with_one_output_collide_and_the_smaller_path_compiles_k7() {
    let workspace = Keyed::simple();
    workspace.write("src/x.p", "MESSAGE \"p\".\n");
    workspace.write("src/x.w", "MESSAGE \"w\".\n");
    workspace.write("src/ar/Y.p", "MESSAGE \"y\".\n");
    workspace.write("src/ar/y.w", "MESSAGE \"w\".\n");

    let plan = workspace.plan();

    assert!(plan.key("src/x.p").is_some());
    assert_eq!(plan.action("src/x.w"), "skip");
    assert_unkeyable(&plan, "src/x.w", &["output-collision: src/x.p"]);
    assert_unkeyable(&plan, "src/ar/y.w", &["output-collision: src/ar/Y.p"]);
    assert_eq!(plan.document["summary"]["skipped"], 2);
}

#[test]
fn a_class_in_a_directory_that_is_not_its_package_is_skipped_k7() {
    let workspace = Keyed::simple();
    workspace.write("src/x/Foo.cls", "CLASS pkg.Foo:\nEND CLASS.\n");

    let plan = workspace.plan();

    assert_eq!(plan.action("src/x/Foo.cls"), "skip");
    assert_unkeyable(&plan, "src/x/Foo.cls", &["package-mismatch: pkg.Foo"]);
}

#[test]
fn a_class_whose_package_root_is_not_on_the_propath_is_skipped_k7() {
    let workspace = Keyed::simple();
    workspace.write("src/a/pkg/Foo.cls", "CLASS pkg.Foo:\nEND CLASS.\n");

    let plan = workspace.plan();

    assert_eq!(plan.action("src/a/pkg/Foo.cls"), "skip");
    assert_unkeyable(
        &plan,
        "src/a/pkg/Foo.cls",
        &["package-root-not-on-propath: src/a"],
    );
}

#[test]
fn a_class_with_its_package_root_on_the_propath_compiles_with_the_package_path() {
    let workspace = Keyed::new("include_paths = [\"src/a\"]", "");
    workspace.write("src/a/pkg/Foo.cls", "CLASS pkg.Foo:\nEND CLASS.\n");

    let plan = workspace.plan();

    assert_eq!(
        plan.unit("src/a/pkg/Foo.cls")["compile_name"],
        "pkg/Foo.cls"
    );
    assert!(plan.key("src/a/pkg/Foo.cls").is_some());
}

const DLC_PREFIX: &str = "[build.external_packages]\n\"Acme.Dlc.\" = [\"$DLC\"]";
const DLC_CLASS_USER: &str =
    "DEFINE VARIABLE o AS Acme.Dlc.String NO-UNDO.\no = NEW Acme.Dlc.String(\"x\").\n";

#[test]
fn a_prefix_mapped_to_dlc_is_accepted_only_through_a_hashed_library() {
    // No library on the PROPATH.
    let workspace = Keyed::new("include_paths = [\"src\"]", DLC_PREFIX);
    workspace.write("src/a.p", DLC_CLASS_USER);
    let without = workspace.plan();
    assert_unkeyable(
        &without,
        "src/a.p",
        &["unresolved-class: acme.dlc.string in src/a.p"],
    );

    // The installation's library is on the worker's own PROPATH.
    workspace.write("dlc/Acme.Dlc.pl", "dlc library");
    workspace.edit_environment(|e| e["env"]["propath"] = json!("/usr/dlc/Acme.Dlc.pl"));
    let with = workspace.plan();
    let key = with.key_of("src/a.p");
    assert!(with.unkeyable("src/a.p").is_empty());

    // Its bytes are in the key.
    workspace.write("dlc/Acme.Dlc.pl", "another dlc library");
    assert_ne!(key, workspace.plan().key_of("src/a.p"));
}

#[test]
fn a_dlc_directory_on_the_propath_does_not_supply_a_prefix_mapped_to_dlc() {
    let workspace = Keyed::new("include_paths = [\"src\"]", DLC_PREFIX);
    workspace.write("src/a.p", DLC_CLASS_USER);
    workspace.write("dlc/tty/readme", "a directory");
    workspace.edit_environment(|e| e["env"]["propath"] = json!("/usr/dlc/tty"));

    let plan = workspace.plan();

    assert_unkeyable(
        &plan,
        "src/a.p",
        &["unresolved-class: acme.dlc.string in src/a.p"],
    );
    assert_eq!(
        plan.propath("src/a.p").last().unwrap(),
        &("$DLC/tty".to_string(), "dir".to_string())
    );
}

#[test]
fn a_dlc_library_in_include_paths_supplies_a_prefix_mapped_to_dlc() {
    let workspace = Keyed::new(
        "include_paths = [\"src\", \"$DLC/tty/acme.pl\"]",
        DLC_PREFIX,
    );
    workspace.write("src/a.p", DLC_CLASS_USER);
    workspace.write("dlc/tty/acme.pl", "acme dlc library");

    let plan = workspace.plan();

    assert!(plan.key("src/a.p").is_some(), "{}", plan.unit("src/a.p"));
}

#[test]
fn a_workspace_library_supplies_its_own_prefix() {
    let workspace = Keyed::new(
        "include_paths = [\"src\", \"$LIB:acme\"]",
        "[build.libraries]\nacme = \"libs/acme.pl\"\n[build.external_packages]\n\"Acme.Util.\" = [\"$LIB:acme\"]",
    );
    workspace.write("libs/acme.pl", "acme bytes");
    workspace.write(
        "src/a.p",
        "DEFINE VARIABLE o AS Acme.Util.Thing NO-UNDO.\no = NEW Acme.Util.Thing().\n",
    );
    let plan = workspace.plan();
    let key = plan.key_of("src/a.p");
    assert!(plan.propath("src/a.p").contains(&(
        "$LIB:acme".to_string(),
        format!("sha256:{}", sha256_hex(b"acme bytes"))
    )));

    workspace.write("libs/acme.pl", "changed acme bytes");
    assert_ne!(key, workspace.plan().key_of("src/a.p"));
}

fn sha256_hex(bytes: &[u8]) -> String {
    use sha2::{Digest, Sha256};
    Sha256::digest(bytes)
        .iter()
        .map(|b| format!("{b:02x}"))
        .collect()
}

#[test]
fn a_prefix_not_listed_for_any_library_is_never_trusted_by_name() {
    let workspace = Keyed::new(
        "include_paths = [\"src\", \"$LIB:acme\"]",
        "[build.libraries]\nacme = \"libs/acme.pl\"",
    );
    workspace.write("libs/acme.pl", "acme bytes");
    workspace.write(
        "src/a.p",
        "DEFINE VARIABLE o AS Acme.Util.Thing NO-UNDO.\no = NEW Acme.Util.Thing().\n",
    );

    let plan = workspace.plan();

    assert_unkeyable(
        &plan,
        "src/a.p",
        &["unresolved-class: acme.util.thing in src/a.p"],
    );
}

#[test]
fn a_library_changes_only_the_keys_of_the_units_that_have_it_on_their_propath() {
    let workspace = Keyed::new(
        "include_paths = []\nroot_relative_include_paths = [\".\", \"libs/acme.pl\"]",
        "",
    );
    workspace.write("src/a/one.p", "MESSAGE \"1\".\n");
    workspace.write("src/b/two.p", "MESSAGE \"2\".\n");
    workspace.write("src/a/libs/acme.pl", "acme bytes");
    let before = workspace.plan();

    workspace.write("src/a/libs/acme.pl", "changed bytes");
    let after = workspace.plan();

    assert_ne!(before.key_of("src/a/one.p"), after.key_of("src/a/one.p"));
    assert_eq!(before.key_of("src/b/two.p"), after.key_of("src/b/two.p"));
}

#[test]
fn the_dlc_default_entries_are_on_every_unit_propath() {
    let workspace = Keyed::new(
        "include_paths = []\nroot_relative_include_paths = [\".\"]",
        "",
    );
    workspace.write("src/a/one.p", "MESSAGE \"1\".\n");
    workspace.write("src/b/two.p", "MESSAGE \"2\".\n");
    workspace.write("dlc/OpenEdge.Core.pl", "core");
    workspace.write("dlc/netlib/OpenEdge.Net.pl", "net");
    workspace.edit_environment(|e| {
        e["env"]["propath"] =
            json!("/usr/dlc/OpenEdge.Core.pl,/opt/other/stuff.pl,/usr/dlc/netlib/OpenEdge.Net.pl");
    });

    let plan = workspace.plan();

    let entries = |path: &str| -> Vec<String> {
        plan.propath(path)
            .into_iter()
            .map(|(entry, _)| entry)
            .collect()
    };
    assert_eq!(
        entries("src/a/one.p"),
        [
            "$OUT",
            "src/a",
            "$DLC/OpenEdge.Core.pl",
            "$DLC/netlib/OpenEdge.Net.pl"
        ]
    );
    assert_eq!(
        entries("src/b/two.p"),
        [
            "$OUT",
            "src/b",
            "$DLC/OpenEdge.Core.pl",
            "$DLC/netlib/OpenEdge.Net.pl"
        ]
    );
    assert!(
        plan.stderr.contains("/opt/other/stuff.pl"),
        "the dropped entry is named: {}",
        plan.stderr
    );
}

#[test]
fn a_unit_whose_propath_resolves_a_class_to_another_file_is_unkeyable_k9() {
    let workspace = Keyed::new(
        "directories = [\"a\", \"b\"]\nroot_relative_include_paths = [\".\"]",
        "",
    );
    workspace.write(
        "a/x.p",
        "DEFINE VARIABLE o AS pkg.Foo NO-UNDO.\no = NEW pkg.Foo().\n",
    );
    workspace.write(
        "b/y.p",
        "DEFINE VARIABLE o AS pkg.Foo NO-UNDO.\no = NEW pkg.Foo().\n",
    );
    workspace.write("a/pkg/Foo.cls", "CLASS pkg.Foo:\nEND CLASS.\n");
    workspace.write("b/pkg/Foo.cls", "CLASS pkg.Foo:\nEND CLASS.\n");
    workspace.write("a/plain.p", "MESSAGE \"plain\".\n");

    let plan = workspace.plan();

    assert_unkeyable(
        &plan,
        "b/y.p",
        &["per-unit-propath-classes: pkg.Foo (a/pkg/Foo.cls, b/pkg/Foo.cls)"],
    );
    for unit in ["a/x.p", "a/pkg/Foo.cls", "a/plain.p"] {
        assert!(
            plan.key(unit).is_some(),
            "{unit}: $OUT holds the class it found"
        );
    }
    assert_eq!(plan.action("b/pkg/Foo.cls"), "skip");
    assert_unkeyable(&plan, "b/pkg/Foo.cls", &["output-collision: a/pkg/Foo.cls"]);
    assert!(
        plan.stderr.contains("1 units"),
        "one warning counts the units: {}",
        plan.stderr
    );
}

#[test]
fn with_one_propath_the_same_classes_are_keyable() {
    let workspace = Keyed::new("include_paths = [\"a\"]\ndirectories = [\"a\"]", "");
    workspace.write(
        "a/x.p",
        "DEFINE VARIABLE o AS pkg.Foo NO-UNDO.\no = NEW pkg.Foo().\n",
    );
    workspace.write("a/pkg/Foo.cls", "CLASS pkg.Foo:\nEND CLASS.\n");

    let plan = workspace.plan();

    assert!(plan.key("a/x.p").is_some(), "{}", plan.unit("a/x.p"));
    assert!(plan.key("a/pkg/Foo.cls").is_some());
    assert!(!plan.stderr.contains("warning"), "{}", plan.stderr);
}

#[test]
fn a_k9_unit_stays_unkeyable_when_only_another_unit_changes() {
    let workspace = Keyed::new(
        "directories = [\"a\", \"b\"]\nroot_relative_include_paths = [\".\"]",
        "",
    );
    workspace.write(
        "a/x.p",
        "DEFINE VARIABLE o AS pkg.Foo NO-UNDO.\no = NEW pkg.Foo().\n",
    );
    workspace.write(
        "b/y.p",
        "DEFINE VARIABLE o AS pkg.Foo NO-UNDO.\no = NEW pkg.Foo().\n",
    );
    workspace.write("a/pkg/Foo.cls", "CLASS pkg.Foo:\nEND CLASS.\n");
    workspace.write("b/pkg/Foo.cls", "CLASS pkg.Foo:\nEND CLASS.\n");
    workspace.plan();

    workspace.write(
        "b/y.p",
        "DEFINE VARIABLE o AS pkg.Foo NO-UNDO.\no = NEW pkg.Foo().\nMESSAGE \"edit\".\n",
    );
    let plan = workspace.plan();

    assert_unkeyable(
        &plan,
        "b/y.p",
        &["per-unit-propath-classes: pkg.Foo (a/pkg/Foo.cls, b/pkg/Foo.cls)"],
    );
    assert!(plan.key("a/x.p").is_some());
}

fn acme_workspace(with_class: bool) -> Keyed {
    let workspace = Keyed::new(
        "include_paths = [\"src\", \"$LIB:acme\"]\ncase_insensitive_lookup = false",
        "[build.libraries]\nacme = \"libs/acme.pl\"\n[build.external_packages]\n\"Acme.Util.\" = [\"$LIB:acme\"]",
    );
    workspace.write("libs/acme.pl", "acme bytes");
    workspace.write(
        "src/q.p",
        "DEFINE VARIABLE o AS acme.util.x NO-UNDO.\no = NEW acme.util.x().\n",
    );
    if with_class {
        workspace.write("src/Acme/Util/X.cls", "CLASS Acme.Util.X:\nEND CLASS.\n");
    }
    workspace
}

// The conflict needs a file system that tells `acme.util.x` from `Acme/Util/X.cls`. A
// case-insensitive one (Windows, macOS by default) finds the workspace class for that name, so the
// library never supplies it and there is no conflict to find: the unit has a key that holds the
// class, and the build says nothing.
#[test]
fn an_external_name_that_a_workspace_class_also_has_is_a_class_conflict_k8() {
    let workspace = acme_workspace(true);

    let plan = workspace.plan();

    if common::ignores_case(workspace.root()) {
        assert!(plan.key("src/Acme/Util/X.cls").is_some());
        assert_the_workspace_class_supplies_the_name(&workspace, &plan);
        return;
    }
    assert_unkeyable(&plan, "src/q.p", &["class-conflict: Acme.Util.X"]);
    assert!(plan.key("src/Acme/Util/X.cls").is_some());
    assert!(
        plan.stderr.contains("class Acme.Util.X is accepted as external ($LIB:acme) but src/Acme/Util/X.cls also has that name; 1 units that use it are compiled without a key"),
        "{}",
        plan.stderr
    );
}

#[test]
fn without_the_workspace_class_the_external_name_is_keyable() {
    let workspace = acme_workspace(false);

    let plan = workspace.plan();

    assert!(plan.key("src/q.p").is_some(), "{}", plan.unit("src/q.p"));
    assert!(!plan.stderr.contains("warning"), "{}", plan.stderr);
}

// The conflict needs a file system that tells `acme.util.x` from `Acme/Util/X.cls`. A
// case-insensitive one (Windows, macOS by default) finds the workspace class for that name, so the
// library never supplies it and there is no conflict to find: the unit has a key that holds the
// class, and the build says nothing.
#[test]
fn a_class_conflict_stays_when_only_the_user_changes() {
    let workspace = acme_workspace(true);
    workspace.plan();
    workspace.write(
        "src/q.p",
        "DEFINE VARIABLE o AS acme.util.x NO-UNDO.\no = NEW acme.util.x().\nMESSAGE \"edit\".\n",
    );

    let plan = workspace.plan();

    if common::ignores_case(workspace.root()) {
        assert_eq!(plan.unkeyable("src/q.p"), Vec::<String>::new());
        assert!(plan.key("src/q.p").is_some(), "{}", plan.unit("src/q.p"));
        return;
    }
    assert_unkeyable(&plan, "src/q.p", &["class-conflict: Acme.Util.X"]);
}

#[test]
fn unkeyable_units_are_in_the_rebuild_set_at_every_plan() {
    let workspace = common::built::Built::new();
    workspace.write("src/ok.p", "MESSAGE \"ok\".\n");
    workspace.write("src/bad.p", "{missing.i}\n");
    workspace.build();

    for _ in 0..2 {
        let plan = workspace.plan();
        let action = |path: &str| common::built::unit(&plan, path)["action"].clone();
        assert_eq!(action("src/ok.p"), "up-to-date", "{plan}");
        assert_eq!(action("src/bad.p"), "rebuild", "{plan}");
        let reasons = common::built::unit(&plan, "src/bad.p")["reasons"]
            .as_array()
            .unwrap()
            .clone();
        assert!(
            reasons.iter().any(|reason| reason["kind"] == "unkeyable"),
            "{plan}"
        );
        assert_eq!(plan["summary"]["unkeyable"], 1);
        assert_eq!(plan["summary"]["rebuild"], 1);
    }
}

#[test]
fn the_text_plan_names_unkeyable_and_skipped_units() {
    let workspace = Keyed::simple();
    workspace.write("src/ok.p", "MESSAGE \"ok\".\n");
    workspace.write("src/bad.p", "{missing.i}\n");
    workspace.write("src/x.p", "MESSAGE \"p\".\n");
    workspace.write("src/x.w", "MESSAGE \"w\".\n");
    workspace.plan();

    let mut text = std::process::Command::new(env!("CARGO_BIN_EXE_oxabl"));
    text.current_dir(workspace.root())
        .args(["build", "--plan", "--probe"]);
    let output = run(text);

    let out = stdout(&output);
    assert_eq!(output.status.code(), Some(0), "{}", stderr(&output));
    assert!(
        out.contains("unresolved-include: missing.i in src/bad.p"),
        "{out}"
    );
    assert!(out.contains("output-collision: src/x.p"), "{out}");
    assert!(out.contains("(1 unkeyable)"), "{out}");
    assert!(out.contains("1 skipped"), "{out}");
}

#[test]
fn an_include_path_without_a_portable_form_is_a_configuration_error() {
    let outside = tempfile::TempDir::new().unwrap();
    let workspace = Keyed::new(
        &format!("include_paths = [\"src\", {:?}]", outside.path()),
        "",
    );
    workspace.write("src/a.p", "MESSAGE \"a\".\n");

    let output = run(workspace.command(&[]));

    assert_eq!(output.status.code(), Some(2), "{}", stderr(&output));
    assert!(
        stderr(&output).contains("portable form"),
        "{}",
        stderr(&output)
    );
}

#[test]
fn a_library_entry_without_a_configured_library_is_a_configuration_error() {
    let workspace = Keyed::new("include_paths = [\"src\", \"$LIB:nope\"]", "");
    workspace.write("src/a.p", "MESSAGE \"a\".\n");

    let output = run(workspace.command(&[]));

    assert_eq!(output.status.code(), Some(2), "{}", stderr(&output));
    assert!(stderr(&output).contains("$LIB:nope"), "{}", stderr(&output));
}

#[test]
fn a_probe_that_fails_fails_the_keyed_plan() {
    let workspace = Keyed::simple();
    workspace.write("src/a.p", "MESSAGE \"a\".\n");
    workspace.reconfigure("include_paths = [\"src\"]", "");
    workspace.preprocessor_line("opsys = \"WIN32\"");

    let output = run(workspace.command(&[]));

    assert_eq!(output.status.code(), Some(2), "{}", stderr(&output));
    assert!(stderr(&output).contains("opsys"), "{}", stderr(&output));
}

#[test]
fn the_workers_stop_when_the_plan_is_done() {
    let workspace = Keyed::simple();
    workspace.write("src/a.p", "MESSAGE \"a\".\n");
    let log = workspace.path("fake.log");

    let mut command = workspace.command(&[]);
    command.env("FAKE_AVM_LOG", &log);
    let output = run(command);

    assert_eq!(output.status.code(), Some(0), "{}", stderr(&output));
    let pids = common::started_pids(&log);
    assert_eq!(pids.len(), 1);
    for pid in pids {
        assert!(!common::process_exists(pid), "worker {pid} is alive");
    }
}

#[test]
fn a_keyed_plan_needs_a_worker_command() {
    let workspace = Keyed::simple();
    workspace.write("src/a.p", "MESSAGE \"a\".\n");
    workspace.edit_environment(|_| {});
    let config = std::fs::read_to_string(workspace.path("oxabl.toml")).unwrap();
    let without_command = config
        .lines()
        .take_while(|line| !line.starts_with("[build.workers]"))
        .collect::<Vec<_>>()
        .join("\n");
    workspace.write("oxabl.toml", &without_command);

    let output = run(workspace.command(&[]));

    assert_eq!(output.status.code(), Some(2), "{}", stderr(&output));
    assert!(
        stderr(&output).contains("needs a worker command"),
        "{}",
        stderr(&output)
    );
}

#[test]
fn the_keyed_document_adds_the_propaths_and_the_environment() {
    let workspace = Keyed::example();

    let plan = workspace.plan();

    let mut keys: Vec<&str> = plan
        .document
        .as_object()
        .unwrap()
        .keys()
        .map(String::as_str)
        .collect();
    keys.sort();
    assert_eq!(
        keys,
        [
            "environment",
            "format",
            "propaths",
            "removed",
            "store",
            "summary",
            "units",
            "unknown_files"
        ]
    );
    let environment = &plan.document["environment"];
    assert_eq!(environment["source"], "probe");
    assert_eq!(environment["identity"].as_str().unwrap().len(), 64);
    let at = environment["at"].as_str().unwrap();
    assert!(
        at.len() == 20 && at.ends_with('Z') && at.as_bytes()[10] == b'T',
        "{at}"
    );
    let unit = plan.unit("src/ar/post.p");
    assert_eq!(unit["key"].as_str().unwrap().len(), 64);
    assert_eq!(unit["compile_name"], "ar/post.p");
    assert_eq!(unit["unkeyable"], json!([]));
    assert_eq!(unit["propath"], 0);
}

#[test]
fn a_class_that_is_present_but_unusable_is_not_accepted_as_external_k3() {
    let workspace = Keyed::new(
        "include_paths = [\"src\", \"$LIB:acme\"]",
        "[build.libraries]\nacme = \"libs/acme.pl\"\n[build.external_packages]\n\"Acme.Util.\" = [\"$LIB:acme\"]",
    );
    workspace.write("libs/acme.pl", "acme bytes");
    workspace.write(
        "src/Acme/Util/Broken.cls",
        "CLASS Acme.Util.Broken:\n  DEFINE PUBLIC PROPERTY x AS .\nEND CLASS.\n",
    );
    workspace.write(
        "src/q.p",
        "DEFINE VARIABLE o AS Acme.Util.Broken NO-UNDO.\no = NEW Acme.Util.Broken().\n",
    );

    let plan = workspace.plan();

    assert_eq!(plan.key("src/q.p"), None, "{}", plan.unit("src/q.p"));
    assert_unkeyable(
        &plan,
        "src/q.p",
        &["unresolved-class: acme.util.broken in src/q.p"],
    );
}

#[test]
fn an_include_is_judged_in_its_includers_context_not_as_a_root_k1() {
    let workspace = Keyed::simple();
    workspace.write(
        "src/lib/tt.v",
        "DEFINE TEMP-TABLE {&table} NO-UNDO LIKE customer.\n",
    );
    workspace.write("src/a.p", "{lib/tt.v &table=\"ttX\"}\nMESSAGE \"a\".\n");

    let plan = workspace.plan();

    assert!(plan.key("src/a.p").is_some(), "{}", plan.unit("src/a.p"));
    assert_unkeyable(
        &plan,
        "src/lib/tt.v",
        &["degraded: src/lib/tt.v: parse-recovered"],
    );
}

#[test]
fn a_class_with_block_header_colons_is_keyable_k1() {
    let workspace = Keyed::simple();
    workspace.write(
        "src/a.p",
        "DEFINE VARIABLE o AS pkg.Foo NO-UNDO.\no = NEW pkg.Foo().\n",
    );
    workspace.write(
        "src/pkg/Foo.cls",
        "CLASS pkg.Foo:\n\
        \x20 METHOD PUBLIC STATIC VOID exercise():\n\
        \x20   DEFINE TEMP-TABLE tt NO-UNDO\n\
        \x20     FIELD item_code AS CHARACTER\n\
        \x20     FIELD sort_a AS CHARACTER\n\
        \x20     FIELD sort_b AS CHARACTER\n\
        \x20     INDEX by_code item_code\n\
        \x20     INDEX by_sort sort_a sort_b.\n\
        \x20   FOR EACH tt NO-LOCK BREAK BY item_code:\n\
        \x20   END.\n\
        \x20   FOR EACH tt NO-LOCK USE-INDEX by_code:\n\
        \x20   END.\n\
        \x20   FOR EACH tt NO-LOCK BY sort_a BY sort_b: /* comment */\n\
        \x20   END.\n\
        \x20   FOR EACH tt NO-LOCK ON ERROR UNDO loop_lbl, NEXT loop_lbl:\n\
        \x20   END.\n\
        \x20 END METHOD.\n\
        END CLASS.\n",
    );

    let plan = workspace.plan();

    assert!(
        plan.key("src/pkg/Foo.cls").is_some(),
        "{}",
        plan.unit("src/pkg/Foo.cls")
    );
    assert!(plan.key("src/a.p").is_some(), "{}", plan.unit("src/a.p"));
}

#[test]
fn a_class_with_a_real_unknown_static_call_stays_unkeyable_k1() {
    let workspace = Keyed::simple();
    workspace.write(
        "src/a.p",
        "DEFINE VARIABLE o AS pkg.Bar NO-UNDO.\no = NEW pkg.Bar().\n",
    );
    workspace.write(
        "src/pkg/Bar.cls",
        "CLASS pkg.Bar:\n\
        \x20 METHOD PUBLIC STATIC VOID exercise():\n\
        \x20   UNDERLINE UnknownType:StaticCall().\n\
        \x20 END METHOD.\n\
        END CLASS.\n",
    );

    let plan = workspace.plan();

    assert_unkeyable(
        &plan,
        "src/pkg/Bar.cls",
        &["degraded: src/pkg/Bar.cls: unmodelled-statement (src/pkg/Bar.cls:3:15)"],
    );
    assert_unkeyable(
        &plan,
        "src/a.p",
        &["degraded: src/pkg/Bar.cls: unmodelled-statement (src/pkg/Bar.cls:3:15)"],
    );
}

#[test]
fn a_class_that_is_degraded_on_its_own_makes_its_users_unkeyable_k1() {
    let workspace = Keyed::simple();
    workspace.write(
        "src/a.p",
        "DEFINE VARIABLE o AS pkg.Foo NO-UNDO.\no = NEW pkg.Foo().\n",
    );
    workspace.write(
        "src/pkg/Foo.cls",
        "CLASS pkg.Foo:\n  DEFINE VARIABLE x AS .\nEND CLASS.\n",
    );

    let plan = workspace.plan();

    assert_unkeyable(
        &plan,
        "src/a.p",
        &["degraded: src/pkg/Foo.cls: parse-recovered"],
    );
}

#[test]
fn an_include_that_is_degraded_in_its_includers_context_makes_it_unkeyable_k1() {
    let workspace = Keyed::simple();
    workspace.write("src/inc/b.i", "DEFINE VARIABLE {&name} AS .\n");
    workspace.write("src/a.p", "{inc/b.i &name=x}\n");
    workspace.write("src/ok.p", "MESSAGE \"ok\".\n");

    let plan = workspace.plan();

    assert_unkeyable(&plan, "src/a.p", &["degraded: src/a.p: parse-recovered"]);
    assert!(plan.key("src/ok.p").is_some());
}

// The operands that oxabl did not read are table names, which no part of the
// compile key reads. So the store holds no reason for them.
#[test]
fn a_file_cut_at_the_operand_cap_keeps_its_key() {
    let workspace = Keyed::new(
        "include_paths = [\"src\"]",
        "[workspace.schema]\nfiles = [\"ledger.df\", \"stock.df\"]",
    );
    workspace.set_preprocessor("databases = [\"ledger\", \"stock\"]");
    workspace.edit_environment(|environment| {
        let record = ["db", "_db-type=PROGRESS"];
        environment["databases"] = json!([
            { "ldb": "ledger", "schema": [record] },
            { "ldb": "stock", "schema": [record] },
        ]);
    });
    for (file, table) in [("ledger.df", "account"), ("stock.df", "item")] {
        workspace.write(
            file,
            &format!(
                "ADD TABLE \"{table}\"\n\nADD FIELD \"id\" OF \"{table}\" AS integer\n  ORDER 10\n"
            ),
        );
    }
    let columns = "ledger.account.id ".repeat(oxabl_schema::OPERANDS_MAX);
    workspace.write(
        "src/a.p",
        &format!("DISPLAY 1 WITH FRAME f {columns}stock.item.id.\n"),
    );
    let plan = || {
        let mut command = workspace.command(&[]);
        command.env("OXABL_TEST_MULTI_DATABASE", "1");
        let output = run(command);
        assert_eq!(output.status.code(), Some(0), "{}", stderr(&output));
        common::keyed::Plan {
            document: serde_json::from_str(&stdout(&output)).unwrap(),
            stderr: stderr(&output),
        }
    };

    let first = plan().key_of("src/a.p");
    // The second plan reads the row that the first one stored.
    assert_eq!(plan().key_of("src/a.p"), first);
}
