//! A class listed in `[build].entry_classes` compiles by its file name from its
//! own directory. The list is the person's word that no code names the class:
//! the build fails on an entry that cannot compile this way, and on a
//! reference that contradicts the word. An unlisted class stays skipped. The
//! worker is the fake AVM, which refuses a class whose written name is not its
//! compile name (error 12629).

use crate::common;

use common::built::{Built, Run, unit};
use serde_json::Value;

const HANDLER: &str = "CLASS Handler:\nEND CLASS.\n";
const HANDLER_PATH: &str = "src/api/Handler.cls";
/// The first bytes of an XCODE-encrypted source: a control byte first.
const ENCRYPTED: &str = "\u{11}Y/%\u{7}\t1I;% ((( %%% .\n";
/// Text that the analysis cannot parse, with no control byte.
const UNREADABLE: &str = "§ ¤ 0x9f ((( %%% .\n";

/// Sets `[build].entry_classes` to `entries`, and further `[build]` lines.
fn list(workspace: &Built, entries: &[&str], more: &str) {
    let quoted: Vec<String> = entries.iter().map(|entry| format!("{entry:?}")).collect();
    workspace.build_keys(&format!("entry_classes = [{}]\n{more}", quoted.join(", ")));
}

/// `src/api/Handler.cls` under `include_paths = ["src"]`, listed: the PROPATH
/// holds it below `src`, so its package root `src/api` is not on it.
fn handler() -> Built {
    let workspace = Built::new();
    workspace.write(HANDLER_PATH, HANDLER);
    list(&workspace, &[HANDLER_PATH], "");
    workspace
}

fn skipped_with(plan: &Value, path: &str) -> String {
    let unit = unit(plan, path);
    assert_eq!(unit["action"], "skip", "{plan}");
    unit["unkeyable"][0].as_str().unwrap().to_string()
}

fn compiles_from_its_own_directory(plan: &Value, path: &str) {
    let unit = unit(plan, path);
    assert_eq!(unit["compile_mode"], "own-directory", "{plan}");
    assert_ne!(unit["action"], "skip", "{plan}");
}

fn reasons(plan: &Value, path: &str) -> Vec<String> {
    unit(plan, path)["unkeyable"]
        .as_array()
        .unwrap()
        .iter()
        .map(|reason| reason.as_str().unwrap().to_string())
        .collect()
}

/// A usage error that names `entry` and holds `reason`.
fn refused(run: &Run, entry: &str, reason: &str) {
    assert_eq!(
        run.code, 2,
        "stdout:\n{}\nstderr:\n{}",
        run.stdout, run.stderr
    );
    let start = format!("[build].entry_classes: `{entry}` ");
    assert!(run.stderr.contains(&start), "{}", run.stderr);
    assert!(run.stderr.contains(reason), "{}", run.stderr);
}

/// The plan with no probe, the plan with a probe and the build all refuse
/// `entry` for `reason`, and the build compiles nothing.
fn refused_everywhere(workspace: &Built, entry: &str, reason: &str) {
    for args in [&["--plan"][..], &["--plan", "--probe"], &[]] {
        refused(&workspace.build_with(args), entry, reason);
    }
    assert!(workspace.compiled().is_empty());
}

/// The plan with a probe and the build refuse `entry` for `reason`, and the
/// build compiles nothing.
fn contradicted(workspace: &Built, entry: &str, reason: &str) {
    for args in [&["--plan", "--probe"][..], &[]] {
        refused(&workspace.build_with(args), entry, reason);
    }
    assert!(workspace.compiled().is_empty());
}

#[test]
fn a_listed_class_with_no_package_compiles_by_its_file_name_from_its_own_directory() {
    let workspace = handler();
    let propaths = workspace.path("propaths.log");
    workspace.worker_env("FAKE_AVM_PROPATH_LOG", &propaths.to_string_lossy());

    let run = workspace.build_with(&["--json"]);

    run.succeeded();
    let report: Value = serde_json::from_str(&run.stdout).unwrap();
    assert_eq!(unit(&report, HANDLER_PATH)["status"], "ok");
    assert_eq!(workspace.compiled(), ["Handler.cls"]);
    assert!(workspace.exists("build/r/src/api/Handler.r"));
    let line = std::fs::read_to_string(&propaths).unwrap();
    let entries: Vec<&str> = line.split_whitespace().collect();
    assert_eq!(entries[1], "Handler.cls", "{line}");
    let at = entries.iter().position(|e| *e == "src/api").unwrap();
    assert_eq!(
        entries[at + 1..],
        ["src"],
        "the own directory comes before the include paths: {line}"
    );
    let plan = workspace.plan();
    let handler = unit(&plan, HANDLER_PATH);
    assert_eq!(handler["compile_name"], "Handler.cls", "{plan}");
    assert_eq!(handler["compile_mode"], "own-directory", "{plan}");
    assert_eq!(handler["action"], "up-to-date", "{plan}");
    assert!(handler["key"].is_string(), "{plan}");
    workspace.clear_log();
    workspace.build().succeeded();
    assert!(
        workspace.compiled().is_empty(),
        "{:?}",
        workspace.compiled()
    );
}

#[test]
fn the_text_plan_says_that_the_unit_compiles_from_its_own_directory() {
    let workspace = handler();

    let text = workspace.build_with(&["--plan", "--probe"]);

    text.succeeded();
    assert!(
        text.stdout
            .lines()
            .any(|line| line.contains("src/api/Handler.cls (own directory)")),
        "{}",
        text.stdout
    );
}

#[test]
fn a_plan_with_no_probe_shows_the_listed_class_as_compiling_from_its_own_directory() {
    let workspace = handler();

    let plan = workspace.plan_unkeyed();

    compiles_from_its_own_directory(&plan, HANDLER_PATH);
    assert!(unit(&plan, HANDLER_PATH)["key"].is_null(), "{plan}");
    assert!(
        !plan.to_string().contains("not checked without --probe"),
        "{plan}"
    );
    let text = workspace.build_with(&["--plan", "--all"]);
    text.succeeded();
    assert!(
        text.stdout.contains("src/api/Handler.cls (own directory)"),
        "{}",
        text.stdout
    );
}

#[test]
fn a_procedure_and_a_packaged_class_have_the_mode_propath() {
    let workspace = handler();
    workspace.write("src/a.p", "MESSAGE \"a\".\n");
    workspace.write("src/pkg/Foo.cls", "CLASS pkg.Foo:\nEND CLASS.\n");

    let plan = workspace.plan();

    assert_eq!(unit(&plan, "src/a.p")["compile_mode"], "propath", "{plan}");
    assert_eq!(
        unit(&plan, "src/pkg/Foo.cls")["compile_mode"],
        "propath",
        "{plan}"
    );
}

#[test]
fn with_the_rcode_beside_the_source_the_class_compiles_there_and_the_stale_rcode_goes() {
    let workspace = handler();
    workspace.beside_source();
    workspace.write("src/api/Handler.r", "stale");

    workspace.build().succeeded();

    assert_eq!(workspace.compiled(), ["Handler.cls"]);
    assert_ne!(workspace.read("src/api/Handler.r"), "stale");
    let plan = workspace.plan();
    compiles_from_its_own_directory(&plan, HANDLER_PATH);
    workspace.remove(HANDLER_PATH);
    list(&workspace, &[], "");
    workspace.build().succeeded();
    assert!(
        !workspace.exists("src/api/Handler.r"),
        "the r-code of a class that is gone is removed"
    );
}

#[test]
fn two_listed_classes_of_one_name_in_two_directories_each_get_their_own_output() {
    let workspace = handler();
    workspace.write("src/web/Handler.cls", HANDLER);
    list(&workspace, &[HANDLER_PATH, "src/web/Handler.cls"], "");

    workspace.build().succeeded();

    assert_eq!(workspace.compiled().len(), 2);
    assert!(workspace.exists("build/r/src/api/Handler.r"));
    assert!(workspace.exists("build/r/src/web/Handler.r"));
    let plan = workspace.plan();
    for path in [HANDLER_PATH, "src/web/Handler.cls"] {
        compiles_from_its_own_directory(&plan, path);
        assert_eq!(unit(&plan, path)["action"], "up-to-date", "{plan}");
    }
}

#[test]
fn a_class_that_is_not_listed_compiled_by_its_path_fails_with_error_12629() {
    let workspace = Built::new();
    workspace.write(HANDLER_PATH, HANDLER);

    let run = workspace.build_with(&["--check-syntax", "--json", HANDLER_PATH]);

    assert_eq!(run.code, 1, "{}{}", run.stdout, run.stderr);
    let view: Value = serde_json::from_str(&run.stdout).unwrap();
    assert_eq!(view["messages"][0]["number"], 12629, "{view}");
}

#[test]
fn a_class_that_is_not_listed_stays_skipped_as_without_the_list_and_moves_no_other_key() {
    let with = Built::new();
    with.write(HANDLER_PATH, HANDLER);
    with.write("src/a.p", "MESSAGE \"a\".\n");
    with.write("src/pkg/Foo.cls", "CLASS pkg.Foo:\nEND CLASS.\n");
    // Another class is listed, so the list is not empty.
    with.write("src/web/Other.cls", "CLASS Other:\nEND CLASS.\n");
    list(&with, &["src/web/Other.cls"], "");
    let without = Built::new();
    without.write("src/a.p", "MESSAGE \"a\".\n");
    without.write("src/pkg/Foo.cls", "CLASS pkg.Foo:\nEND CLASS.\n");

    let (after, before) = (with.plan(), without.plan());

    assert_eq!(
        skipped_with(&after, HANDLER_PATH),
        "package-root-not-on-propath: src/api"
    );
    assert_eq!(unit(&after, HANDLER_PATH)["compile_mode"], Value::Null);
    for path in ["src/a.p", "src/pkg/Foo.cls"] {
        let (a, b) = (unit(&before, path), unit(&after, path));
        assert!(a["key"].is_string(), "{path}: {before}");
        assert_eq!(a["key"], b["key"], "{path}");
        assert_eq!(a["propath"], b["propath"], "{path}");
    }
    assert_eq!(
        after["propaths"].as_array().unwrap().len(),
        before["propaths"].as_array().unwrap().len() + 1,
        "only the listed class has a PROPATH of its own: {after}"
    );
    let run = with.build();
    run.succeeded();
    assert_eq!(with.compiled().len(), 3, "{:?}", with.compiled());
}

#[test]
fn an_empty_list_changes_nothing_for_a_workspace_with_such_a_class() {
    let workspace = Built::new();
    workspace.write(HANDLER_PATH, HANDLER);
    let before = workspace.plan();
    list(&workspace, &[], "");

    let after = workspace.plan();

    assert_eq!(before["units"], after["units"]);
    assert_eq!(before["propaths"], after["propaths"]);
    assert_eq!(
        skipped_with(&after, HANDLER_PATH),
        "package-root-not-on-propath: src/api"
    );
}

#[test]
fn an_entry_that_is_no_file_is_refused() {
    let workspace = Built::new();
    workspace.write(HANDLER_PATH, HANDLER);
    list(&workspace, &["src/api/Missing.cls"], "");

    refused_everywhere(
        &workspace,
        "src/api/Missing.cls",
        "is no unit of the build: there is no such file below the workspace root",
    );
}

#[test]
fn an_entry_that_build_exclude_excludes_is_refused() {
    let workspace = handler();
    list(&workspace, &[HANDLER_PATH], "exclude = [\"src/api/*\"]");

    refused_everywhere(
        &workspace,
        HANDLER_PATH,
        "is excluded by [build].exclude or [workspace.sources].exclude",
    );
}

#[test]
fn an_entry_that_the_source_exclude_excludes_is_refused() {
    let workspace = Built::with("include_paths = [\"src\"]\nexclude = [\"src/api/*\"]", "");
    workspace.write(HANDLER_PATH, HANDLER);
    list(&workspace, &[HANDLER_PATH], "");

    refused_everywhere(
        &workspace,
        HANDLER_PATH,
        "is excluded by [build].exclude or [workspace.sources].exclude",
    );
}

#[test]
fn an_entry_outside_the_source_directories_is_refused() {
    let workspace = Built::new();
    workspace.write("src/a.p", "MESSAGE \"a\".\n");
    workspace.write("other/Handler.cls", HANDLER);
    list(&workspace, &["other/Handler.cls"], "");

    refused_everywhere(
        &workspace,
        "other/Handler.cls",
        "is no unit of the build: it is not below a directory of [workspace.sources].directories",
    );
}

#[test]
fn an_entry_that_is_not_a_class_file_is_refused() {
    let workspace = handler();
    workspace.write("src/api/run.p", "MESSAGE \"r\".\n");
    list(&workspace, &["src/api/run.p"], "");

    refused_everywhere(
        &workspace,
        "src/api/run.p",
        "is not a class file: the path must end in `.cls`",
    );
}

#[test]
fn an_entry_that_writes_a_package_is_refused() {
    let workspace = Built::with("directories = [\"a\"]\ninclude_paths = [\"lib\"]", "");
    workspace.write("a/pkg/Foo.cls", "CLASS pkg.Foo:\nEND CLASS.\n");
    workspace.write("lib/other.p", "MESSAGE \"o\".\n");
    list(&workspace, &["a/pkg/Foo.cls"], "");

    refused_everywhere(
        &workspace,
        "a/pkg/Foo.cls",
        "writes CLASS pkg.Foo, which has a package",
    );
}

#[test]
fn an_entry_with_a_conditional_class_name_is_refused() {
    let workspace = Built::new();
    workspace.write(
        HANDLER_PATH,
        "&IF DEFINED(x) &THEN\nCLASS Handler:\n&ELSE\nCLASS Other:\n&ENDIF\nEND CLASS.\n",
    );
    list(&workspace, &[HANDLER_PATH], "");

    refused_everywhere(
        &workspace,
        HANDLER_PATH,
        "writes a CLASS name that is computed or conditional",
    );
}

#[test]
fn an_entry_whose_class_name_comes_from_an_include_is_refused() {
    let workspace = Built::new();
    workspace.write("src/name.i", "CLASS Handler:\n");
    workspace.write(HANDLER_PATH, "{name.i}\nEND CLASS.\n");
    list(&workspace, &[HANDLER_PATH], "");

    refused_everywhere(
        &workspace,
        HANDLER_PATH,
        "writes a CLASS name that is computed or conditional",
    );
}

#[test]
fn an_entry_whose_class_name_is_not_its_file_name_is_refused() {
    let workspace = Built::new();
    workspace.write("src/api/Foo.cls", HANDLER);
    list(&workspace, &["src/api/Foo.cls"], "");

    refused_everywhere(
        &workspace,
        "src/api/Foo.cls",
        "writes CLASS Handler, which is not its file name Foo",
    );
}

#[test]
fn an_entry_whose_class_name_differs_from_its_file_name_in_case_is_refused() {
    let workspace = Built::new();
    workspace.write(HANDLER_PATH, "CLASS handler:\nEND CLASS.\n");
    list(&workspace, &[HANDLER_PATH], "");

    refused_everywhere(
        &workspace,
        HANDLER_PATH,
        "writes CLASS handler, which is not its file name Handler",
    );
}

#[test]
fn an_entry_that_compiles_by_its_path_already_is_refused() {
    let workspace = Built::new();
    workspace.write("src/Plain.cls", "CLASS Plain:\nEND CLASS.\n");
    list(&workspace, &["src/Plain.cls"], "");

    refused_everywhere(
        &workspace,
        "src/Plain.cls",
        "compiles by its path below a PROPATH entry, so it needs no entry",
    );
}

#[test]
fn an_entry_that_is_skipped_for_another_reason_is_refused() {
    let workspace = Built::new();
    workspace.write("src/pkg/Foo.cls", "CLASS other.Foo:\nEND CLASS.\n");
    list(&workspace, &["src/pkg/Foo.cls"], "");

    refused_everywhere(
        &workspace,
        "src/pkg/Foo.cls",
        "is skipped with `package-mismatch",
    );
}

#[test]
fn an_entry_that_is_listed_twice_is_refused() {
    let workspace = handler();
    list(&workspace, &[HANDLER_PATH, HANDLER_PATH], "");

    refused_everywhere(&workspace, HANDLER_PATH, "is listed twice");
}

#[test]
fn an_entry_that_is_not_a_plain_relative_path_is_refused() {
    let workspace = handler();
    let root = workspace.root().display().to_string();
    let absolute = format!("{root}/src/api/Handler.cls");
    for (entry, reason) in [
        (absolute.as_str(), "relative and written with `/`"),
        ("../src/api/Handler.cls", "no `.`, `..` or empty part"),
        ("./src/api/Handler.cls", "no `.`, `..` or empty part"),
        ("src//api/Handler.cls", "no `.`, `..` or empty part"),
        ("src\\api\\Handler.cls", "relative and written with `/`"),
        ("src/api/*.cls", "must be a path and not a glob"),
        ("src/**/Handler.cls", "must be a path and not a glob"),
        ("src/api/?andler.cls", "must be a path and not a glob"),
        ("src/api/[H]andler.cls", "must be a path and not a glob"),
        ("src/api/{Handler}.cls", "must be a path and not a glob"),
        ("$DLC/Handler.cls", "relative and written with `/`"),
        ("C:/src/api/Handler.cls", "relative and written with `/`"),
        ("", "must be the exact path"),
    ] {
        list(&workspace, &[entry], "");
        refused_everywhere(&workspace, entry, reason);
    }
}

#[test]
fn a_unit_that_names_a_listed_class_makes_the_plan_and_the_build_fail() {
    // `src/api` is on the PROPATH after `src`, so a bare name finds the class
    // through the entry `src/api`: the analysis has a class edge to it.
    let workspace = Built::with("include_paths = [\"src\", \"src/api\"]", "");
    workspace.write(HANDLER_PATH, HANDLER);
    workspace.write("src/x.p", "DEFINE VARIABLE h AS Handler NO-UNDO.\n");
    list(&workspace, &[HANDLER_PATH], "");

    contradicted(
        &workspace,
        HANDLER_PATH,
        "is referenced by src/x.p as handler, so a compile could bind it by that name; remove the reference or remove the entry",
    );
}

#[test]
fn an_unresolved_bare_class_name_that_is_the_listed_class_makes_the_plan_and_the_build_fail() {
    let workspace = handler();
    workspace.write("src/y.p", "DEFINE VARIABLE h AS Handler NO-UNDO.\n");

    contradicted(
        &workspace,
        HANDLER_PATH,
        "is the class that the unresolved name handler in src/y.p gives",
    );
}

#[test]
fn a_name_in_another_case_contradicts_the_entry_too() {
    let workspace = handler();
    workspace.write("src/y.p", "DEFINE VARIABLE h AS HANDLER NO-UNDO.\n");

    contradicted(
        &workspace,
        HANDLER_PATH,
        "the unresolved name handler in src/y.p",
    );
}

#[test]
fn a_class_name_with_the_package_of_its_path_contradicts_the_entry_too() {
    let workspace = handler();
    workspace.write(
        "src/y.p",
        "DEFINE VARIABLE h AS api.Handler NO-UNDO.\nh = NEW api.Handler().\n",
    );

    contradicted(
        &workspace,
        HANDLER_PATH,
        "is referenced by src/y.p as api.handler, so a compile could bind it",
    );
}

#[test]
fn a_class_next_to_the_listed_class_that_writes_its_name_makes_the_build_fail() {
    let workspace = handler();
    workspace.write(
        "src/api/Other.cls",
        "CLASS Other:\n    DEFINE VARIABLE h AS Handler NO-UNDO.\nEND CLASS.\n",
    );

    contradicted(
        &workspace,
        HANDLER_PATH,
        "the unresolved name handler in src/api/Other.cls",
    );
}

#[test]
fn the_smallest_file_that_contradicts_an_entry_is_the_one_named() {
    let workspace = handler();
    for file in ["src/z.p", "src/m.p", "src/b.p", "src/q.p"] {
        workspace.write(file, "DEFINE VARIABLE h AS Handler NO-UNDO.\n");
    }

    contradicted(&workspace, HANDLER_PATH, "name handler in src/b.p gives");
}

#[test]
fn another_unit_whose_r_code_lands_where_the_class_name_would_bind_makes_the_build_fail() {
    let workspace = Built::with(
        "directories = [\"src\", \"lib\"]\ninclude_paths = [\"lib\"]",
        "",
    );
    workspace.write(HANDLER_PATH, HANDLER);
    workspace.write("lib/Handler.cls", HANDLER);
    list(&workspace, &[HANDLER_PATH], "");

    contradicted(
        &workspace,
        HANDLER_PATH,
        "has the name of $OUT/Handler.r, which the compile of lib/Handler.cls writes",
    );
}

#[test]
fn the_name_that_the_output_gives_to_the_class_contradicts_the_entry() {
    // `$OUT` is the first PROPATH entry, and the class puts its r-code at
    // `$OUT/src/api/Handler.r`.
    let workspace = handler();
    workspace.write("src/y.p", "DEFINE VARIABLE h AS src.api.Handler NO-UNDO.\n");

    contradicted(
        &workspace,
        HANDLER_PATH,
        "the unresolved name src.api.handler in src/y.p",
    );
}

#[test]
fn that_name_is_no_contradiction_with_the_rcode_beside_the_source() {
    let workspace = handler();
    workspace.beside_source();
    workspace.write("src/y.p", "DEFINE VARIABLE h AS src.api.Handler NO-UNDO.\n");

    let plan = workspace.plan();

    compiles_from_its_own_directory(&plan, HANDLER_PATH);
}

#[test]
fn the_own_directory_of_another_entry_gives_a_name_to_the_class_too() {
    let workspace = Built::new();
    workspace.write("src/api/sub/Handler.cls", HANDLER);
    workspace.write(
        "src/api/Other.cls",
        "CLASS Other:\n    DEFINE VARIABLE x AS sub.Handler NO-UNDO.\nEND CLASS.\n",
    );
    list(
        &workspace,
        &["src/api/sub/Handler.cls", "src/api/Other.cls"],
        "",
    );

    contradicted(
        &workspace,
        "src/api/sub/Handler.cls",
        "the unresolved name sub.handler in src/api/Other.cls",
    );
}

#[test]
fn a_unit_at_the_root_with_the_name_contradicts_the_entry_only_in_output_mode() {
    let sources = "directories = [\".\"]\ninclude_paths = [\"src\", \".\"]";
    let output = Built::with(sources, "");
    output.write(HANDLER_PATH, HANDLER);
    output.write("Handler.cls", HANDLER);
    list(&output, &[HANDLER_PATH], "");
    let beside = Built::with(sources, "");
    beside.beside_source();
    beside.write(HANDLER_PATH, HANDLER);
    beside.write("Handler.cls", HANDLER);
    list(&beside, &[HANDLER_PATH], "");

    contradicted(
        &output,
        HANDLER_PATH,
        "has the name of $OUT/Handler.r, which the compile of Handler.cls writes",
    );
    let plan = beside.plan();
    compiles_from_its_own_directory(&plan, HANDLER_PATH);
}

#[test]
fn the_shadow_rule_does_not_apply_when_the_rcode_goes_beside_the_source() {
    let workspace = Built::with(
        "directories = [\"src\", \"lib\"]\ninclude_paths = [\"lib\"]",
        "",
    );
    workspace.beside_source();
    workspace.write(HANDLER_PATH, HANDLER);
    workspace.write("lib/Handler.cls", HANDLER);
    list(&workspace, &[HANDLER_PATH], "");

    let plan = workspace.plan();

    compiles_from_its_own_directory(&plan, HANDLER_PATH);
}

#[test]
fn a_reference_that_appears_after_a_build_stops_the_next_build_and_keeps_the_rcode() {
    let workspace = handler();
    workspace.build().succeeded();
    assert!(workspace.exists("build/r/src/api/Handler.r"));
    workspace.clear_log();

    workspace.write("src/y.p", "DEFINE VARIABLE h AS Handler NO-UNDO.\n");
    let run = workspace.build();

    refused(&run, HANDLER_PATH, "the unresolved name handler in src/y.p");
    assert!(workspace.compiled().is_empty());
    assert!(
        workspace.exists("build/r/src/api/Handler.r"),
        "an error is not a skip: the r-code of the class stays"
    );
}

#[test]
fn a_plan_with_no_probe_does_not_look_at_references() {
    let workspace = handler();
    workspace.write("src/y.p", "DEFINE VARIABLE h AS Handler NO-UNDO.\n");

    let plan = workspace.plan_unkeyed();

    compiles_from_its_own_directory(&plan, HANDLER_PATH);
}

#[test]
fn a_class_does_not_contradict_itself_by_writing_its_own_name() {
    let workspace = Built::new();
    workspace.write(
        HANDLER_PATH,
        "CLASS Handler:
    DEFINE PUBLIC STATIC VARIABLE n AS INTEGER NO-UNDO.
    METHOD PUBLIC STATIC Handler Make():
        RETURN NEW Handler().
    END METHOD.
    METHOD PUBLIC VOID Run():
        DEFINE VARIABLE h AS Handler NO-UNDO.
        DEFINE VARIABLE i AS api.Handler NO-UNDO.
        h = CAST(THIS-OBJECT, Handler).
        Handler:n = 1.
    END METHOD.
END CLASS.
",
    );
    list(&workspace, &[HANDLER_PATH], "");

    let plan = workspace.plan();

    compiles_from_its_own_directory(&plan, HANDLER_PATH);
}

#[test]
fn a_file_that_the_analysis_could_not_read_no_longer_blocks_a_listed_class() {
    let workspace = handler();
    workspace.write(
        "src/d.p",
        &format!("{UNREADABLE}/* the handler is Handler */\n"),
    );

    let plan = workspace.plan();

    compiles_from_its_own_directory(&plan, HANDLER_PATH);
}

#[test]
fn an_encrypted_unit_no_longer_blocks_a_listed_class() {
    let workspace = handler();
    workspace.write("src/enc.p", ENCRYPTED);

    let plan = workspace.plan();

    compiles_from_its_own_directory(&plan, HANDLER_PATH);
    workspace.build().succeeded();
    assert!(
        workspace.compiled().contains(&"Handler.cls".to_string()),
        "{:?}",
        workspace.compiled()
    );
}

#[test]
fn print_config_shows_the_list_and_its_source() {
    let workspace = handler();

    let run = workspace.build_with(&["--print-config"]);

    run.succeeded();
    let line = run
        .stdout
        .lines()
        .find(|line| line.starts_with("build.entry_classes = "))
        .unwrap_or_else(|| panic!("{}", run.stdout));
    assert!(line.contains("[\"src/api/Handler.cls\"]"), "{line}");
    assert!(line.ends_with("# oxabl.toml"), "{line}");
    let plain = Built::new().build_with(&["--print-config"]);
    plain.succeeded();
    let line = plain
        .stdout
        .lines()
        .find(|line| line.starts_with("build.entry_classes = "))
        .unwrap_or_else(|| panic!("{}", plain.stdout));
    assert!(line.contains("[]") && line.ends_with("# default"), "{line}");
}

#[test]
fn an_overlay_can_set_the_list() {
    let workspace = Built::new();
    workspace.write(HANDLER_PATH, HANDLER);
    workspace.write(
        "overlay.toml",
        "[build]\nentry_classes = [\"src/api/Handler.cls\"]\n",
    );
    let overlay = workspace.path("overlay.toml");
    let overlay = overlay.to_str().unwrap();

    let config = workspace.build_with(&["--config-overlay", overlay, "--print-config"]);
    let plan = workspace.build_with(&[
        "--config-overlay",
        overlay,
        "--plan",
        "--probe",
        "--json",
        "--all",
    ]);

    config.succeeded();
    assert!(
        config
            .stdout
            .lines()
            .any(|line| line.starts_with("build.entry_classes = ") && line.ends_with("# overlay")),
        "{}",
        config.stdout
    );
    plan.succeeded();
    let plan: Value = serde_json::from_str(&plan.stdout).unwrap();
    compiles_from_its_own_directory(&plan, HANDLER_PATH);
}

#[test]
fn an_overlay_that_lists_a_bad_entry_is_a_usage_error() {
    let workspace = handler();
    workspace.write(
        "overlay.toml",
        "[build]\nentry_classes = [\"src/api/Nope.cls\"]\n",
    );
    let overlay = workspace.path("overlay.toml");

    let run = workspace.build_with(&["--config-overlay", overlay.to_str().unwrap(), "--plan"]);

    refused(&run, "src/api/Nope.cls", "there is no such file");
}

#[test]
fn the_list_is_not_in_the_compile_key_but_the_mode_is() {
    let listed = handler();
    let key_of = |workspace: &Built| {
        let plan = workspace.plan();
        unit(&plan, "src/a.p")["key"].clone()
    };
    listed.write("src/a.p", "MESSAGE \"a\".\n");
    let other = Built::new();
    other.write("src/a.p", "MESSAGE \"a\".\n");
    other.write("src/web/Other.cls", "CLASS Other:\nEND CLASS.\n");
    list(&other, &["src/web/Other.cls"], "");

    assert!(key_of(&listed).is_string());
    assert_eq!(key_of(&listed), key_of(&other));
}

#[test]
fn an_include_that_its_own_directory_finds_before_the_include_paths_leaves_it_with_no_key() {
    let workspace = Built::new();
    list(&workspace, &[HANDLER_PATH], "");
    workspace.write("src/x.i", "DEFINE VARIABLE a AS INTEGER NO-UNDO.\n");
    workspace.write("src/api/x.i", "DEFINE VARIABLE b AS INTEGER NO-UNDO.\n");
    workspace.write("src/api/Handler.cls", "CLASS Handler:\n{x.i}\nEND CLASS.\n");

    let plan = workspace.plan();

    compiles_from_its_own_directory(&plan, "src/api/Handler.cls");
    let handler = unit(&plan, "src/api/Handler.cls");
    assert!(handler["key"].is_null(), "{plan}");
    assert_eq!(
        reasons(&plan, "src/api/Handler.cls"),
        ["class-propath: x.i in src/api/Handler.cls finds src/api/x.i, analysed src/x.i"]
    );
    workspace.build().succeeded();
    assert_eq!(workspace.compiled(), ["Handler.cls"], "it still compiles");
}

#[test]
fn an_include_that_only_the_include_paths_hold_gives_it_a_key() {
    let workspace = Built::new();
    list(&workspace, &[HANDLER_PATH], "");
    workspace.write("src/x.i", "DEFINE VARIABLE a AS INTEGER NO-UNDO.\n");
    workspace.write("src/api/Handler.cls", "CLASS Handler:\n{x.i}\nEND CLASS.\n");

    let plan = workspace.plan();

    compiles_from_its_own_directory(&plan, "src/api/Handler.cls");
    assert!(
        unit(&plan, "src/api/Handler.cls")["key"].is_string(),
        "{plan}"
    );
}

#[test]
fn a_class_that_its_own_directory_hides_from_a_name_of_the_class_has_no_key() {
    let workspace = Built::new();
    // A class that the build does not compile is read from its source, so
    // the first directory of the PROPATH that holds it decides.
    list(&workspace, &[HANDLER_PATH], "exclude = [\"src/util/*\"]");
    workspace.write("src/util/Tool.cls", "CLASS util.Tool:\nEND CLASS.\n");
    workspace.write(
        "src/api/Handler.cls",
        "CLASS Handler:\n    DEFINE VARIABLE t AS util.Tool NO-UNDO.\nEND CLASS.\n",
    );
    workspace.write("src/api/util/Tool.cls", "CLASS util.Tool:\nEND CLASS.\n");

    let plan = workspace.plan();

    compiles_from_its_own_directory(&plan, "src/api/Handler.cls");
    assert!(
        unit(&plan, "src/api/Handler.cls")["key"].is_null(),
        "its own directory finds another util/Tool.cls first: {plan}"
    );
}

#[test]
fn a_class_that_compiles_from_its_own_directory_changes_no_key_of_the_other_units() {
    let alone = Built::new();
    alone.write("src/pkg/Foo.cls", "CLASS pkg.Foo:\nEND CLASS.\n");
    alone.write(
        "src/u.p",
        "DEFINE VARIABLE o AS pkg.Foo NO-UNDO.\no = NEW pkg.Foo().\n",
    );
    alone.write("src/a.p", "MESSAGE \"a\".\n");
    let with = Built::new();
    list(&with, &[HANDLER_PATH, "src/web/Handler.cls"], "");
    with.write("src/pkg/Foo.cls", "CLASS pkg.Foo:\nEND CLASS.\n");
    with.write(
        "src/u.p",
        "DEFINE VARIABLE o AS pkg.Foo NO-UNDO.\no = NEW pkg.Foo().\n",
    );
    with.write("src/a.p", "MESSAGE \"a\".\n");
    with.write("src/api/Handler.cls", HANDLER);
    with.write("src/web/Handler.cls", HANDLER);

    let before = alone.plan();
    let after = with.plan();

    compiles_from_its_own_directory(&after, "src/api/Handler.cls");
    for path in ["src/pkg/Foo.cls", "src/u.p", "src/a.p"] {
        let (a, b) = (unit(&before, path), unit(&after, path));
        assert!(a["key"].is_string(), "{path}: {before}");
        assert_eq!(a["key"], b["key"], "{path}");
        assert_eq!(a["propath"], b["propath"], "{path}");
        assert_eq!(a["class_resolution"], b["class_resolution"], "{path}");
    }
    assert!(
        unit(&after, "src/u.p")["class_resolution"].is_null(),
        "the own directories of the classes are not PROPATH ids that a name must resolve under: {after}"
    );
    assert!(
        after["class_resolution"].is_null() && before["class_resolution"].is_null(),
        "{after}"
    );
    let ids = after["propaths"].as_array().unwrap().len();
    assert_eq!(ids, before["propaths"].as_array().unwrap().len() + 2);
}

#[test]
fn the_own_directory_of_a_class_is_not_a_propath_that_other_units_must_resolve_under() {
    // `src/api/pkg/Foo.cls` and `src/api/foo.i` are what a PROPATH that starts
    // with `src/api` finds for `pkg.Foo` and `{foo.i}`. The units that use
    // `pkg.Foo` must not see that PROPATH. The class is left out of the build,
    // so that its users read it from source.
    let sources = "include_paths = [\"src\"]\nroot_relative_include_paths = [\"inc\"]";
    let files = [
        ("src/pkg/Foo.cls", "CLASS pkg.Foo:\n{foo.i}\nEND CLASS.\n"),
        ("src/foo.i", "DEFINE VARIABLE f AS INTEGER NO-UNDO.\n"),
        ("src/api/pkg/Foo.cls", "CLASS pkg.Foo:\nEND CLASS.\n"),
        ("src/api/foo.i", "DEFINE VARIABLE g AS INTEGER NO-UNDO.\n"),
        (
            "src/a/u.p",
            "DEFINE VARIABLE o AS pkg.Foo NO-UNDO.\no = NEW pkg.Foo().\n",
        ),
        ("src/b/v.p", "MESSAGE \"v\".\n"),
    ];
    let alone = Built::with(sources, "");
    let with = Built::with(sources, "");
    for workspace in [&alone, &with] {
        list(workspace, &[], "exclude = [\"src/pkg/*\"]");
        for (path, text) in files {
            workspace.write(path, text);
        }
    }
    with.write("src/api/Handler.cls", HANDLER);
    list(&with, &[HANDLER_PATH], "exclude = [\"src/pkg/*\"]");

    let (before, after) = (alone.plan(), with.plan());

    compiles_from_its_own_directory(&after, "src/api/Handler.cls");
    assert!(before["propaths"].as_array().unwrap().len() > 1, "{before}");
    for path in ["src/a/u.p", "src/b/v.p"] {
        let (a, b) = (unit(&before, path), unit(&after, path));
        assert_eq!(a["key"], b["key"], "{path}");
        assert_eq!(a["unkeyable"], b["unkeyable"], "{path}");
        assert_eq!(a["class_resolution"], b["class_resolution"], "{path}");
    }
    assert!(unit(&after, "src/a/u.p")["key"].is_string(), "{after}");
    assert_eq!(
        unit(&after, "src/a/u.p")["class_resolution"]["uniform"],
        true
    );
    // The class itself is the one more unit that has a resolution, and it is
    // uniform and keyed.
    for count in ["units", "uniform", "released"] {
        assert_eq!(
            after["class_resolution"][count].as_u64().unwrap(),
            before["class_resolution"][count].as_u64().unwrap() + 1,
            "{count}: {after}"
        );
    }
}

#[test]
fn an_entry_whose_r_code_path_is_the_path_of_another_unit_is_refused() {
    // The class would take the r-code of the procedure: `.cls` sorts before
    // `.p`, so the collision rule would skip the unit that is not listed.
    let workspace = handler();
    workspace.beside_source();
    workspace.write("src/api/Handler.p", "MESSAGE \"p\".\n");

    refused_everywhere(
        &workspace,
        HANDLER_PATH,
        "has the r-code path of src/api/Handler.p",
    );
}

#[test]
fn an_entry_that_would_lose_its_r_code_path_to_another_unit_is_refused() {
    let workspace = Built::with(
        "directories = [\"lib\", \"src\"]\ninclude_paths = [\"lib\", \"src\"]",
        "",
    );
    workspace.write(HANDLER_PATH, HANDLER);
    workspace.write("lib/src/api/Handler.p", "MESSAGE \"p\".\n");
    list(&workspace, &[HANDLER_PATH], "");

    refused_everywhere(
        &workspace,
        HANDLER_PATH,
        "has the r-code path of lib/src/api/Handler.p",
    );
}

#[test]
fn an_entry_written_in_another_case_names_the_unit_that_is_meant() {
    let workspace = handler();
    list(&workspace, &["src/api/handler.cls"], "");

    refused_everywhere(
        &workspace,
        "src/api/handler.cls",
        "the unit is `src/api/Handler.cls`; write the path in the letter case on disk",
    );
}

#[test]
fn a_listed_class_in_a_cycle_of_references_is_refused() {
    let workspace = handler();
    workspace.write(
        HANDLER_PATH,
        "CLASS Handler:\n  DEFINE VARIABLE m AS pkg.Mate NO-UNDO.\nEND CLASS.\n",
    );
    workspace.write(
        "src/pkg/Mate.cls",
        "CLASS pkg.Mate:\n  DEFINE VARIABLE h AS Handler NO-UNDO.\nEND CLASS.\n",
    );

    contradicted(
        &workspace,
        HANDLER_PATH,
        "is the class that the unresolved name handler in src/pkg/Mate.cls gives",
    );
}

#[test]
fn a_reference_that_the_store_already_holds_contradicts_an_entry_added_later() {
    let workspace = Built::new();
    workspace.write(HANDLER_PATH, HANDLER);
    workspace.write("src/y.p", "DEFINE VARIABLE h AS Handler NO-UNDO.\n");
    workspace.build().succeeded();
    workspace.clear_log();

    list(&workspace, &[HANDLER_PATH], "");

    contradicted(&workspace, HANDLER_PATH, "in src/y.p");
}

#[test]
fn a_referencing_unit_that_is_excluded_later_no_longer_contradicts_the_entry() {
    let workspace = Built::new();
    workspace.write(HANDLER_PATH, HANDLER);
    workspace.write("src/y.p", "DEFINE VARIABLE h AS Handler NO-UNDO.\n");
    workspace.build().succeeded();
    list(&workspace, &[HANDLER_PATH], "");
    refused(&workspace.build(), HANDLER_PATH, "in src/y.p");

    list(&workspace, &[HANDLER_PATH], "exclude = [\"src/y.p\"]");

    workspace.build().succeeded();
    assert!(workspace.exists("build/r/src/api/Handler.r"));
}

#[test]
fn the_r_code_of_a_class_that_leaves_the_list_is_removed() {
    for beside in [false, true] {
        let workspace = handler();
        let rcode = match beside {
            true => {
                workspace.beside_source();
                "src/api/Handler.r"
            }
            false => "build/r/src/api/Handler.r",
        };
        workspace.build().succeeded();
        assert!(workspace.exists(rcode), "{rcode}");

        list(&workspace, &[], "");
        workspace.build().succeeded();

        assert!(!workspace.exists(rcode), "{rcode} stays after its entry");
        let plan = workspace.plan();
        assert_eq!(
            skipped_with(&plan, HANDLER_PATH),
            "package-root-not-on-propath: src/api"
        );
    }
}
