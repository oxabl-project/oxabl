//! The sample check of class signatures: a build compiles some of the units
//! that a signature keeps and compares their r-code with the compiler's. The
//! worker is the fake AVM, whose binary r-code the r-code oracle reads.

use crate::common;

use common::built::{Built, of_kind};
use serde_json::{Value, json};

const CLASS: &str = "src/pkg/Foo.cls";
const USERS: [&str; 3] = ["src/a.p", "src/b.p", "src/c.p"];

fn foo(body: &str) -> String {
    format!(
        "CLASS pkg.Foo:\n    METHOD PUBLIC VOID Say():\n        {body}\n    END METHOD.\nEND CLASS.\n"
    )
}

/// A user of `pkg.Foo` with `more` lines.
fn user(more: &str) -> String {
    format!("DEFINE VARIABLE o AS pkg.Foo NO-UNDO.\no = NEW pkg.Foo().\n{more}")
}

/// A built workspace with the class and `users`, each with `more` lines;
/// `tables` are further tables of `oxabl.toml`.
fn built(tables: &str, users: &[&str], more: &str) -> Built {
    let workspace = Built::with("include_paths = [\"src\"]", tables);
    workspace.set_environment(&json!({ "rcode": "binary" }));
    workspace.write(CLASS, &foo("MESSAGE \"one\"."));
    for path in users {
        workspace.write(path, &user(more));
    }
    workspace.build().succeeded();
    workspace.clear_log();
    workspace
}

/// The exit code, the report and the standard error of one build.
fn build(workspace: &Built) -> (i32, Value, String) {
    workspace.clear_log();
    let run = workspace.build_with(&["--json"]);
    let report = serde_json::from_str(&run.stdout)
        .unwrap_or_else(|e| panic!("{e}:\n{}\n{}", run.stdout, run.stderr));
    (run.code, report, run.stderr)
}

fn rcode(workspace: &Built, source: &str) -> Vec<u8> {
    let name = source
        .strip_prefix("src/")
        .unwrap()
        .strip_suffix(".p")
        .unwrap();
    std::fs::read(workspace.path(&format!("build/r/{name}.r"))).unwrap()
}

fn holds(bytes: &[u8], text: &str) -> bool {
    bytes.windows(text.len()).any(|w| w == text.as_bytes())
}

/// The processes that compiled `name`, in log order.
fn compilers(workspace: &Built, name: &str) -> Vec<u32> {
    workspace
        .log_lines()
        .into_iter()
        .filter(|(_, what)| what == name)
        .map(|(process, _)| process)
        .collect()
}

#[test]
fn a_kept_unit_with_the_r_code_of_the_compiler_stays_as_it_is() {
    for workers in ["count = 1", "count = 2"] {
        let workspace = built("", &["src/a.p"], "");
        workspace.workers(workers);
        workspace.build().succeeded();
        let before = rcode(&workspace, "src/a.p");
        workspace.write(CLASS, &foo("MESSAGE \"two\"."));

        let (code, report, stderr) = build(&workspace);

        assert_eq!(code, 0, "{workers}: {report}{stderr}");
        assert_eq!(
            report["sample"],
            json!({ "candidates": 1, "compared": 1, "different": null, "not_comparable": [] }),
            "{workers}: {report}{stderr}"
        );
        let processes = compilers(&workspace, "a.p");
        assert_eq!(processes.len(), 2, "{workers}");
        assert_ne!(
            processes[0], processes[1],
            "{workers}: two processes compile"
        );
        assert_eq!(rcode(&workspace, "src/a.p"), before, "{workers}");
        assert_eq!(report["summary"]["up_to_date"], 1, "{workers}");

        let (code, report, _) = build(&workspace);
        assert_eq!(code, 0, "{workers}");
        assert_eq!(report["sample"], Value::Null, "{workers}: {report}");
        assert_eq!(workspace.compiled(), Vec::<String>::new(), "{workers}");
    }
}

#[test]
fn the_text_report_counts_the_sample() {
    let workspace = built("", &["src/a.p"], "");
    workspace.write(CLASS, &foo("MESSAGE \"two\"."));

    let run = workspace.build();

    run.succeeded();
    assert!(
        run.stdout
            .contains("sample check: 1 of 1 kept units compared, none differs"),
        "{}{}",
        run.stdout,
        run.stderr
    );
}

/// R-code holds the time stamp of each table, which the schema of a database
/// that was loaded again changes, and which no key holds.
#[test]
fn a_table_time_stamp_is_not_a_difference() {
    let database = |stamp: i32| {
        json!({
            "rcode": "binary",
            "databases": [{
                "ldb": "ledger",
                "schema": [["db", "_db-type=PROGRESS"], ["table", "t1"]],
                "stamps": [stamp],
            }],
        })
    };
    let workspace = Built::new();
    workspace.databases(&["ledger"]);
    workspace.set_environment(&database(1_798_054_256));
    workspace.write(CLASS, &foo("MESSAGE \"one\"."));
    workspace.write("src/a.p", &user(""));
    workspace.build().succeeded();

    workspace.set_environment(&database(1_798_054_260));
    workspace.write(CLASS, &foo("MESSAGE \"two\"."));
    let (code, report, stderr) = build(&workspace);

    assert_eq!(code, 0, "{report}{stderr}");
    assert_eq!(report["sample"]["compared"], 1, "{report}{stderr}");
    assert_eq!(
        report["sample"]["different"],
        Value::Null,
        "{report}{stderr}"
    );
}

/// The salt is in the r-code of the fake and in no key: it stands for
/// whatever a signature could miss.
#[test]
fn a_difference_compiles_every_kept_unit_and_fails_a_ci_build() {
    for (mode, exit) in [("ci", 1), ("developer", 0)] {
        let salted = |salt: &str| json!({ "rcode": "binary", "rcode_salt": salt });
        let workspace = built("", &USERS, "");
        let cache = tempfile::TempDir::new().unwrap();
        if mode == "developer" {
            workspace.cache_in(cache.path());
        }
        workspace.set_environment(&salted("first salt"));
        // Compiles again, so that the cache holds what the check reads.
        std::fs::remove_dir_all(workspace.path("build")).unwrap();
        workspace.build().succeeded();

        workspace.set_environment(&salted("second salt"));
        workspace.write(CLASS, &foo("MESSAGE \"two\"."));
        let (code, report, stderr) = build(&workspace);

        assert_eq!(code, exit, "{mode}: {report}{stderr}");
        assert_eq!(report["exit"], exit, "{mode}: {report}");
        let sample = &report["sample"];
        assert_eq!(sample["candidates"], 3, "{mode}: {report}{stderr}");
        assert_eq!(sample["compared"], 1, "{mode}: {report}");
        let sampled = sample["different"]["path"].as_str().unwrap();
        assert!(USERS.contains(&sampled), "{mode}: {sampled}");
        assert_eq!(sample["different"]["classes"], json!([CLASS]), "{mode}");
        let error = format!("error[class-signature-mismatch]: {sampled}: ");
        assert!(stderr.contains(&error), "{mode}: {stderr}");
        assert!(stderr.contains(CLASS), "{mode}: {stderr}");
        assert!(stderr.contains("please report it"), "{mode}: {stderr}");
        for path in USERS {
            let now = rcode(&workspace, path);
            assert!(
                holds(&now, "second salt"),
                "{mode}: {path} is compiled again"
            );
            let unit = common::built::unit(&report, path);
            assert_eq!(unit["source"], "compiled", "{mode}: {report}");
        }
        // Two processes, then eight new ones, then eight that compile twice,
        // then the compile that installs.
        let name = sampled.strip_prefix("src/").unwrap();
        let processes = compilers(&workspace, name);
        assert_eq!(processes.len(), 27, "{mode}: {:?}", workspace.compiled());
        assert_ne!(processes[2], processes[3], "{mode}");
        assert_eq!(processes[10], processes[11], "{mode}");
        assert_ne!(processes[11], processes[12], "{mode}");
        if mode == "developer" {
            // The class alone reaches the cache.
            assert_eq!(report["cache"]["offered"], 1, "{report}");
        }

        let (code, report, stderr) = build(&workspace);
        assert_eq!(code, 0, "{mode}: {report}{stderr}");
        assert_eq!(
            workspace.compiled(),
            Vec::<String>::new(),
            "{mode}: {report}"
        );
    }
}

/// Two compiles do not always show that an address of the compiler varies, so
/// the check adds compiles before it says that a unit differs.
#[test]
fn an_address_that_two_compiles_do_not_show_to_vary_is_not_a_difference() {
    const KEPT: u64 = 0x55f9_d2dc_0008;
    const SEEN: u64 = 0x5571_aeb6_f008;
    const LATER: u64 = 0x5602_1c3a_0008;
    let queue = tempfile::NamedTempFile::new().unwrap();
    let addresses = |lines: &[u64]| {
        let text: Vec<String> = lines.iter().map(u64::to_string).collect();
        std::fs::write(queue.path(), text.join("\n")).unwrap();
    };
    let more = format!("/* FAKE-RCODE-ADDRESS {} */\n", queue.path().display());
    addresses(&[KEPT]);
    let workspace = built("", &["src/a.p"], &more);
    let before = rcode(&workspace, "src/a.p");
    // The first four compiles of the check give one address.
    addresses(&[SEEN, SEEN, SEEN, SEEN, LATER]);
    workspace.write(CLASS, &foo("MESSAGE \"two\"."));

    let (code, report, stderr) = build(&workspace);

    assert_eq!(code, 0, "{report}{stderr}");
    assert_eq!(report["sample"]["compared"], 1, "{report}{stderr}");
    assert_eq!(
        report["sample"]["different"],
        Value::Null,
        "{report}{stderr}"
    );
    assert_eq!(compilers(&workspace, "a.p").len(), 5);
    assert_eq!(rcode(&workspace, "src/a.p"), before);
}

/// On a real AVM, r-code that names a built-in generic type is longer from a
/// process that did not meet the type before. A full build keeps both forms.
#[test]
fn r_code_that_depends_on_the_compiles_before_it_is_not_a_difference() {
    let workspace = built(
        "[build.verify]\nsample = 1.0",
        &["src/a.p", "src/b.p"],
        "/* FAKE-RCODE-HISTORY */\n",
    );
    workspace.workers("count = 1");
    workspace.build().succeeded();
    let forms = [rcode(&workspace, "src/a.p"), rcode(&workspace, "src/b.p")];
    assert_ne!(
        holds(&forms[0], "first in this process"),
        holds(&forms[1], "first in this process"),
        "the build keeps one of each form"
    );
    workspace.write(CLASS, &foo("MESSAGE \"two\"."));

    let (code, report, stderr) = build(&workspace);

    assert_eq!(code, 0, "{report}{stderr}");
    assert_eq!(report["sample"]["compared"], 2, "{report}{stderr}");
    assert_eq!(
        report["sample"]["different"],
        Value::Null,
        "{report}{stderr}"
    );
    assert_eq!(rcode(&workspace, "src/a.p"), forms[0]);
    assert_eq!(rcode(&workspace, "src/b.p"), forms[1]);
}

/// A process that met some of the types gives a form between the two, which
/// no compile of the check reproduces.
#[test]
fn a_history_dependent_unit_that_matches_no_form_is_not_comparable() {
    let salted = |salt: &str| json!({ "rcode": "binary", "rcode_salt": salt });
    let workspace = built("", &["src/a.p"], "/* FAKE-RCODE-HISTORY */\n");
    workspace.set_environment(&salted("another history"));
    workspace.write(CLASS, &foo("MESSAGE \"two\"."));

    let (code, report, stderr) = build(&workspace);

    assert_eq!(code, 0, "{report}{stderr}");
    let sample = &report["sample"];
    assert_eq!(sample["different"], Value::Null, "{report}{stderr}");
    assert_eq!(sample["not_comparable"][0]["path"], "src/a.p", "{report}");
    let why = sample["not_comparable"][0]["why"].as_str().unwrap();
    assert!(why.contains("compiled before"), "{why}");
    assert!(holds(&rcode(&workspace, "src/a.p"), "another history"));
}

/// A process that met a generic type over a class of the workspace, in another
/// unit, leaves names of types out of the r-code. No compile of the unit alone
/// gives that form, and it is no fault of a signature.
#[test]
fn a_unit_that_names_other_generic_types_than_its_compiles_is_not_comparable() {
    const OWN: &str = "\0Progress.Collections.HashMapIterator<pkg.Foo,pkg.Foo>\0";
    const SUPER: &str = "Progress.Collections.IIterator<pkg.Foo>\0";
    let named = |names: &str| json!({ "rcode": "binary", "rcode_salt": names });
    let long = format!("{OWN}{SUPER}");
    for (kept, now, different) in [
        (OWN, long.as_str(), false),
        (long.as_str(), OWN, false),
        (OWN, &format!("{OWN}pkg.Foo\0"), true),
    ] {
        let workspace = built("", &["src/a.p"], "");
        workspace.set_environment(&named(kept));
        std::fs::remove_dir_all(workspace.path("build")).unwrap();
        workspace.build().succeeded();
        workspace.set_environment(&named(now));
        workspace.write(CLASS, &foo("MESSAGE \"two\"."));

        let (code, report, stderr) = build(&workspace);

        assert_eq!(code, i32::from(different), "{now:?}: {report}{stderr}");
        let sample = &report["sample"];
        let found = sample["different"]["path"] == "src/a.p";
        assert_eq!(found, different, "{now:?}: {report}{stderr}");
        let unclear = sample["not_comparable"][0]["path"] == "src/a.p";
        assert_eq!(unclear, !different, "{now:?}: {report}{stderr}");
    }
}

#[test]
fn a_unit_that_cannot_be_compared_is_compiled_and_said() {
    for (rcode, more) in [("binary", "/* FAKE-RCODE-VARIES */\n"), ("text", "")] {
        let workspace = built("", &["src/a.p"], more);
        workspace.set_environment(&json!({ "rcode": rcode }));
        workspace.build().succeeded();
        workspace.write(CLASS, &foo("MESSAGE \"two\"."));

        let (code, report, stderr) = build(&workspace);

        assert_eq!(code, 0, "{rcode}: {report}{stderr}");
        let sample = &report["sample"];
        assert_eq!(sample["compared"], 0, "{rcode}: {report}");
        assert_eq!(sample["different"], Value::Null, "{rcode}: {report}");
        assert_eq!(
            sample["not_comparable"][0]["path"], "src/a.p",
            "{rcode}: {report}"
        );
        assert!(
            stderr.contains("warning: src/a.p: the sample check cannot compare its r-code"),
            "{rcode}: {stderr}"
        );
        // Two processes, two new ones, then the compile that installs.
        assert_eq!(compilers(&workspace, "a.p").len(), 5, "{rcode}");
        let unit = common::built::unit(&report, "src/a.p");
        assert_eq!(unit["source"], "compiled", "{rcode}: {report}");
        assert_eq!(report["summary"]["up_to_date"], 0, "{rcode}: {report}");
    }
}

/// The signature kept a user that the compiler refuses now, so the class did
/// change for it.
#[test]
fn a_kept_unit_that_no_longer_compiles_is_a_difference() {
    let workspace = built("", &["src/a.p"], "/* FAKE-FAIL-ONCE */\n");
    // With no place for its marker, the fake fails on every compile.
    std::fs::remove_dir_all(workspace.path("fake-state")).unwrap();
    workspace.write(CLASS, &foo("MESSAGE \"two\"."));

    let (code, report, stderr) = build(&workspace);

    assert_eq!(code, 1, "{report}{stderr}");
    let different = &report["sample"]["different"];
    assert_eq!(different["path"], "src/a.p", "{report}{stderr}");
    assert_eq!(different["why"], "it does not compile now", "{report}");
    let error = "error[class-signature-mismatch]: src/a.p: ";
    assert!(stderr.contains(error), "{stderr}");
    assert!(!workspace.exists("build/r/a.r"), "no r-code in doubt stays");
}

/// A compile can fail on a body alone, so the users of that class are kept.
/// A check would bind the class that failed.
#[test]
fn a_kept_unit_that_reads_a_failed_class_is_checked_by_a_later_build() {
    let workspace = built("", &["src/a.p"], "");
    workspace.write(CLASS, &foo("MESSAGE \"two\". /* FAKE-FAIL */"));

    let (code, report, stderr) = build(&workspace);

    assert_eq!(code, 1, "{report}{stderr}");
    assert_eq!(report["sample"], Value::Null, "{report}");
    assert_eq!(compilers(&workspace, "a.p"), Vec::<u32>::new());

    workspace.write(CLASS, &foo("MESSAGE \"two\"."));
    let (code, report, stderr) = build(&workspace);

    assert_eq!(code, 0, "{report}{stderr}");
    assert_eq!(report["sample"]["compared"], 1, "{report}{stderr}");
}

/// The class compiles in the next build with the same text, so nothing but the
/// missing check of its user asks for one.
#[test]
fn a_kept_unit_that_no_check_reached_is_not_recorded_as_checked() {
    let workspace = built("", &["src/a.p"], "");
    // The build tries a failed unit two times.
    workspace.write(CLASS, &foo("MESSAGE \"two\". /* FAKE-FAIL-TWICE */"));
    let (code, report, stderr) = build(&workspace);
    assert_eq!(code, 1, "{report}{stderr}");
    assert_eq!(report["sample"], Value::Null, "{report}");

    let (code, report, stderr) = build(&workspace);

    assert_eq!(code, 0, "{report}{stderr}");
    assert_eq!(report["sample"]["compared"], 1, "{report}{stderr}");
}

/// The error names the class of the unit that differs, not each class that
/// kept a unit.
#[test]
fn a_difference_names_the_classes_of_its_own_unit() {
    const OTHER: &str = "src/pkg/Bar.cls";
    let bar = |body: &str| foo(body).replace("pkg.Foo", "pkg.Bar");
    let salted = |salt: &str| json!({ "rcode": "binary", "rcode_salt": salt });
    let workspace = built("", &["src/a.p"], "");
    workspace.write(OTHER, &bar("MESSAGE \"one\"."));
    workspace.write("src/b.p", &user("").replace("pkg.Foo", "pkg.Bar"));
    workspace.set_environment(&salted("first salt"));
    workspace.build().succeeded();

    workspace.set_environment(&salted("second salt"));
    workspace.write(CLASS, &foo("MESSAGE \"two\"."));
    workspace.write(OTHER, &bar("MESSAGE \"two\"."));
    let (_, report, stderr) = build(&workspace);

    let sample = &report["sample"];
    assert_eq!(sample["candidates"], 2, "{report}{stderr}");
    let class = match sample["different"]["path"].as_str() {
        Some("src/a.p") => CLASS,
        Some("src/b.p") => OTHER,
        path => panic!("{path:?}: {report}{stderr}"),
    };
    assert_eq!(sample["different"]["classes"], json!([class]), "{report}");
}

/// A unit that the check compiles again is not up to date, and the build knows
/// which one that is only after the check.
#[test]
fn an_event_says_up_to_date_only_for_a_unit_that_stays() {
    const WARNS: &str = "/* FAKE-WARN-NOPOS */\n";
    for (rate, order) in [
        ("1.0", vec!["src/w.p", CLASS, "src/a.p"]),
        ("0", vec!["src/a.p", "src/b.p", "src/w.p", CLASS]),
    ] {
        let cache = tempfile::TempDir::new().unwrap();
        let workspace = Built::with(
            "include_paths = [\"src\"]",
            &format!("[build.verify]\nsample = {rate}"),
        );
        workspace.cache_in(cache.path());
        workspace.set_environment(&json!({ "rcode": "binary" }));
        workspace.write(CLASS, &foo("MESSAGE \"one\"."));
        workspace.write("src/a.p", &user(WARNS));
        workspace.write(
            "src/b.p",
            &user(&format!("{WARNS}/* FAKE-RCODE-VARIES */\n")),
        );
        workspace.write("src/w.p", WARNS);
        workspace.build().succeeded();
        workspace.write(CLASS, &foo("MESSAGE \"two\"."));

        let run = workspace.build_with(&["--events"]);

        run.succeeded();
        let events = run.events();
        let seen: Vec<&str> = events
            .iter()
            .filter(|event| {
                event["event"] == "unit-up-to-date"
                    || (event["event"] == "unit-finished" && event["path"] == CLASS)
            })
            .map(|event| event["path"].as_str().unwrap())
            .collect();
        assert_eq!(seen, order, "{rate}: {events:?}");
        let again = of_kind(&events, "unit-finished")
            .iter()
            .filter(|event| event["path"] == "src/b.p")
            .count();
        assert_eq!(again, usize::from(rate == "1.0"), "{rate}: {events:?}");
    }
}

#[test]
fn a_rate_of_zero_turns_the_check_off_except_in_a_ci_build() {
    let workspace = built("", &["src/a.p"], "");
    workspace.reconfigure("include_paths = [\"src\"]", "[build.verify]\nsample = 0");

    let refused = workspace.build();

    assert_eq!(refused.code, 2, "{}{}", refused.stdout, refused.stderr);
    assert!(
        refused.stderr.contains("[build.verify].sample"),
        "{}",
        refused.stderr
    );

    let cache = tempfile::TempDir::new().unwrap();
    workspace.cache_in(cache.path());
    workspace.build().succeeded();
    workspace.write(CLASS, &foo("MESSAGE \"two\"."));
    let (code, report, stderr) = build(&workspace);

    assert_eq!(code, 0, "{report}{stderr}");
    assert_eq!(report["sample"], Value::Null, "{report}");
    assert_eq!(workspace.compiled(), ["pkg/Foo.cls"]);
}

/// Unix only: the signal is sent with `kill`.
#[cfg(unix)]
#[test]
fn a_cancel_during_the_check_leaves_it_to_the_next_build() {
    let workspace = built("", &["src/a.p"], "");
    let before = rcode(&workspace, "src/a.p");
    workspace.write(CLASS, &foo("MESSAGE \"two\"."));
    workspace.env("FAKE_AVM_COMPILE_MS", Some("5000"));
    let child = workspace.spawn(&["--json"]);
    common::wait::until("the check compiles", || {
        !compilers(&workspace, "a.p").is_empty()
    });

    let killed = std::process::Command::new("kill")
        .args(["-INT", &child.id().to_string()])
        .status()
        .unwrap();
    assert!(killed.success());
    let output = common::wait::output("the cancel ends the build", child);

    assert_eq!(
        output.status.code(),
        Some(130),
        "{}{}",
        common::stdout(&output),
        common::stderr(&output)
    );
    assert_eq!(rcode(&workspace, "src/a.p"), before);
    workspace.env("FAKE_AVM_COMPILE_MS", None);
    let (code, report, stderr) = build(&workspace);
    assert_eq!(code, 0, "{report}{stderr}");
    assert_eq!(report["sample"]["compared"], 1, "{report}{stderr}");
    assert_eq!(compilers(&workspace, "a.p").len(), 2);
}
