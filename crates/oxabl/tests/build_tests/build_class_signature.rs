//! A compile key holds a class that a unit uses by its signature, so that an
//! edit of a method body compiles the class and not its users. Every doubt
//! holds the source. The worker is the fake AVM.

use crate::common;

use common::built::{Built, unit};
use common::{run, stderr, stdout};
use serde_json::{Value, json};

const CLASS: &str = "src/pkg/Foo.cls";
const USER: &str = "src/use.p";
const USE: &str = "DEFINE VARIABLE o AS pkg.Foo NO-UNDO.\no = NEW pkg.Foo().\n";
const UNTOUCHED: &str = "src/other.p";

/// A class with one method; `members` stand before it and `body` in it.
fn foo(members: &str, body: &str) -> String {
    format!(
        "CLASS pkg.Foo:\n{members}    METHOD PUBLIC VOID Say():\n        {body}\n    END METHOD.\nEND CLASS.\n"
    )
}

/// A built workspace with a class, a unit that uses it and one that does not.
/// The sample check is off, which a `ci` build refuses: these tests count the
/// compiles of the keys alone.
fn built() -> Built {
    let workspace = Built::with(
        "include_paths = [\"src\"]",
        "[build.cache]\nenabled = false\n\n[build.verify]\nsample = 0",
    );
    workspace.env("OXABL_CACHE_MODE", Some("developer"));
    workspace.write(CLASS, &foo("", "MESSAGE \"one\"."));
    workspace.write(USER, USE);
    workspace.write(UNTOUCHED, "MESSAGE \"other\".\n");
    workspace.build().succeeded();
    workspace.clear_log();
    workspace
}

/// The units the next build compiles, sorted.
fn compiled_by_a_build(workspace: &Built) -> Vec<String> {
    workspace.clear_log();
    workspace.build().succeeded();
    let mut compiled = workspace.compiled();
    compiled.sort();
    compiled
}

const BOTH: [&str; 2] = ["pkg/Foo.cls", "use.p"];
const CLASS_ONLY: [&str; 1] = ["pkg/Foo.cls"];

#[test]
fn a_body_comment_or_layout_edit_of_a_class_compiles_the_class_alone() {
    let workspace = built();
    workspace.write(CLASS, &foo("", "MESSAGE \"two\"."));

    let plan = workspace.plan();
    let user = unit(&plan, USER);
    assert_eq!(user["action"], "up-to-date", "{plan}");
    assert_eq!(user["same_signature"], json!([CLASS]), "{plan}");
    assert_eq!(unit(&plan, CLASS)["action"], "rebuild", "{plan}");
    assert_eq!(unit(&plan, UNTOUCHED).get("same_signature"), None);
    let output = run(workspace.command(&["--plan", "--probe", "--all"]));
    let text = stdout(&output);
    assert!(
        text.contains("same class signature: src/pkg/Foo.cls"),
        "{text}{}",
        stderr(&output)
    );
    assert!(
        text.contains("(1 with a changed class of the same signature)"),
        "{text}"
    );

    assert_eq!(compiled_by_a_build(&workspace), CLASS_ONLY);

    workspace.write(
        CLASS,
        &foo("", "/* a comment */\n\n\n        MESSAGE \"two\"."),
    );
    assert_eq!(
        compiled_by_a_build(&workspace),
        CLASS_ONLY,
        "a second generation"
    );
}

#[test]
fn a_plan_with_no_probe_agrees_with_the_build_that_kept_a_user() {
    let workspace = built();
    workspace.write(CLASS, &foo("", "MESSAGE \"two\"."));
    assert_eq!(compiled_by_a_build(&workspace), CLASS_ONLY);

    let plan = workspace.plan_unkeyed();

    assert_eq!(unit(&plan, USER)["action"], "up-to-date", "{plan}");
}

#[test]
fn a_declaration_edit_compiles_the_users_also_of_a_private_member() {
    let workspace = built();

    let public = "    DEFINE PUBLIC PROPERTY n AS INTEGER NO-UNDO GET. SET.\n";
    workspace.write(CLASS, &foo(public, "MESSAGE \"one\"."));
    assert_eq!(compiled_by_a_build(&workspace), BOTH, "a public property");

    let private = format!("{public}    DEFINE PRIVATE VARIABLE m AS INTEGER NO-UNDO.\n");
    workspace.write(CLASS, &foo(&private, "MESSAGE \"one\"."));
    assert_eq!(compiled_by_a_build(&workspace), BOTH, "a private variable");
}

#[test]
fn the_setting_source_keys_users_by_the_bytes_of_a_class() {
    let workspace = built();
    workspace.build_keys("class_key = \"source\"");
    workspace.build().succeeded();

    workspace.write(CLASS, &foo("", "MESSAGE \"two\"."));

    assert_eq!(compiled_by_a_build(&workspace), BOTH);
    let plan = workspace.plan();
    assert_eq!(plan.get("class_key_reason"), None, "the project chose this");
}

#[test]
fn an_environment_with_no_proof_keys_users_by_the_bytes_and_says_why() {
    // The environment field, its value, and the line of `oxabl.toml` that
    // the worker has to agree with.
    let version = "proversion = \"12.8\"";
    for (field, value, line) in [
        ("binary_format", "", None),
        (
            "opsys",
            "WIN32",
            Some("proversion = \"12.8\"\nopsys = \"WIN32\""),
        ),
        ("proversion", "11.7", Some("proversion = \"11.7\"")),
    ] {
        let workspace = built();
        if let Some(line) = line {
            let config = workspace.read("oxabl.toml");
            workspace.write("oxabl.toml", &config.replace(version, line));
        }
        workspace.set_environment(&json!({ "env": { field: value } }));
        workspace.build().succeeded();

        workspace.write(CLASS, &foo("", "MESSAGE \"two\"."));

        let plan = workspace.plan();
        let reason = plan["class_key_reason"].as_str().unwrap_or_default();
        assert!(
            reason.contains("proven only on OpenEdge 12.8 on Linux x86-64"),
            "{field}: {plan}"
        );
        let output = run(workspace.command(&["--plan", "--probe"]));
        assert!(
            stdout(&output).contains(reason),
            "{field}: {}",
            stdout(&output)
        );
        assert_eq!(compiled_by_a_build(&workspace), BOTH, "{field}");
    }
}

#[test]
fn print_config_names_the_setting_and_the_proven_environments() {
    let workspace = built();

    let output = run(workspace.command(&["--print-config", "--json"]));

    let config: Value = serde_json::from_str(&stdout(&output)).expect("one JSON document");
    let text = config.to_string();
    assert!(text.contains("build.class_key"), "{text}");
    assert!(text.contains("\"signature\""), "{text}");
    assert!(text.contains("OpenEdge 12.8 on Linux x86-64"), "{text}");
}

/// The compiler reads an included class as text, whatever else names it.
#[test]
fn a_class_that_a_file_of_the_closure_includes_is_held_by_its_bytes() {
    let workspace = built();
    let includes = "&IF FALSE &THEN\n{pkg/Foo.cls}\n&ENDIF\n";
    workspace.write(USER, &format!("{USE}{includes}"));
    workspace.write(
        "src/pkg/Bar.cls",
        &format!("CLASS pkg.Bar:\n{includes}END CLASS.\n"),
    );
    workspace.write(
        "src/through.p",
        "DEFINE VARIABLE o AS pkg.Foo NO-UNDO.\nDEFINE VARIABLE b AS pkg.Bar NO-UNDO.\n",
    );
    workspace.build().succeeded();

    workspace.write(CLASS, &foo("", "MESSAGE \"two\"."));

    let compiled = compiled_by_a_build(&workspace);
    assert!(compiled.contains(&"use.p".to_string()), "{compiled:?}");
    assert!(
        compiled.contains(&"through.p".to_string()),
        "the include stands in another class of the closure: {compiled:?}"
    );
}

#[test]
fn a_class_whose_signature_goes_away_is_held_by_its_bytes_until_it_comes_back() {
    let workspace = built();
    let conditional = "    &IF FALSE &THEN\n    &ENDIF\n";
    let second = "\nCLASS pkg.Second:\nEND CLASS.\n";
    for (why, text) in [
        (
            "an &IF",
            [
                foo(conditional, "MESSAGE \"one\"."),
                foo(conditional, "MESSAGE \"two\"."),
            ],
        ),
        (
            "two classes in one file",
            [
                foo("", "MESSAGE \"one\".") + second,
                foo("", "MESSAGE \"two\".") + second,
            ],
        ),
        (
            "no class at all",
            [
                "MESSAGE \"one\".\n".to_string(),
                "MESSAGE \"two\".\n".to_string(),
            ],
        ),
    ] {
        workspace.write(CLASS, &text[0]);
        workspace.build().succeeded();
        workspace.write(CLASS, &text[1]);
        assert_eq!(compiled_by_a_build(&workspace), BOTH, "{why}");

        workspace.write(CLASS, &foo("", "MESSAGE \"one\"."));
        workspace.build().succeeded();
        workspace.write(CLASS, &foo("", "MESSAGE \"two\"."));
        assert_eq!(compiled_by_a_build(&workspace), CLASS_ONLY, "after {why}");
    }
}

#[test]
fn a_unit_with_an_observed_closure_holds_the_bytes_of_a_class() {
    let workspace = built();
    // Text that oxabl cannot parse: the key is of what the compiler read.
    workspace.write(USER, &format!("§ ¤ 0x9f ((( %%% .\n{USE}"));
    std::thread::sleep(std::time::Duration::from_millis(2_200));
    workspace.build().succeeded();
    workspace.build().succeeded();
    let plan = workspace.plan();
    assert_eq!(unit(&plan, USER)["closure"], "observed", "{plan}");

    workspace.write(CLASS, &foo("", "MESSAGE \"two\"."));

    assert_eq!(compiled_by_a_build(&workspace), BOTH);
}

/// A compile can fail on a body alone. The build fails, and the r-code of a
/// user stays the one of each class with that signature.
#[test]
fn a_body_edit_that_fails_a_class_fails_the_build_and_keeps_its_users() {
    let workspace = built();
    workspace.write(CLASS, &foo("", "MESSAGE \"two\". /* FAKE-FAIL */"));

    let run = workspace.build_with(&["--json"]);

    assert_eq!(run.code, 1, "{}\n{}", run.stdout, run.stderr);
    // The class compiles again in the retry pass; its users never do.
    assert_eq!(workspace.compiled(), ["pkg/Foo.cls", "pkg/Foo.cls"]);
    assert!(!workspace.exists("build/r/pkg/Foo.r"));
    assert!(workspace.exists("build/r/use.r"));

    workspace.write(CLASS, &foo("", "MESSAGE \"two\"."));
    assert_eq!(compiled_by_a_build(&workspace), CLASS_ONLY);
}

/// A signature refuses a character that is not text, also in a comment, so a
/// comment that gains one analyses the class again.
#[test]
fn an_include_comment_that_gains_no_text_gives_the_key_of_a_clean_checkout() {
    let include = "src/inc/body.i";
    for mark in ['\u{fffd}', '\u{7f}'] {
        let edited = format!("/* {mark} */\n");
        let incremental = Built::new();
        let clean = Built::new();
        for (workspace, comment) in [(&incremental, "/* plain */\n"), (&clean, &edited)] {
            workspace.write(CLASS, &foo("    {inc/body.i}\n", "MESSAGE \"one\"."));
            workspace.write(include, comment);
            workspace.write(USER, USE);
        }
        incremental.build().succeeded();
        incremental.write(include, &edited);

        let key = |workspace: &Built| unit(&workspace.plan(), USER)["key"].clone();

        let expected = key(&clean);
        assert!(expected.is_string(), "{mark:?}: {expected}");
        assert_eq!(key(&incremental), expected, "{mark:?}");
    }
}

/// The key of a user is the same for two sources of a class that differ in a
/// body, so a cache serves the user of one to the other.
#[test]
fn a_cache_serves_a_user_across_a_body_edit_of_a_class() {
    let cache = tempfile::TempDir::new().unwrap();
    let first = Built::new();
    first.cache_in(cache.path());
    first.write(CLASS, &foo("", "MESSAGE \"cached\"."));
    first.write(USER, USE);
    first.write(UNTOUCHED, "MESSAGE \"other\".\n");
    first.build().succeeded();
    let second = Built::new();
    second.cache_in(cache.path());
    second.write(CLASS, &foo("", "MESSAGE \"other body\"."));
    second.write(USER, USE);
    second.write(UNTOUCHED, "MESSAGE \"other\".\n");

    second.build().succeeded();

    assert_eq!(second.compiled(), CLASS_ONLY);
}
