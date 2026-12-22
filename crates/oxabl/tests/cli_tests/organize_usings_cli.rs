//! `oxabl fix --organize-usings` (`docs/design/code-actions.md`, "Organize
//! USINGs"): the order, the removal of a `USING` that nothing uses, the addition
//! of one that a `NEW` needs, and each case that keeps a `USING` for a doubt.
//! Synthetic ABL only.

use std::fs;
use std::process::Command;

use tempfile::TempDir;

struct Out {
    exit: Option<i32>,
    stdout: String,
    stderr: String,
}

struct Project {
    dir: TempDir,
}

impl Project {
    /// A project whose include path is `src`, with three classes in two packages.
    fn new() -> Self {
        let project = Project {
            dir: TempDir::new().unwrap(),
        };
        project.write(
            "oxabl.toml",
            "[workspace]\nname = \"t\"\n\n[workspace.sources]\ninclude_paths = [\"src\"]\n",
        );
        for (name, file) in [
            ("app.util.Helper", "app/util/Helper"),
            ("app.util.Logger", "app/util/Logger"),
            ("app.model.Order", "app/model/Order"),
            ("app.model.Part", "app/model/Part"),
        ] {
            project.write(
                &format!("src/{file}.cls"),
                format!("CLASS {name}:\nEND CLASS.\n"),
            );
        }
        project
    }

    fn write(&self, rel: &str, bytes: impl AsRef<[u8]>) {
        let path = self.dir.path().join(rel);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, bytes).unwrap();
    }

    fn read(&self, rel: &str) -> String {
        fs::read_to_string(self.dir.path().join(rel)).unwrap()
    }

    fn fix(&self, args: &[&str]) -> Out {
        let output = Command::new(env!("CARGO_BIN_EXE_oxabl"))
            .current_dir(self.dir.path())
            .arg("fix")
            .args(args)
            .output()
            .unwrap();
        Out {
            exit: output.status.code(),
            stdout: String::from_utf8_lossy(&output.stdout).into_owned(),
            stderr: String::from_utf8_lossy(&output.stderr).into_owned(),
        }
    }

    /// Organize `main.p` with `text` and give the file after it.
    #[track_caller]
    fn organize(&self, text: &str) -> (String, Out) {
        self.organize_at("main.p", text)
    }

    #[track_caller]
    fn organize_at(&self, rel: &str, text: &str) -> (String, Out) {
        self.write(rel, text);
        let out = self.fix(&["--organize-usings", rel]);
        assert_eq!(out.exit, Some(0), "{}", out.stderr);
        // A plan that the guard refuses leaves the file as it was, which a
        // test of an unchanged file cannot tell from a plan that changes nothing.
        assert!(
            !out.stderr.contains("could not be rewritten"),
            "the guard refused the plan: {}",
            out.stderr
        );
        (self.read(rel), out)
    }

    /// A project where `lib.util` lists one class, so that `Third` of that
    /// package, `Root` and `Error` exist only as classes the listing lacks.
    fn with_unlisted_classes() -> Self {
        let project = Project::new();
        project.write(
            "src/lib/util/Other.cls",
            "CLASS lib.util.Other:\nEND CLASS.\n",
        );
        project
    }
}

#[track_caller]
fn organized(text: &str) -> (String, Out) {
    Project::new().organize(text)
}

const BODY: &str = "DEFINE VARIABLE o AS Order NO-UNDO.\no = NEW Order().\n";

#[test]
fn sorts_and_removes_what_nothing_uses() {
    let text = format!(
        "USING app.util.Logger.\nUSING app.model.Order.\nUSING app.util.Helper.\nUSING app.model.Part.\n\n{BODY}l = NEW Logger().\n"
    );
    let (after, out) = organized(&text);
    assert_eq!(
        after,
        format!("USING app.model.Order.\nUSING app.util.Logger.\n\n{BODY}l = NEW Logger().\n")
    );
    assert_eq!(out.stderr, "");
}

#[test]
fn an_organized_file_is_unchanged_and_check_agrees() {
    let project = Project::new();
    let text =
        format!("USING app.model.Order.\nUSING app.util.Logger.\n\n{BODY}l = NEW Logger().\n");
    let (after, _) = project.organize(&text);
    assert_eq!(after, text);
    let out = project.fix(&["--organize-usings", "--check", "main.p"]);
    assert_eq!(out.exit, Some(0), "{}", out.stderr);
    project.write(
        "main.p",
        format!("USING app.util.Logger.\nUSING app.model.Order.\n\n{BODY}l = NEW Logger().\n"),
    );
    let out = project.fix(&["--organize-usings", "--check", "main.p"]);
    assert_eq!(out.exit, Some(1), "{}", out.stderr);
    assert!(out.stderr.contains("would fix"), "{}", out.stderr);
    assert!(project.read("main.p").starts_with("USING app.util.Logger."));
}

#[test]
fn the_order_ignores_case_and_goes_by_the_whole_name() {
    let text = "USING app.util.Logger.\nUSING APP.MODEL.Part.\nUSING app.model.Order.\n\no = NEW Order(). l = NEW Logger(). p = NEW Part().\n";
    let (after, _) = organized(text);
    assert_eq!(
        after,
        "USING app.model.Order.\nUSING APP.MODEL.Part.\nUSING app.util.Logger.\n\no = NEW Order(). l = NEW Logger(). p = NEW Part().\n"
    );
}

#[test]
fn adds_the_using_that_one_class_resolves_in_its_place() {
    let text = "USING app.util.Logger.\n\nl = NEW Logger().\no = NEW Order().\n";
    let (after, _) = organized(text);
    assert_eq!(
        after,
        "USING app.model.Order.\nUSING app.util.Logger.\n\nl = NEW Logger().\no = NEW Order().\n"
    );
}

#[test]
fn adds_a_using_to_a_file_that_has_none_after_its_header() {
    let (after, _) = organized("/* header */\no = NEW Order().\n");
    assert_eq!(
        after,
        "/* header */\nUSING app.model.Order.\no = NEW Order().\n"
    );
}

#[test]
fn a_class_with_two_candidates_is_not_added_and_the_run_says_why() {
    let project = Project::new();
    project.write("src/alt/Order.cls", "CLASS alt.Order:\nEND CLASS.\n");
    let text = "o = NEW Order().\n";
    let (after, out) = project.organize(text);
    assert_eq!(after, text);
    assert!(
        out.stderr.contains("no USING added for `Order`"),
        "{}",
        out.stderr
    );
}

#[test]
fn comments_move_with_their_statement_and_the_header_stays() {
    let text = "/* header */\n/* the logger */\nUSING app.util.Logger.\nUSING app.model.Order. // orders\n\nl = NEW Logger(). o = NEW Order().\n";
    let (after, _) = organized(text);
    assert_eq!(
        after,
        "/* header */\nUSING app.model.Order. // orders\n/* the logger */\nUSING app.util.Logger.\n\nl = NEW Logger(). o = NEW Order().\n"
    );
}

#[test]
fn a_header_before_a_blank_line_stays_on_top() {
    let text = "/* header */\n\nUSING app.util.Logger.\nUSING app.model.Order.\n\nl = NEW Logger(). o = NEW Order().\n";
    let (after, _) = organized(text);
    assert!(after.starts_with("/* header */\n\nUSING app.model.Order.\n"));
}

#[test]
fn a_header_that_touches_the_first_using_stays_on_top_too() {
    let text = "/* header */\nUSING app.util.Logger.\nUSING app.model.Order.\n\nl = NEW Logger(). o = NEW Order().\n";
    let (after, _) = organized(text);
    assert!(
        after.starts_with("/* header */\nUSING app.model.Order.\nUSING app.util.Logger.\n"),
        "{after}"
    );
}

#[test]
fn blank_lines_keep_the_groups_and_each_group_is_sorted_alone() {
    let text = "USING app.util.Logger.\nUSING app.model.Order.\n\nUSING app.util.Helper.\nUSING app.model.Part.\n\nl = NEW Logger(). o = NEW Order(). h = NEW Helper(). p = NEW Part().\n";
    let (after, _) = organized(text);
    assert_eq!(
        after,
        "USING app.model.Order.\nUSING app.util.Logger.\n\nUSING app.model.Part.\nUSING app.util.Helper.\n\nl = NEW Logger(). o = NEW Order(). h = NEW Helper(). p = NEW Part().\n"
    );
}

#[test]
fn a_group_that_is_removed_takes_its_blank_line_with_it() {
    let text = "USING app.util.Logger.\n\nUSING app.model.Part.\n\nl = NEW Logger().\n";
    let (after, _) = organized(text);
    assert_eq!(after, "USING app.util.Logger.\n\nl = NEW Logger().\n");
}

#[test]
fn a_duplicate_is_removed() {
    let text = "USING app.util.Logger.\nusing APP.UTIL.LOGGER.\n\nl = NEW Logger().\n";
    let (after, _) = organized(text);
    assert_eq!(after, "USING app.util.Logger.\n\nl = NEW Logger().\n");
}

#[test]
fn from_clauses_stay_as_written() {
    let text = "USING app.util.Logger FROM PROPATH.\nUSING System.Windows.Forms.* FROM ASSEMBLY.\nUSING System.Drawing.Color FROM ASSEMBLY.\n\nl = NEW Logger().\n";
    let (after, out) = organized(text);
    // The explicit .NET type is unused and goes; the wildcard stays, with why.
    assert_eq!(
        after,
        "USING app.util.Logger FROM PROPATH.\nUSING System.Windows.Forms.* FROM ASSEMBLY.\n\nl = NEW Logger().\n"
    );
    assert!(
        out.stderr
            .contains("oxabl cannot list the types of a .NET assembly"),
        "{}",
        out.stderr
    );
}

#[test]
fn keeps_the_case_and_the_line_break_of_the_file() {
    let text = "using app.util.Logger.\r\n\r\nl = NEW Logger(). o = NEW Order().\r\n";
    let (after, _) = organized(text);
    assert_eq!(
        after,
        "using app.model.Order.\r\nusing app.util.Logger.\r\n\r\nl = NEW Logger(). o = NEW Order().\r\n"
    );
}

#[test]
fn a_wildcard_stays_while_a_class_of_its_package_is_written() {
    let text = "USING app.model.*.\nUSING app.util.*.\n\no = NEW Order().\n";
    let (after, _) = organized(text);
    assert_eq!(after, "USING app.model.*.\n\no = NEW Order().\n");
}

#[test]
fn a_wildcard_of_a_package_that_is_not_listed_stays_with_a_reason() {
    let text = "USING vendor.unknown.*.\n\nDISPLAY 1.\n";
    let (after, out) = organized(text);
    assert_eq!(after, text);
    assert!(
        out.stderr.contains("no class of the package is listed"),
        "{}",
        out.stderr
    );
}

#[test]
fn a_name_in_a_string_keeps_its_using() {
    let text = "USING app.util.Helper.\n\nc = Progress.Lang.Class:Foo(\"Helper\").\nDISPLAY \"app.util.Helper\".\n";
    let (after, out) = organized(text);
    assert_eq!(after, text);
    assert!(
        out.stderr.contains("`helper` is written in a string"),
        "{}",
        out.stderr
    );
}

#[test]
fn dynamic_forms_keep_every_unused_using() {
    for (form, reason) in [
        ("o = DYNAMIC-NEW cn ().", "DYNAMIC-NEW"),
        ("c = Progress.Lang.Class:GetClass(cn).", "GetClass"),
        (
            "o = CAST(x, VALUE(cn)).",
            "CAST has a type that is not a plain name",
        ),
    ] {
        let text = format!("USING app.util.Helper.\nUSING app.model.Part.\n\n{form}\n");
        let (after, out) = organized(&text);
        assert_eq!(
            after,
            format!("USING app.model.Part.\nUSING app.util.Helper.\n\n{form}\n"),
            "{form}"
        );
        assert!(out.stderr.contains(reason), "{form}: {}", out.stderr);
    }
}

#[test]
fn dynamic_cast_and_dynamic_property_keep_every_unused_using() {
    for form in [
        "o = DYNAMIC-CAST(x, cn).",
        "o = DYNAMIC-CAST(x, \"a\" + cn).",
        "o = DYNAMIC-CAST(x, \"Unrelated\").",
        "o = DYNAMIC-PROPERTY(\"Unrelated\", \"P\").",
    ] {
        let text = format!("USING app.util.Helper.\n\n{form}\n");
        let (after, out) = organized(&text);
        assert_eq!(after, text, "{form}");
        assert!(
            out.stderr.contains("DYNAMIC-CAST can name")
                || out.stderr.contains("DYNAMIC-PROPERTY can read"),
            "{form}: {}",
            out.stderr
        );
    }
    // A literal name is a string: the string rule keeps the word it holds.
    let text = "USING app.util.Helper.\n\no = DYNAMIC-CAST(x, \"Helper\").\n";
    let (after, out) = organized(text);
    assert_eq!(after, text);
    assert!(out.stderr.contains("written in a string"), "{}", out.stderr);
}

#[test]
fn get_class_on_an_object_keeps_nothing_and_on_the_class_keeps_every_using() {
    let (after, _) = organized("USING app.util.Helper.\n\nDISPLAY x:GetClass():TypeName.\n");
    assert_eq!(after, "DISPLAY x:GetClass():TypeName.\n");
    for call in [
        "Progress.Lang.Class:GetClass(cn)",
        "CLASS:GetClass(cn)",
        "Class:GetClass(cn)",
    ] {
        let text = format!("USING app.util.Helper.\n\nc = {call}.\n");
        let (after, out) = organized(&text);
        assert_eq!(after, text, "{call}");
        assert!(out.stderr.contains("GetClass"), "{call}: {}", out.stderr);
    }
}

#[test]
fn a_cast_to_a_plain_name_does_not_keep_anything() {
    let text = "USING app.util.Helper.\n\no = CAST(x, Order).\n";
    let (after, _) = organized(text);
    // `Helper` goes, and the class that the cast names gets its own `USING`.
    assert_eq!(after, "USING app.model.Order.\n\no = CAST(x, Order).\n");
}

#[test]
fn an_include_that_does_not_resolve_keeps_every_unused_using() {
    let text = "USING app.util.Helper.\n\n{missing.i}\nDISPLAY 1.\n";
    let (after, out) = organized(text);
    assert_eq!(after, text);
    assert!(
        out.stderr.contains("an include did not resolve"),
        "{}",
        out.stderr
    );
}

#[test]
fn an_include_that_writes_the_name_keeps_its_using_and_one_that_does_not_does_not() {
    let project = Project::new();
    project.write("src/uses.i", "h = NEW Helper().\n");
    project.write("src/quiet.i", "DISPLAY 1.\n");
    let (after, out) =
        project.organize("USING app.util.Helper.\nUSING app.util.Logger.\n\n{uses.i}\n");
    assert_eq!(after, "USING app.util.Helper.\n\n{uses.i}\n");
    assert_eq!(out.stderr, "");
    let (after, _) = project.organize("USING app.util.Helper.\n\n{quiet.i}\n");
    assert_eq!(after, "{quiet.i}\n");
}

#[test]
fn a_name_made_by_a_preprocessor_reference_keeps_the_using() {
    let text = "USING app.model.Part.\nUSING app.util.Helper.\n&SCOPED-DEFINE cls Helper\no = NEW {&cls}().\n";
    let (after, out) = organized(text);
    assert_eq!(after, text);
    assert!(
        out.stderr
            .contains("a name is made by a preprocessor reference"),
        "{}",
        out.stderr
    );
}

#[test]
fn a_name_that_the_raw_text_cannot_parse_around_a_reference_leaves_the_file() {
    let text = "USING app.util.Helper.\n&SCOPED-DEFINE a Hel\no = NEW {&a}per().\n";
    let (after, out) = organized(text);
    assert_eq!(after, text);
    assert!(out.stderr.contains("does not parse"), "{}", out.stderr);
}

#[test]
fn a_name_in_an_untaken_branch_still_counts() {
    let text = "USING app.util.Helper.\n\n&IF DEFINED(never) &THEN\nh = NEW Helper().\n&ENDIF\n";
    let (after, _) = organized(text);
    assert_eq!(after, text);
}

#[test]
fn a_file_that_does_not_parse_is_left_alone_and_check_cannot_pass_it() {
    let project = Project::new();
    let text = "USING app.util.Logger.\nUSING app.model.Order.\nDEFINE VARIABLE.\n";
    project.write("main.p", text);
    let out = project.fix(&["--organize-usings", "main.p"]);
    assert_eq!(out.exit, Some(0));
    assert_eq!(project.read("main.p"), text);
    assert!(out.stderr.contains("does not parse"), "{}", out.stderr);
    let out = project.fix(&["--organize-usings", "--check", "main.p"]);
    assert_eq!(out.exit, Some(3), "{}", out.stderr);
}

#[test]
fn an_include_file_is_not_organized() {
    let project = Project::new();
    let text = "USING app.util.Logger.\nUSING app.model.Order.\n";
    project.write("part.i", text);
    let out = project.fix(&["--organize-usings", "part.i"]);
    assert_eq!(project.read("part.i"), text);
    assert!(out.stderr.contains("include file"), "{}", out.stderr);
}

#[test]
fn a_using_that_shares_its_line_with_code_is_left_alone() {
    let text = "USING app.util.Logger. USING app.model.Order.\n\nDISPLAY 1.\n";
    let (after, out) = organized(text);
    assert_eq!(after, text);
    assert!(out.stderr.contains("shares its line"), "{}", out.stderr);
}

#[test]
fn stdout_prints_the_result_and_leaves_the_file() {
    let project = Project::new();
    let text =
        "USING app.util.Logger.\nUSING app.model.Order.\n\nl = NEW Logger(). o = NEW Order().\n";
    project.write("main.p", text);
    let out = project.fix(&["--organize-usings", "--stdout", "main.p"]);
    assert_eq!(out.exit, Some(0));
    assert!(out.stdout.starts_with("USING app.model.Order.\n"));
    assert_eq!(project.read("main.p"), text);
}

#[test]
fn is_idempotent_on_a_mixed_file() {
    let project = Project::new();
    let (first, _) = project.organize(
        "USING app.util.Logger.\nUSING app.model.Part.\n\nl = NEW Logger().\no = NEW Order().\n",
    );
    let (second, _) = project.organize(&first);
    assert_eq!(first, second);
}

#[test]
fn only_the_using_block_changes() {
    // Everything after the block is byte for byte the same, whatever it holds.
    let tail = "\n/* a ~\n comment */\nDEFINE VARIABLE s AS CHARACTER NO-UNDO INITIAL \"USING app.util.Helper.\".\n{&OPSYS}\nl = NEW Logger().\n";
    let text = format!("USING app.util.Logger.\nUSING app.util.Helper.\n{tail}");
    let (after, _) = organized(&text);
    assert!(after.ends_with(tail), "{after}");
}

const BOTH_LISTS: &str = "DEFINE VARIABLE l AS List NO-UNDO.\n";

#[test]
fn wildcards_keep_their_order_because_the_first_match_wins() {
    // The compiler gives `List` to the first wildcard that has it: a different
    // class for each order (the other one is generic).
    for order in [
        "USING Progress.Collections.*.\nUSING OpenEdge.Core.Collections.*.\n",
        "USING OpenEdge.Core.Collections.*.\nUSING Progress.Collections.*.\n",
    ] {
        let text = format!("{order}\n{BOTH_LISTS}");
        let (after, _) = organized(&text);
        assert_eq!(after, text, "{order}");
    }
}

#[test]
fn explicit_imports_of_one_simple_name_keep_their_order() {
    for order in [
        "USING Progress.Collections.List.\nUSING OpenEdge.Core.Collections.List.\n",
        "USING OpenEdge.Core.Collections.List.\nUSING Progress.Collections.List.\n",
    ] {
        let text = format!("{order}\nl = NEW List().\n");
        let (after, _) = organized(&text);
        assert_eq!(after, text, "{order}");
    }
}

#[test]
fn no_import_crosses_a_wildcard_and_the_runs_between_are_sorted() {
    let text = "USING app.util.Logger.\nUSING app.model.Part.\nUSING app.model.*.\nUSING app.util.Helper.\nUSING app.util.Logger2.\nUSING app.util.Atlas.\n\no = NEW Order(). p = NEW Part(). l = NEW Logger(). h = NEW Helper(). a = NEW Atlas(). m = NEW Logger2().\n";
    let (after, _) = organized(text);
    assert_eq!(
        after,
        "USING app.model.Part.\nUSING app.util.Logger.\nUSING app.model.*.\nUSING app.util.Atlas.\nUSING app.util.Helper.\nUSING app.util.Logger2.\n\no = NEW Order(). p = NEW Part(). l = NEW Logger(). h = NEW Helper(). a = NEW Atlas(). m = NEW Logger2().\n"
    );
}

#[test]
fn a_wildcard_stays_while_a_type_name_may_come_from_an_unlisted_class() {
    // `lib.util` lists one class; `Third` exists only as r-code.
    let project = Project::with_unlisted_classes();
    for body in [
        "DEFINE VARIABLE c AS Progress.Lang.Class NO-UNDO.\nc = GET-CLASS(Third).\n",
        "DEFINE VARIABLE c AS Progress.Lang.Class NO-UNDO.\nc = get-class (Third).\n",
        "DEFINE VARIABLE t AS Third NO-UNDO.\n",
        "x = Third:Run().\n",
        "o = NEW Third().\n",
        "METHOD PUBLIC Third Make(): END.\n",
    ] {
        let text = format!("USING lib.util.*.\n\n{body}");
        let (after, out) = project.organize(&text);
        assert_eq!(after, text, "{body}");
        assert!(out.stderr.contains("`third`"), "{body}: {}", out.stderr);
    }
    // A run-time type name: no word of a `USING` shows it.
    for body in [
        "o = DYNAMIC-CAST(x, \"Third\").\n",
        "o = DYNAMIC-CAST(x, cName).\n",
        "o = DYNAMIC-PROPERTY(\"Third\", \"P\").\n",
    ] {
        let text = format!("USING lib.util.*.\n\n{body}");
        let (after, out) = project.organize(&text);
        assert_eq!(after, text, "{body}");
        assert!(out.stderr.contains("DYNAMIC-"), "{body}: {}", out.stderr);
    }
}

#[test]
fn a_class_does_not_resolve_its_own_simple_name() {
    // Measured: `AS Foo` in `CLASS app.y.Foo` is `lib.util.Foo` while the wildcard
    // stands, so the wildcard stays although the listing has no `Foo` in it.
    let project = Project::with_unlisted_classes();
    let text = "USING lib.util.*.\n\nCLASS app.y.Foo:\n  DEFINE PRIVATE VARIABLE f AS Foo NO-UNDO.\nEND CLASS.\n";
    let (after, out) = project.organize(text);
    assert_eq!(after, text);
    assert!(out.stderr.contains("`foo`"), "{}", out.stderr);
    // The fully qualified own name resolves with no help of the wildcard.
    let text = "USING lib.util.*.\n\nCLASS app.y.Foo:\n  DEFINE PRIVATE VARIABLE f AS app.y.Foo NO-UNDO.\nEND CLASS.\n";
    let (after, _) = project.organize(text);
    assert!(!after.contains("lib.util"), "{after}");
}

#[test]
fn a_wildcard_of_the_built_in_classes_stays_for_an_undocumented_class() {
    let text = "USING OpenEdge.Core.*.\n\nDEFINE VARIABLE x AS NotDocumentedThing NO-UNDO.\n";
    let (after, out) = organized(text);
    assert_eq!(after, text);
    assert!(
        out.stderr.contains("`notdocumentedthing`"),
        "{}",
        out.stderr
    );
}

#[test]
fn a_wildcard_goes_when_every_type_name_resolves_without_it() {
    // An explicit import, a fully qualified `Progress.Lang` class, a fully
    // qualified listed name, a variable before `:` and a data type.
    let text = "USING app.model.Order.\nUSING app.util.*.\nUSING lib.none.*.\n\nDEFINE VARIABLE o AS Order NO-UNDO.\nDEFINE VARIABLE e AS Progress.Lang.Error NO-UNDO.\nDEFINE VARIABLE p AS app.model.Part NO-UNDO.\nDEFINE VARIABLE q AS HANDLE NO-UNDO.\nDEFINE VARIABLE r AS Progress.Lang.Object NO-UNDO.\nq:NAME = \"x\".\nDISPLAY CAST(q, Progress.Lang.Object):ToString().\n";
    let (after, _) = organized(text);
    assert_eq!(
        after,
        text.replacen("USING app.util.*.\n", "", 1),
        "only the wildcard that nothing needs goes"
    );
}

#[test]
fn a_class_that_a_later_wildcard_lists_does_not_free_the_wildcard_before_it() {
    // `app.util.*` comes first, so it could hold an r-code `Order` that wins.
    let text = "USING app.util.*.\nUSING app.model.*.\n\no = NEW Order().\n";
    let (after, out) = organized(text);
    assert_eq!(after, text);
    assert!(out.stderr.contains("`order`"), "{}", out.stderr);
}

#[test]
fn a_preprocessor_reference_in_a_branch_that_is_not_taken_keeps_the_using() {
    let project = Project::new();
    project.write("src/x/defs.i", "&GLOBAL-DEFINE CLS Helper\n");
    let branch = |inside: &str| {
        format!(
            "USING app.util.Helper.\n{{x/defs.i}}\n&IF \"{{&OPSYS}}\" = \"NOPE\" &THEN\n{inside}\n&ENDIF\n"
        )
    };
    let text = branch("MESSAGE {&CLS}:ToString().");
    let (after, out) = project.organize(&text);
    assert_eq!(after, text);
    assert!(
        out.stderr
            .contains("a branch that is not taken uses a preprocessor reference"),
        "{}",
        out.stderr
    );
    // The same file with no reference in the branch loses the `USING`.
    let (after, _) = project.organize(&branch("MESSAGE \"x\"."));
    assert!(after.starts_with("{x/defs.i}"), "{after}");
}

#[test]
fn a_refused_organize_step_leaves_the_result_of_the_other_steps_unwritten() {
    let project = Project::new();
    let text = "&ANALYZE-SUSPEND _UIB-CODE-BLOCK _CUSTOM _DEFINITIONS\nUSING app.util.Logger.\nUSING app.model.Order.\n&ANALYZE-RESUME\n";
    project.write("part.i", text);
    let out = project.fix(&["--strip-appbuilder", "--organize-usings", "part.i"]);
    assert_eq!(project.read("part.i"), text);
    assert!(out.stderr.contains("include file"), "{}", out.stderr);
}

#[test]
fn a_class_of_the_package_of_the_file_does_not_free_the_wildcard() {
    // The compiler does not look in the package of the file: `Third` is
    // `lib.util.Third` here, and the file must not turn it into `app.x.Third`.
    let project = Project::with_unlisted_classes();
    project.write("src/app/x/Third.cls", "CLASS app.x.Third:\nEND CLASS.\n");
    let text = "USING lib.util.*.\n\nCLASS app.x.Foo:\n  DEFINE PRIVATE VARIABLE t AS Third NO-UNDO.\nEND CLASS.\n";
    let (after, out) = project.organize_at("src/app/x/Foo.cls", text);
    assert_eq!(after, text);
    assert!(out.stderr.contains("`third`"), "{}", out.stderr);
}

#[test]
fn a_class_that_only_the_unnamed_package_or_progress_lang_lists_does_not_free_the_wildcard() {
    // A wildcard comes before both, so r-code `lib.util.Root` or
    // `lib.util.Error` would win over `Root.cls` and `Progress.Lang.Error`.
    let project = Project::with_unlisted_classes();
    project.write("src/Root.cls", "CLASS Root:\nEND CLASS.\n");
    for body in [
        "DEFINE VARIABLE r AS Root NO-UNDO.\n",
        "DEFINE VARIABLE e AS Error NO-UNDO.\n",
        "DEFINE VARIABLE o AS Object NO-UNDO.\n",
    ] {
        let text = format!("USING lib.util.*.\n\n{body}");
        let (after, out) = project.organize(&text);
        assert_eq!(after, text, "{body}");
        assert!(
            out.stderr.contains("kept `USING lib.util.*`"),
            "{body}: {}",
            out.stderr
        );
    }
}

#[test]
fn an_explicit_import_frees_a_wildcard_before_it_and_after_it() {
    // The compiler gives an explicit import the name whatever the order.
    let project = Project::with_unlisted_classes();
    let body = "DEFINE VARIABLE h AS Helper NO-UNDO.\n";
    for text in [
        format!("USING lib.util.*.\nUSING app.util.Helper.\n\n{body}"),
        format!("USING app.util.Helper.\nUSING lib.util.*.\n\n{body}"),
    ] {
        let (after, _) = project.organize(&text);
        assert_eq!(after, format!("USING app.util.Helper.\n\n{body}"), "{text}");
    }
}

#[test]
fn no_using_is_added_for_a_name_that_a_kept_wildcard_may_supply() {
    // `Third` may be r-code in `lib.util`, and an explicit import of
    // `other.Third` would take the name from it.
    let project = Project::with_unlisted_classes();
    project.write("src/other/Third.cls", "CLASS other.Third:\nEND CLASS.\n");
    let text = "USING lib.util.*.\n\nDEFINE VARIABLE t AS Progress.Lang.Object NO-UNDO.\nt = NEW Third().\n";
    let (after, out) = project.organize(text);
    assert_eq!(after, text);
    assert!(
        out.stderr
            .contains("no USING added for `Third`: the wildcard `lib.util.*` may supply it"),
        "{}",
        out.stderr
    );
    // With no wildcard the same file gets the import.
    let (after, _) = project.organize("t = NEW Third().\n");
    assert!(after.starts_with("USING other.Third.\n"), "{after}");
}

#[test]
fn a_macro_defined_in_a_branch_that_is_not_taken_keeps_a_wildcard() {
    // With another `OPSYS`, `{&CLS}` is `Third`, a class only the wildcard has.
    let project = Project::with_unlisted_classes();
    let file = |define: &str| {
        format!(
            "USING lib.util.*.\n&IF \"{{&OPSYS}}\" = \"NOPE\" &THEN\n{define}\n&ELSE\n&GLOBAL-DEFINE CLS Progress.Lang.Object\n&ENDIF\nMESSAGE {{&CLS}}:GetClass().\n"
        )
    };
    for define in ["&GLOBAL-DEFINE CLS Third", "&SCOPED-DEFINE CLS Third"] {
        let text = file(define);
        let (after, out) = project.organize(&text);
        assert_eq!(after, text, "{define}");
        assert!(
            out.stderr
                .contains("a branch that is not taken defines a macro"),
            "{define}: {}",
            out.stderr
        );
    }
    // A branch that defines nothing leaves the wildcard unneeded.
    let (after, _) = project.organize(&file("MESSAGE \"x\"."));
    assert!(!after.contains("lib.util"), "{after}");
}

#[test]
fn a_declared_name_hides_a_class_only_where_it_is_visible() {
    let project = Project::with_unlisted_classes();
    let routine = "PROCEDURE p:\n  DEFINE INPUT PARAMETER Logger AS CHARACTER NO-UNDO.\n";
    for text in [
        // The parameter belongs to `p`; the main block means the class.
        format!("USING lib.util.*.\n\n{routine}END.\n\nLogger:Info(\"x\").\n"),
        format!("USING lib.util.*.\n\n{routine}END PROCEDURE.\n\nLogger:Info(\"x\").\n"),
        // Another routine.
        format!("USING lib.util.*.\n\n{routine}END.\nPROCEDURE q:\n  Logger:Info(\"x\").\nEND.\n"),
        // The variable of a trigger block belongs to the trigger.
        "USING lib.util.*.\n\nON CHOOSE OF b DO:\n  DEFINE VARIABLE Logger AS CHARACTER NO-UNDO.\nEND.\nLogger:Info(\"x\").\n".to_string(),
        // A `CATCH` name and a temp-table field.
        "USING lib.util.*.\n\nCATCH Logger AS Progress.Lang.Error:\nEND CATCH.\nLogger:Info(\"x\").\n".to_string(),
        "USING lib.util.*.\n\nDEFINE TEMP-TABLE tt FIELD Logger AS CHARACTER.\nLogger:Info(\"x\").\n".to_string(),
    ] {
        let (after, out) = project.organize(&text);
        assert_eq!(after, text, "{text}");
        assert!(out.stderr.contains("`logger`"), "{text}: {}", out.stderr);
    }
    // In its own routine, and at the top of the file, the variable hides it.
    for text in [
        "USING lib.util.*.\n\nON CHOOSE OF b DO:\n  DEFINE VARIABLE Logger AS HANDLE NO-UNDO.\n  Logger:Info(\"x\").\nEND.\n"
            .to_string(),
        format!("USING lib.util.*.\n\n{routine}  Logger:Info(\"x\").\nEND.\n"),
        "USING lib.util.*.\n\nDEFINE VARIABLE Logger AS HANDLE NO-UNDO.\nLogger:Info(\"x\").\n"
            .to_string(),
    ] {
        let (after, _) = project.organize(&text);
        assert!(!after.contains("lib.util"), "{after}");
    }
}
