//! `oxabl fix --organize-usings` (`docs/design/code-actions.md`, "Organize
//! USINGs"): the order, the removal of a `USING` that nothing uses, the addition
//! of one that a `NEW` needs, and each case that keeps a `USING` for a doubt.
//! Synthetic ABL only.

#![cfg(unix)]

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
        self.write("main.p", text);
        let out = self.fix(&["--organize-usings", "main.p"]);
        assert_eq!(out.exit, Some(0), "{}", out.stderr);
        (self.read("main.p"), out)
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
fn a_cast_to_a_plain_name_does_not_keep_anything() {
    let text = "USING app.util.Helper.\n\no = CAST(x, Order).\n";
    let (after, _) = organized(text);
    assert_eq!(after, "o = CAST(x, Order).\n");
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
