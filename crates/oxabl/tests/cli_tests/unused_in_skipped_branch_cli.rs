//! LINT0002 and LINT0006 stay silent for a variable that an `&IF` branch the
//! preprocessor did not take reads: another compile of the file can take that
//! branch. Through `oxabl check --json`. Synthetic ABL only.

use crate::project;

use project::{Project, rows};
use serde_json::Value;

const CONF: &str =
    "[workspace]\nname = \"branches\"\n\n[workspace.sources]\ninclude_paths = [\"src\"]\n";

/// The names that the findings of `code` report, sorted.
fn names(report: &Value, code: &str) -> Vec<String> {
    let mut found: Vec<String> = rows(report, code)
        .iter()
        .map(|row| {
            let message = row["message"].as_str().unwrap();
            let start = message.find('`').unwrap() + 1;
            let end = start + message[start..].find('`').unwrap();
            format!("{} {}", row["path"].as_str().unwrap(), &message[start..end])
        })
        .collect();
    found.sort();
    found
}

/// A class that another class includes with a name defined, which takes a
/// branch that the class's own compile skips.
const VARIANT: &str = "&IF DEFINED(fullName) = 0 &THEN\n\
    &GLOBAL-DEFINE fullName Variant\n\
    &ENDIF\n\
    CLASS {&fullName}:\n\
    \x20   METHOD PUBLIC VOID listItems(INPUT piOrder AS INTEGER):\n\
    \x20       DEFINE VARIABLE cWebNote AS CHARACTER NO-UNDO.\n\
    \x20       DEFINE VARIABLE iStray AS INTEGER NO-UNDO.\n\
    &IF DEFINED(webMode) &THEN\n\
    \x20       cWebNote = STRING(piOrder).\n\
    \x20       MESSAGE cWebNote iStrayer.\n\
    &ELSE\n\
    \x20       MESSAGE piOrder.\n\
    &ENDIF\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

const WEB_VARIANT: &str = "&GLOBAL-DEFINE fullName WebVariant\n{Variant.cls &webMode = \"yes\"}\n";

#[test]
fn a_variable_that_only_an_includer_s_branch_reads_is_not_reported_unused() {
    let project = Project::new(CONF);
    project.write("src/Variant.cls", VARIANT);
    project.write("src/WebVariant.cls", WEB_VARIANT);
    let report = project.report(&["src"]);
    // `iStray` is unused in every compile: the skipped branch names
    // `iStrayer`, which is another word. A finding in an include is not
    // reported without `--include-findings`.
    assert_eq!(
        names(&report, "LINT0002"),
        ["src/Variant.cls iStray"],
        "{report}"
    );
    assert_eq!(names(&report, "LINT0006"), Vec::<String>::new(), "{report}");
}

#[test]
fn a_value_that_only_a_skipped_branch_reads_is_not_reported_as_never_read() {
    let project = Project::new(CONF);
    project.write(
        "src/main.p",
        "DEFINE VARIABLE cNote AS CHARACTER NO-UNDO.\n\
         DEFINE VARIABLE cDead AS CHARACTER NO-UNDO.\n\
         cNote = \"x\".\n\
         cDead = \"y\".\n\
         &IF DEFINED(DEBUG) &THEN\n\
         MESSAGE cnote.\n\
         &ENDIF\n",
    );
    let report = project.report(&["src"]);
    assert_eq!(names(&report, "LINT0006"), ["src/main.p cDead"], "{report}");
    assert_eq!(names(&report, "LINT0002"), Vec::<String>::new(), "{report}");
}

#[test]
fn a_skipped_branch_in_an_include_counts_too() {
    let project = Project::new(CONF);
    project.write(
        "src/debug.i",
        "&IF DEFINED(DEBUG) &THEN\nMESSAGE iTrace.\n&ENDIF\n",
    );
    project.write(
        "src/main.p",
        "DEFINE VARIABLE iTrace AS INTEGER NO-UNDO.\n\
         DEFINE VARIABLE iOther AS INTEGER NO-UNDO.\n\
         {debug.i}\n",
    );
    let report = project.report(&["src/main.p"]);
    assert_eq!(
        names(&report, "LINT0002"),
        ["src/main.p iOther"],
        "{report}"
    );
}
