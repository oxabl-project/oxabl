//! `oxabl check` over `.df` files: the rules of `docs/design/schema-rules.md`
//! run on the configured `.df` files under the path, and on a `.df` that a person
//! names. An unconfigured `.df` that a walk meets is never read.
//!
//! The workspace has `db/a.df`, which has a reserved table name, and `db/b.df`,
//! a delta of it that is clean. Every fixture is synthetic.

use std::fs;
use std::path::Path;
use std::process::Command;

use tempfile::TempDir;

const CONFIG: &str = "[workspace]\nname = \"p\"\n\n\
                      [workspace.schema]\nfiles = [\"db/a.df\", \"db/b.df\"]\n";

const A_DF: &str = "ADD TABLE \"for\"\n  AREA \"Schema Area\"\n\n\
                    ADD FIELD \"n\" OF \"for\" AS integer\n  FORMAT \">>9\"\n  \
                    INITIAL \"0\"\n  POSITION 2\n  ORDER 10\n\n.\n";

const B_DF: &str = "UPDATE FIELD \"n\" OF \"for\"\n  LABEL \"Number\"\n\n.\n";

fn write(path: &Path, contents: &str) {
    if let Some(parent) = path.parent() {
        fs::create_dir_all(parent).unwrap();
    }
    fs::write(path, contents).unwrap();
}

fn workspace_with(config: &str, a: &str, b: &str) -> TempDir {
    let dir = TempDir::new().unwrap();
    let root = dir.path();
    write(&root.join("oxabl.toml"), config);
    write(&root.join("db/a.df"), a);
    write(&root.join("db/b.df"), b);
    write(&root.join("src/x.p"), "MESSAGE \"x\".\n");
    dir
}

fn workspace() -> TempDir {
    workspace_with(CONFIG, A_DF, B_DF)
}

struct Run {
    code: Option<i32>,
    stdout: String,
    stderr: String,
}

fn check(dir: &Path, args: &[&str]) -> Run {
    let output = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .current_dir(dir)
        .arg("check")
        .arg("--no-format")
        .args(args)
        .output()
        .unwrap();
    Run {
        code: output.status.code(),
        stdout: String::from_utf8_lossy(&output.stdout).into_owned(),
        stderr: String::from_utf8_lossy(&output.stderr).into_owned(),
    }
}

fn rows(run: &Run) -> Vec<serde_json::Value> {
    let report: serde_json::Value = serde_json::from_str(&run.stdout)
        .unwrap_or_else(|e| panic!("{e}\nstdout:\n{}\nstderr:\n{}", run.stdout, run.stderr));
    report["diagnostics"].as_array().unwrap().clone()
}

fn codes(run: &Run) -> Vec<String> {
    rows(run)
        .iter()
        .map(|row| row["code"].as_str().unwrap().to_string())
        .collect()
}

#[test]
fn a_directory_check_reports_the_findings_of_its_configured_df_files() {
    let dir = workspace();
    let run = check(dir.path(), &["."]);
    assert_eq!(run.code, Some(1), "stdout:\n{}", run.stdout);
    assert!(
        run.stdout.contains("db/a.df:1:11: error[DF001]"),
        "stdout:\n{}",
        run.stdout
    );
    assert!(
        !run.stdout.contains("db/b.df"),
        "the delta is clean:\n{}",
        run.stdout
    );
}

#[test]
fn the_json_report_has_the_df_path_and_code() {
    let dir = workspace();
    let run = check(dir.path(), &[".", "--json"]);
    assert_eq!(run.code, Some(1), "stderr:\n{}", run.stderr);
    let found = rows(&run);
    assert_eq!(found.len(), 1, "{found:?}");
    let row = &found[0];
    assert!(row["path"].as_str().unwrap().ends_with("db/a.df"), "{row}");
    assert_eq!(row["code"], "DF001");
    assert_eq!(row["severity"], "error");
    assert_eq!(row["source"], "lint");
    assert_eq!(row["start"]["line"], 1);
    assert_eq!(row["start"]["column"], 11);
    assert!(row["help"].as_str().unwrap().contains("OpenEdge"));
    let report: serde_json::Value = serde_json::from_str(&run.stdout).unwrap();
    assert_eq!(report["files_checked"], 3, "x.p, a.df and b.df");
}

#[test]
fn a_check_of_a_directory_without_the_df_files_reads_none_of_them() {
    let dir = workspace();
    let run = check(dir.path(), &["src"]);
    assert_eq!(run.code, Some(0), "stdout:\n{}", run.stdout);
    assert!(!run.stdout.contains("DF001"), "stdout:\n{}", run.stdout);
    assert!(
        run.stdout.contains("checked 1 file"),
        "stdout:\n{}",
        run.stdout
    );
}

#[test]
fn a_named_df_is_linted_and_never_parsed_as_abl() {
    let dir = workspace();
    let run = check(dir.path(), &["db/a.df", "--json"]);
    assert_eq!(run.code, Some(1), "stderr:\n{}", run.stderr);
    assert_eq!(codes(&run), ["DF001"], "no PARSE001 from reading it as ABL");
}

#[test]
fn a_named_df_that_no_configuration_names_is_linted_alone() {
    let dir = workspace();
    write(&dir.path().join("loose.df"), "ADD TABLE \"each\"\n\n.\n");
    let run = check(dir.path(), &["loose.df", "--json"]);
    assert_eq!(run.code, Some(1), "stderr:\n{}", run.stderr);
    assert_eq!(codes(&run), ["DF001"]);
    assert!(
        rows(&run)[0]["path"]
            .as_str()
            .unwrap()
            .ends_with("loose.df")
    );
}

#[test]
fn a_df_that_the_walk_meets_and_nothing_configures_is_not_read() {
    let config = format!("{CONFIG}\n[workspace.sources]\nroot_extensions = [\"p\", \"df\"]\n");
    let dir = workspace_with(&config, A_DF, B_DF);
    write(
        &dir.path().join("src/old-dump.df"),
        "ADD TABLE \"each\"\n\n.\n",
    );
    let run = check(dir.path(), &[".", "--json"]);
    let found = rows(&run);
    assert_eq!(found.len(), 1, "only a.df: {found:?}");
    assert!(found[0]["path"].as_str().unwrap().ends_with("db/a.df"));
}

#[test]
fn a_df_file_that_a_source_exclude_covers_is_not_linted() {
    let config = format!("{CONFIG}\n[workspace.sources]\nexclude = [\"db/a.df\"]\n");
    let dir = workspace_with(&config, A_DF, B_DF);
    let run = check(dir.path(), &["."]);
    assert_eq!(run.code, Some(0), "stdout:\n{}", run.stdout);
}

#[test]
fn a_rule_can_be_turned_off() {
    let config = format!("{CONFIG}\n[workspace.lint]\nDF001 = \"off\"\n");
    let dir = workspace_with(&config, A_DF, B_DF);
    let run = check(dir.path(), &["."]);
    assert_eq!(run.code, Some(0), "stdout:\n{}", run.stdout);
    assert!(!run.stdout.contains("DF001"));
}

#[test]
fn the_schema_group_is_a_known_group() {
    let config = format!("{CONFIG}\n[workspace.lint]\nenable = [\"schema\"]\n");
    let dir = workspace_with(&config, A_DF, B_DF);
    let run = check(dir.path(), &["."]);
    assert!(
        !run.stderr.contains("unknown"),
        "no warning about the group:\n{}",
        run.stderr
    );
    assert!(run.stdout.contains("DF001"));
}

#[test]
fn a_directory_of_only_a_configured_df_is_checked_and_not_refused() {
    let dir = workspace();
    let run = check(dir.path(), &["db"]);
    assert_eq!(run.code, Some(1), "stderr:\n{}", run.stderr);
    assert!(
        !run.stderr.contains("no ABL files found"),
        "stderr:\n{}",
        run.stderr
    );
    assert!(
        run.stdout.contains("db/a.df:1:11: error[DF001]"),
        "{}",
        run.stdout
    );
}

#[test]
fn a_directory_with_nothing_to_check_is_still_refused() {
    let dir = workspace();
    write(&dir.path().join("empty/readme.txt"), "x\n");
    let run = check(dir.path(), &["empty"]);
    assert_eq!(run.code, Some(2), "stdout:\n{}", run.stdout);
    assert!(run.stderr.contains("no ABL files found"), "{}", run.stderr);
}

#[test]
fn the_baseline_holds_the_df_findings() {
    let dir = workspace();
    let update = check(
        dir.path(),
        &[".", "--baseline", "b.json", "--update-baseline"],
    );
    assert_eq!(update.code, Some(0), "stderr:\n{}", update.stderr);
    assert!(
        update
            .stderr
            .contains("baseline: updated b.json (1 added, 0 removed)"),
        "{}",
        update.stderr
    );
    let again = check(dir.path(), &[".", "--baseline", "b.json"]);
    assert_eq!(again.code, Some(0), "stdout:\n{}", again.stdout);
    assert!(!again.stdout.contains("DF001"));
    assert!(
        again
            .stderr
            .contains("baseline: 0 new, 1 baselined, 0 stale"),
        "{}",
        again.stderr
    );
}

#[test]
fn no_lint_and_diagnostics_off_skip_the_df_rules() {
    let dir = workspace();
    let run = check(dir.path(), &[".", "--no-lint"]);
    assert_eq!(run.code, Some(0), "stdout:\n{}", run.stdout);
    let config = format!("{CONFIG}\n[workspace.features]\ndiagnostics = false\n");
    let off = workspace_with(&config, A_DF, B_DF);
    // The format channel stays on: a run with both channels off is a usage error.
    let output = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .current_dir(off.path())
        .args(["check", "."])
        .output()
        .unwrap();
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(!stdout.contains("DF001"), "stdout:\n{stdout}");
    assert_eq!(output.status.code(), Some(0), "stdout:\n{stdout}");
}

#[test]
fn the_loader_codes_stay_configuration_warnings_and_are_not_rows() {
    let dir = workspace_with(CONFIG, A_DF, "DROP TABLE \"nosuch\"\n");
    let run = check(dir.path(), &[".", "--json"]);
    assert!(
        run.stderr.contains("[SCHEMA0020]"),
        "stderr:\n{}",
        run.stderr
    );
    assert_eq!(codes(&run), ["DF001"]);
}

/// A table `t` with an integer field `n` that starts at `initial`.
fn integer_field(initial: &str) -> String {
    format!(
        "ADD TABLE \"t\"\n  AREA \"Schema Area\"\n\n\
         ADD FIELD \"n\" OF \"t\" AS integer\n  FORMAT \">>9\"\n  INITIAL {initial}\n  \
         POSITION 2\n  ORDER 10\n\n.\n"
    )
}

#[test]
fn an_initial_value_that_does_not_fit_the_type_is_reported_at_the_value() {
    let dir = workspace_with(
        CONFIG,
        &integer_field("\"abc\""),
        B_DF.replace("for", "t").as_str(),
    );
    let run = check(dir.path(), &["."]);
    assert_eq!(run.code, Some(1), "stdout:\n{}", run.stdout);
    assert!(
        run.stdout.contains("db/a.df:6:11: error[DF002]"),
        "stdout:\n{}",
        run.stdout
    );
    let json = check(dir.path(), &[".", "--json"]);
    let found = rows(&json);
    assert_eq!(found.len(), 1, "{found:?}");
    assert_eq!(found[0]["code"], "DF002");
    assert!(found[0]["path"].as_str().unwrap().ends_with("db/a.df"));
    assert!(
        found[0]["help"]
            .as_str()
            .unwrap()
            .contains("Invalid Initial value")
    );
}

#[test]
fn a_value_that_openedge_loads_is_not_reported() {
    for initial in ["\"0\"", "\"1,000\"", "\" 5\"", "\"\"", "\"?\"", "?"] {
        let dir = workspace_with(
            CONFIG,
            &integer_field(initial),
            B_DF.replace("for", "t").as_str(),
        );
        let run = check(dir.path(), &["."]);
        assert_eq!(run.code, Some(0), "{initial}:\n{}", run.stdout);
    }
}

#[test]
fn a_delta_that_sets_a_bad_value_is_reported_in_the_delta() {
    let delta = "UPDATE FIELD \"n\" OF \"t\"\n  INITIAL \"abc\"\n\n.\n";
    let dir = workspace_with(CONFIG, &integer_field("\"0\""), delta);
    let run = check(dir.path(), &["."]);
    assert_eq!(run.code, Some(1), "stdout:\n{}", run.stdout);
    assert!(
        run.stdout.contains("db/b.df:2:11: error[DF002]"),
        "stdout:\n{}",
        run.stdout
    );
    assert!(!run.stdout.contains("db/a.df"), "{}", run.stdout);
}

#[test]
fn the_rule_can_be_turned_off_by_name() {
    let config = format!("{CONFIG}\n[workspace.lint]\ninitial-type-mismatch = \"off\"\n");
    let dir = workspace_with(&config, &integer_field("\"abc\""), "\n");
    let run = check(dir.path(), &["."]);
    assert_eq!(run.code, Some(0), "stdout:\n{}", run.stdout);
}

/// A table `t` whose `CREATE` trigger runs `procedure`, with a unique index so that only the trigger rule can report.
fn trigger_table(procedure: &str) -> String {
    format!(
        "ADD TABLE \"t\"\n  AREA \"Schema Area\"\n  \
         TABLE-TRIGGER \"CREATE\" NO-OVERRIDE PROCEDURE \"{procedure}\" CRC \"?\"\n\n\
         ADD FIELD \"k\" OF \"t\" AS integer\n  POSITION 2\n  ORDER 10\n\n\
         ADD INDEX \"k\" ON \"t\"\n  AREA \"Schema Area\"\n  UNIQUE\n  PRIMARY\n  \
         INDEX-FIELD \"k\" ASCENDING\n\n.\n"
    )
}

const TRIGGER_CONFIG: &str = "[workspace]\nname = \"p\"\n\n\
                              [workspace.sources]\ninclude_paths = [\"src\"]\n\n\
                              [workspace.schema]\nfiles = [\"db/a.df\", \"db/b.df\"]\n\n\
                              [workspace.lint]\nenable = [\"schema\"]\n";

#[test]
fn a_trigger_procedure_on_no_include_path_is_reported_unless_its_source_or_rcode_is_there() {
    let missing = workspace_with(TRIGGER_CONFIG, &trigger_table("trg/crt.p"), "\n");
    let run = check(missing.path(), &[".", "--json"]);
    assert_eq!(codes(&run), ["DF006"], "{}", run.stdout);
    let on_path = workspace_with(TRIGGER_CONFIG, &trigger_table("trg/crt.p"), "\n");
    write(&on_path.path().join("src/trg/crt.p"), "MESSAGE \"x\".\n");
    assert!(codes(&check(on_path.path(), &[".", "--json"])).is_empty());
    // The source was compiled and removed: the r-code is enough.
    let rcode = workspace_with(TRIGGER_CONFIG, &trigger_table("trg/crt.p"), "\n");
    write(&rcode.path().join("src/trg/crt.r"), "");
    assert!(codes(&check(rcode.path(), &[".", "--json"])).is_empty());
    // The schema group is off by default.
    let off = workspace_with(CONFIG, &trigger_table("trg/crt.p"), "\n");
    assert!(codes(&check(off.path(), &[".", "--json"])).is_empty());
}

/// A table `t` with an integer field `n` whose validation expression is `valexp`.
fn valexp_field(valexp: &str) -> String {
    format!(
        "ADD TABLE \"t\"\n  AREA \"Schema Area\"\n\n\
         ADD FIELD \"n\" OF \"t\" AS integer\n  FORMAT \">>9\"\n  \
         VALEXP \"{valexp}\"\n  VALMSG \"Bad\"\n  POSITION 2\n  ORDER 10\n\n.\n"
    )
}

#[test]
fn a_valexp_that_is_not_valid_abl_is_reported_at_the_problem() {
    let dir = workspace_with(CONFIG, &valexp_field("nosuch > 0"), "\n");
    let run = check(dir.path(), &["."]);
    assert_eq!(run.code, Some(1), "stdout:\n{}", run.stdout);
    assert!(
        run.stdout.contains("db/a.df:6:11: error[DF011]"),
        "stdout:\n{}",
        run.stdout
    );
    let syntax = workspace_with(CONFIG, &valexp_field("n >"), "\n");
    let json = check(syntax.path(), &[".", "--json"]);
    assert_eq!(codes(&json), ["DF011"], "{}", json.stdout);
}

#[test]
fn a_valexp_that_is_valid_abl_is_not_reported() {
    for valexp in ["n > 0", "t.n > 0 and abs(n) < 100", "n <> 0 or n = ?"] {
        let dir = workspace_with(CONFIG, &valexp_field(valexp), "\n");
        let run = check(dir.path(), &[".", "--json"]);
        assert!(codes(&run).is_empty(), "{valexp}:\n{}", run.stdout);
    }
}

#[test]
fn a_bad_table_valexp_is_not_reported() {
    let text = "ADD TABLE \"t\"\n  AREA \"Schema Area\"\n  VALEXP \"nosuch > 0\"\n\n.\n";
    let dir = workspace_with(CONFIG, text, "\n");
    assert!(codes(&check(dir.path(), &[".", "--json"])).is_empty());
}

#[test]
fn the_valexp_of_a_real_schema_gives_no_finding() {
    let sample = Path::new(env!("CARGO_MANIFEST_DIR")).join("../oxabl_schema/fixtures/sp2k.df");
    let text = fs::read_to_string(sample).unwrap();
    assert!(text.contains("VALEXP"));
    let dir = workspace_with(CONFIG, &text, "\n");
    let run = check(dir.path(), &[".", "--json"]);
    assert!(
        !codes(&run).contains(&"DF011".to_string()),
        "stdout:\n{}",
        run.stdout
    );
}
