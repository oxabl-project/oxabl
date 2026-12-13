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

// The rules of `docs/design/integrity-rules.md` read ABL, and need the schema.

/// A table `t` with a mandatory field that starts at `?`.
const INTEGRITY_DF: &str = "ADD TABLE \"t\"\n  AREA \"Schema Area\"\n\n\
                            ADD FIELD \"f\" OF \"t\" AS character\n  INITIAL ?\n  MANDATORY\n  \
                            POSITION 2\n  ORDER 10\n\n\
                            ADD FIELD \"g\" OF \"t\" AS integer\n  INITIAL \"0\"\n  \
                            POSITION 3\n  ORDER 20\n\n.\n";

fn lint_config(enable: &str) -> String {
    format!(
        "[workspace]\nname = \"p\"\n\n[workspace.schema]\nfiles = [\"db/a.df\"]\n\n\
         [workspace.lint]\nenable = {enable}\n"
    )
}

/// An ABL workspace with the schema `db/a.df` and the given files.
fn abl_workspace(config: &str, df: &str, files: &[(&str, &str)]) -> TempDir {
    let dir = TempDir::new().unwrap();
    let root = dir.path();
    write(&root.join("oxabl.toml"), config);
    write(&root.join("db/a.df"), df);
    for (path, contents) in files {
        write(&root.join(path), contents);
    }
    dir
}

fn rows_of(run: &Run, code: &str) -> Vec<serde_json::Value> {
    rows(run)
        .into_iter()
        .filter(|row| row["code"] == code)
        .collect()
}

#[test]
fn ig001_is_reported_at_the_create_when_its_group_is_on() {
    let program = "DO TRANSACTION:\n    CREATE t.\n    t.g = 1.\nEND.\n";
    let dir = abl_workspace(
        &lint_config("[\"strict.integrity\", \"style\"]"),
        INTEGRITY_DF,
        &[("src/x.p", program)],
    );
    let run = check(dir.path(), &[".", "--json"]);
    let found = rows_of(&run, "IG001");
    assert_eq!(
        found.len(),
        1,
        "stdout:\n{}\nstderr:\n{}",
        run.stdout,
        run.stderr
    );
    let row = &found[0];
    assert!(row["path"].as_str().unwrap().ends_with("src/x.p"), "{row}");
    assert_eq!(row["severity"], "warning");
    assert_eq!(row["start"]["line"], 2);
    assert!(row["message"].as_str().unwrap().contains("`t.f`"), "{row}");
}

#[test]
fn the_strict_group_turns_on_the_integrity_rules() {
    let program = "DO TRANSACTION:\n    CREATE t.\n    t.g = 1.\nEND.\n";
    let dir = abl_workspace(
        &lint_config("[\"strict\"]"),
        INTEGRITY_DF,
        &[("src/x.p", program)],
    );
    let run = check(dir.path(), &[".", "--json"]);
    assert_eq!(rows_of(&run, "IG001").len(), 1, "{}", run.stdout);
}

#[test]
fn the_integrity_rules_are_off_by_default() {
    let program = "DO TRANSACTION:\n    CREATE t.\n    t.g = 1.\nEND.\n";
    let dir = abl_workspace(
        "[workspace]\nname = \"p\"\n\n[workspace.schema]\nfiles = [\"db/a.df\"]\n",
        INTEGRITY_DF,
        &[("src/x.p", program)],
    );
    let run = check(dir.path(), &[".", "--json"]);
    assert!(rows_of(&run, "IG001").is_empty(), "{}", run.stdout);
}

#[test]
fn ig001_is_silent_for_an_assigned_field_and_for_a_call() {
    let program = "DO TRANSACTION:\n    CREATE t.\n    t.f = \"x\".\nEND.\n\
                   DO TRANSACTION:\n    CREATE t.\n    RUN other.p.\nEND.\n";
    let dir = abl_workspace(
        &lint_config("[\"strict.integrity\"]"),
        INTEGRITY_DF,
        &[("src/x.p", program)],
    );
    let run = check(dir.path(), &[".", "--json"]);
    assert!(rows_of(&run, "IG001").is_empty(), "{}", run.stdout);
}

/// A table `u` whose unique key starts at `0`, and a table `v` whose key
/// starts at `?`.
const KEY_DF: &str = "ADD TABLE \"u\"\n  AREA \"Schema Area\"\n\n\
                      ADD FIELD \"k\" OF \"u\" AS integer\n  INITIAL \"0\"\n  \
                      POSITION 2\n  ORDER 10\n\n\
                      ADD FIELD \"n\" OF \"u\" AS integer\n  INITIAL \"0\"\n  \
                      POSITION 3\n  ORDER 20\n\n\
                      ADD INDEX \"uk\" ON \"u\"\n  AREA \"Schema Area\"\n  UNIQUE\n  PRIMARY\n  \
                      INDEX-FIELD \"k\" ASCENDING\n\n\
                      ADD TABLE \"v\"\n  AREA \"Schema Area\"\n\n\
                      ADD FIELD \"k\" OF \"v\" AS integer\n  INITIAL ?\n  \
                      POSITION 2\n  ORDER 10\n\n\
                      ADD INDEX \"vk\" ON \"v\"\n  AREA \"Schema Area\"\n  UNIQUE\n  PRIMARY\n  \
                      INDEX-FIELD \"k\" ASCENDING\n\n.\n";

#[test]
fn ig002_is_reported_for_a_key_left_at_its_initial_value_and_not_for_one_at_unknown() {
    let program = "REPEAT TRANSACTION:\n    CREATE u.\n    u.n = 1.\n    LEAVE.\nEND.\n\
                   REPEAT TRANSACTION:\n    CREATE v.\n    LEAVE.\nEND.\n";
    let dir = abl_workspace(
        &lint_config("[\"strict.integrity\"]"),
        KEY_DF,
        &[("src/x.p", program)],
    );
    let run = check(dir.path(), &[".", "--json"]);
    let found = rows_of(&run, "IG002");
    assert_eq!(
        found.len(),
        1,
        "stdout:\n{}\nstderr:\n{}",
        run.stdout,
        run.stderr
    );
    assert_eq!(found[0]["start"]["line"], 2);
    assert!(found[0]["message"].as_str().unwrap().contains("`uk` (`k`)"));
}

/// A table `v` with a validation on `f`.
const VALEXP_DF: &str = "ADD TABLE \"v\"\n  AREA \"Schema Area\"\n\n\
                         ADD FIELD \"f\" OF \"v\" AS integer\n  INITIAL \"0\"\n  \
                         VALEXP \"f > 0\"\n  VALMSG \"f must be positive\"\n  \
                         POSITION 2\n  ORDER 10\n\n\
                         ADD FIELD \"g\" OF \"v\" AS integer\n  INITIAL \"0\"\n  \
                         POSITION 3\n  ORDER 20\n\n.\n";

#[test]
fn ig003_is_reported_at_an_assignment_and_not_at_set() {
    let program = "FIND FIRST v.\nASSIGN v.f = -1.\nv.g = 1.\nSET v.f.\n";
    let dir = abl_workspace(
        &lint_config("[\"strict.integrity\"]"),
        VALEXP_DF,
        &[("src/x.p", program)],
    );
    let run = check(dir.path(), &[".", "--json"]);
    let found = rows_of(&run, "IG003");
    assert_eq!(
        found.len(),
        1,
        "stdout:\n{}\nstderr:\n{}",
        run.stdout,
        run.stderr
    );
    assert_eq!(found[0]["start"]["line"], 2);
    assert!(found[0]["message"].as_str().unwrap().contains("`f > 0`"));
}

/// A table `customer` with the fields that the style cases abbreviate.
const NAMES_DF: &str = "ADD TABLE \"customer\"\n  AREA \"Schema Area\"\n\n\
                        ADD FIELD \"CustNum\" OF \"customer\" AS integer\n  INITIAL \"0\"\n  \
                        POSITION 2\n  ORDER 10\n\n\
                        ADD FIELD \"CustName\" OF \"customer\" AS character\n  INITIAL \"\"\n  \
                        POSITION 3\n  ORDER 20\n\n\
                        ADD FIELD \"Region\" OF \"customer\" AS character\n  INITIAL \"\"\n  \
                        POSITION 4\n  ORDER 30\n\n.\n";

const NAMES_PROGRAM: &str = "FIND FIRST cust NO-LOCK.\nDISPLAY customer.CustNa.\n";

#[test]
fn st001_is_reported_with_the_style_group_and_not_with_the_strict_group() {
    let dir = abl_workspace(
        &lint_config("[\"strict.integrity\", \"style\"]"),
        NAMES_DF,
        &[("src/x.p", NAMES_PROGRAM)],
    );
    let run = check(dir.path(), &[".", "--json"]);
    let found = rows_of(&run, "ST001");
    assert_eq!(
        found.len(),
        2,
        "stdout:\n{}\nstderr:\n{}",
        run.stdout,
        run.stderr
    );
    let mut at: Vec<_> = found.iter().map(|r| r["start"]["line"].as_u64()).collect();
    at.sort();
    assert_eq!(at, [Some(1), Some(2)]);
    assert_eq!(found[0]["severity"], "warning");

    let strict = abl_workspace(
        &lint_config("[\"strict\"]"),
        NAMES_DF,
        &[("src/x.p", NAMES_PROGRAM)],
    );
    let run = check(strict.path(), &[".", "--json"]);
    assert!(rows_of(&run, "ST001").is_empty(), "{}", run.stdout);
}

#[test]
fn ig001_and_st001_are_both_reported_when_both_groups_are_on() {
    let df = format!("{}\n{}", INTEGRITY_DF.trim_end_matches(".\n"), NAMES_DF);
    let program = "DO TRANSACTION:\n    CREATE t.\n    t.g = 1.\nEND.\nFIND FIRST cust NO-LOCK.\n";
    let dir = abl_workspace(
        &lint_config("[\"strict.integrity\", \"style\"]"),
        &df,
        &[("src/x.p", program)],
    );
    let run = check(dir.path(), &[".", "--json"]);
    assert_eq!(rows_of(&run, "IG001").len(), 1, "{}", run.stdout);
    assert_eq!(rows_of(&run, "ST001").len(), 1, "{}", run.stdout);
}

#[test]
fn check_fix_writes_the_full_names_in_the_root_and_leaves_an_include_alone() {
    let config = format!(
        "{}\n[workspace.sources]\ninclude_paths = [\"src\"]\n",
        lint_config("[\"style\"]")
    );
    let program = "FIND FIRST cust NO-LOCK.\nDISPLAY customer.CustNa.\n{inc.i}\n";
    let include = "DISPLAY customer.Reg.\n";
    let dir = abl_workspace(
        &config,
        NAMES_DF,
        &[("src/x.p", program), ("src/inc.i", include)],
    );
    let run = check(dir.path(), &["--fix", "src/x.p"]);
    assert!(
        run.stderr.is_empty() || !run.stderr.contains("error"),
        "{}",
        run.stderr
    );
    let root = fs::read_to_string(dir.path().join("src/x.p")).unwrap();
    assert_eq!(
        root, "FIND FIRST customer NO-LOCK.\nDISPLAY customer.CustName.\n{inc.i}\n",
        "stdout:\n{}",
        run.stdout
    );
    assert_eq!(
        fs::read_to_string(dir.path().join("src/inc.i")).unwrap(),
        include
    );
    // The include still has its finding, with no fix to write.
    let again = check(dir.path(), &["--json", "src"]);
    let left = rows_of(&again, "ST001");
    assert_eq!(left.len(), 1, "{}", again.stdout);
    assert!(
        left[0]["path"].as_str().unwrap().ends_with("inc.i"),
        "{}",
        left[0]
    );
    assert!(left[0].get("fixes").is_none(), "{}", left[0]);
}

#[test]
fn df012_is_reported_at_the_name_that_the_file_adds() {
    let a = "ADD TABLE \"customer\"\n  AREA \"Schema Area\"\n\n\
             ADD FIELD \"CustName\" OF \"customer\" AS character\n  POSITION 2\n\n.\n";
    let b = "ADD FIELD \"CustNa\" OF \"customer\" AS character\n  POSITION 3\n\n.\n";
    let config = format!("{CONFIG}\n[workspace.lint]\nenable = [\"schema\"]\n");
    let dir = workspace_with(&config, a, b);
    let run = check(dir.path(), &[".", "--json"]);
    let found = rows_of(&run, "DF012");
    assert_eq!(
        found.len(),
        1,
        "stdout:\n{}\nstderr:\n{}",
        run.stdout,
        run.stderr
    );
    let row = &found[0];
    assert!(row["path"].as_str().unwrap().ends_with("db/b.df"), "{row}");
    assert_eq!(row["severity"], "warning");
    assert_eq!(row["start"]["line"], 1);
    assert_eq!(row["start"]["column"], 11);
    assert!(
        row["message"].as_str().unwrap().contains("`CustName`"),
        "{row}"
    );
    // The schema group is off by default, and `strict` does not turn it on.
    for enable in ["", "[workspace.lint]\nenable = [\"strict\"]\n"] {
        let dir = workspace_with(&format!("{CONFIG}\n{enable}"), a, b);
        let run = check(dir.path(), &[".", "--json"]);
        assert!(rows_of(&run, "DF012").is_empty(), "{}", run.stdout);
    }
}
