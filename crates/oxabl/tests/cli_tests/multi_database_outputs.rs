//! The command line outputs of a project with two databases. Each one is there,
//! names a table with its database where the code uses one, and reaches no
//! lookup of one database (the test build panics on one). The fixture is
//! `common/two_databases.rs`.

use std::process::Command;

use serde_json::{Value, json};
use tempfile::TempDir;

use crate::common::fake_avm;
use crate::common::parity::isolated;
use crate::common::two_databases::{DBA, DBB, SOURCES, TwoDatabases};

struct Cli {
    project: TwoDatabases,
    home: TempDir,
}

struct Run {
    code: Option<i32>,
    out: String,
    err: String,
}

impl Cli {
    fn new() -> Cli {
        Cli {
            project: TwoDatabases::new(),
            home: TempDir::new().expect("a temporary directory"),
        }
    }

    fn command(&self, program: &str) -> Command {
        let root = self.project.root();
        let mut command = isolated(program, root, self.home.path());
        command.env("GIT_CEILING_DIRECTORIES", root.parent().expect("a parent"));
        command
    }

    /// `oxabl` with `args`, which exits with `code` and does not panic.
    #[track_caller]
    fn run(&self, code: i32, args: &[&str]) -> Run {
        let output = self
            .command(env!("CARGO_BIN_EXE_oxabl"))
            .args(args)
            .output()
            .expect("oxabl runs");
        let run = Run {
            code: output.status.code(),
            out: String::from_utf8_lossy(&output.stdout).into_owned(),
            err: String::from_utf8_lossy(&output.stderr).into_owned(),
        };
        let all = format!("{}{}", run.out, run.err);
        for sign in ["panicked", "lookup of one database", "internal error"] {
            assert!(!all.contains(sign), "{args:?}: {all}");
        }
        assert_eq!(run.code, Some(code), "{args:?}: {all}");
        run
    }

    fn git(&self, args: &[&str]) {
        let output = self
            .command("git")
            .env("GIT_CONFIG_NOSYSTEM", "1")
            .args(["-c", "user.name=test", "-c", "user.email=test@example.com"])
            .args(["-c", "commit.gpgsign=false"])
            .args(args)
            .output()
            .expect("git runs");
        assert!(
            output.status.success(),
            "git {args:?}: {}",
            String::from_utf8_lossy(&output.stderr)
        );
    }

    /// `build.toml`: the fake AVM as the worker, with databases that differ
    /// from the files in a field of each `acct`, and as the scratch databases.
    fn configure_build(&self) {
        let fake = fake_avm().to_string_lossy().into_owned();
        let quoted = |argv: &[&str]| {
            argv.iter()
                .map(|arg| format!("{arg:?}"))
                .collect::<Vec<_>>()
                .join(", ")
        };
        let workers = quoted(&[&fake, "{program}", "--env", "{root}/env.json"]);
        let create = quoted(&[&fake, "--create-db", "{db}"]);
        let scratch = quoted(&[
            &fake,
            "{program}",
            "--env",
            "{root}/env.json",
            "--db",
            "{db:dba}",
            "--ld",
            "dba",
            "--db",
            "{db:dbb}",
            "--ld",
            "dbb",
        ]);
        self.project.write(
            "build.toml",
            &format!(
                "[build.workers]\ncommand = [{workers}]\ncount = 1\n\
                 env = {{ FAKE_AVM_LOG = \"fake-avm.log\" }}\n\n\
                 [build.scratch]\ncreate = [{create}]\ncommand = [{scratch}]\n"
            ),
        );
        let drifted_dba = DBA.replace("\"cname\"", "\"other\"");
        let drifted_dbb = DBB.replace(
            "\"kb\" OF \"acct\" AS integer",
            "\"kb\" OF \"acct\" AS character",
        );
        assert!(drifted_dba != DBA && drifted_dbb != DBB);
        let env = json!({"databases": [
            {"ldb": "dba", "df": drifted_dba},
            {"ldb": "dbb", "df": drifted_dbb},
        ]});
        self.project.write("env.json", &env.to_string());
    }
}

#[track_caller]
fn names_both(text: &str) {
    assert!(
        text.contains("dba.acct") && text.contains("dbb.acct"),
        "{text}"
    );
}

#[track_caller]
fn contains(text: &str, wanted: &str) {
    assert!(text.contains(wanted), "no {wanted:?} in:\n{text}");
}

/// The class default buffers of two tables of one name.
const CLASS_BUFFERS: &str = r#"CLASS app.Stock:
    METHOD PUBLIC VOID position():
        FIND LAST dba.acct NO-LOCK NO-ERROR.
    END METHOD.
    METHOD PUBLIC VOID moved():
        FOR EACH dba.acct NO-LOCK:
            position().
            MESSAGE dba.acct.ka.
        END.
    END METHOD.
    METHOD PUBLIC VOID unpositioned():
        MESSAGE dbb.acct.ka.
    END METHOD.
    METHOD PUBLIC VOID released():
        FIND FIRST dbb.acct NO-LOCK NO-ERROR.
        RELEASE dbb.acct.
        IF AVAILABLE dbb.acct THEN MESSAGE 1.
    END METHOD.
END CLASS.
"#;

#[test]
fn the_class_buffer_findings_and_the_call_map_name_the_database() {
    let cli = Cli::new();
    cli.project.write("app/Stock.cls", CLASS_BUFFERS);
    let check = cli.run(1, &["check", "--no-format", "app/Stock.cls"]);
    let all = format!("{}{}", check.out, check.err);
    contains(
        &all,
        "`dba.acct` is the class default buffer and `position`",
    );
    contains(&all, "DEFINE BUFFER bacct FOR dba.acct.");
    contains(&all, "`dbb.acct` is read before this method positions it");
    contains(&all, "`dbb.acct` was released");
    let calls = cli.run(0, &["explain", "--calls", "app/Stock.cls"]).out;
    contains(&calls, "buffer dba.acct (dba.acct): position, read");
    contains(&calls, "buffer dbb.acct (dbb.acct): position, read");
}

#[test]
fn the_findings_name_the_databases() {
    let cli = Cli::new();
    for args in [&["check", "--json", "."][..], &["check", "."]] {
        let run = cli.run(1, args);
        names_both(&run.out);
        contains(
            &run.out,
            "`acct` is ambiguous: it is a table of database dba and dbb",
        );
    }
}

#[test]
fn the_effects_reports_name_the_tables_of_each_database() {
    let cli = Cli::new();
    for args in [
        &["effects", "--index-report", "."][..],
        &["effects", "--index-report", "--json", "."],
        &["effects", "--relations", "--json", "."],
    ] {
        names_both(&cli.run(0, args).out);
    }
    let relations = cli.run(0, &["effects", "--relations", "."]).out;
    contains(&relations, "dbb.acct -> dba.acct");
    let one = cli.run(
        0,
        &["effects", "--index-report", "--table", "dba.acct", "."],
    );
    contains(&one.out, "dba.acct: 1 index(es), 3 known search(es)");
    assert!(!one.out.contains("dbb.acct"), "{}", one.out);
    let plain = cli.run(2, &["effects", "--index-report", "--table", "acct", "."]);
    contains(&plain.err, "ask with one of: dba.acct, dbb.acct");
}

#[test]
fn explain_analyze_and_rename_read_both_databases() {
    let cli = Cli::new();
    for source in SOURCES.iter().filter(|name| !name.ends_with(".i")) {
        let json = cli.run(0, &["explain", "--json", source]).out;
        let text = cli.run(0, &["explain", source]).out;
        for out in [json, text] {
            if *source == "src/names.p" {
                contains(&out, "onlya");
                contains(&out, "acct");
            } else {
                names_both(&out);
            }
        }
    }
    names_both(&cli.run(0, &["analyze", "--preprocess", "src/read.p"]).out);

    let renamed = cli.run(0, &["rename", "--check", "src/names.p:3:17", "iTotal"]);
    contains(
        &renamed.err,
        "would rename `iCount` to `iTotal`: 3 place(s)",
    );
    let refused = cli.run(1, &["rename", "--check", "src/names.p:3:17", "acct"]);
    contains(&refused.err, "`acct` is the name of a database table");
}

#[test]
fn the_build_outputs_name_the_databases() {
    let cli = Cli::new();
    cli.configure_build();
    let build = ["build", "--config-overlay", "build.toml"];
    let config = cli.run(0, &[&build[..], &["--print-config", "--json"]].concat());
    contains(&config.out, "schema/later.df");
    for json in [&[][..], &["--json"]] {
        let drift = cli.run(1, &[&build[..], &["--schema-drift"], json].concat());
        contains(&drift.out, "dba.acct");
        contains(&drift.out, "dbb.acct");
    }
    check_delta(&cli);
}

/// A handle of `dba.acct` can move that buffer at any time, so no rule follows
/// it. The buffer of `dbb.acct` has no handle and is still followed.
const HANDLE_OF_A_BUFFER: &str = r#"CLASS app.Held:
    METHOD PUBLIC VOID unpositioned():
        MESSAGE dba.acct.ka.
        MESSAGE dbb.acct.ka.
    END METHOD.
    METHOD PUBLIC VOID position():
        DEFINE VARIABLE h AS HANDLE NO-UNDO.
        FIND FIRST dba.acct NO-LOCK NO-ERROR.
        FIND FIRST dbb.acct NO-LOCK NO-ERROR.
        h = BUFFER dba.acct:HANDLE.
    END METHOD.
END CLASS.
"#;

#[test]
fn a_handle_of_a_qualified_buffer_silences_the_rules_for_that_database() {
    let cli = Cli::new();
    cli.project.write("app/Held.cls", HANDLE_OF_A_BUFFER);
    let check = cli.run(1, &["check", "--no-format", "app/Held.cls"]);
    let all = format!("{}{}", check.out, check.err);
    contains(&all, "`dbb.acct` is read before this method positions it");
    assert!(!all.contains("`dba.acct` is read before"), "{all}");
}

/// The commands and rule groups that no other test of this file runs. Each one
/// runs on a test build, which panics on a lookup of one database.
#[test]
fn unused_clean_and_every_rule_group_read_both_databases() {
    let cli = Cli::new();
    let config = cli.project.read("oxabl.toml");
    let every = config.replace(
        r#"enable = ["style", "strict", "schema"]"#,
        r#"enable = ["style", "strict", "schema", "rename"]"#,
    );
    assert_ne!(every, config);
    cli.project.write("oxabl.toml", &every);
    cli.project.write("app/Stock.cls", CLASS_BUFFERS);
    let check = cli.run(1, &["check", "--no-format", "."]);
    contains(&format!("{}{}", check.out, check.err), "dbb.acct");
    for args in [&["unused"][..], &["unused", "--json"]] {
        contains(&cli.run(0, args).out, "released");
    }
    cli.run(0, &["clean"]);
}

/// The scratch databases are for Unix only.
#[cfg(unix)]
fn check_delta(cli: &Cli) {
    cli.project.write(
        "delta/dbb.df",
        "ADD FIELD \"kc\" OF \"acct\" AS integer\n  FORMAT \"9\"\n  ORDER 30\n",
    );
    let run = cli.run(
        0,
        &[
            "build",
            "--config-overlay",
            "build.toml",
            "--check-delta",
            "delta/dbb.df",
        ],
    );
    contains(&run.out, "4 programs compiled against the delta");
    let log = std::fs::read_to_string(cli.project.path("fake-avm.log")).expect("the fake's log");
    contains(&log, "load dbb");
}

#[cfg(not(unix))]
fn check_delta(_: &Cli) {}

#[test]
fn a_schema_change_reports_the_uses_in_each_database() {
    let cli = Cli::new();
    cli.git(&["init", "--quiet"]);
    cli.git(&["add", "oxabl.toml", "src", "app", "inc", "schema"]);
    cli.git(&["commit", "--quiet", "-m", "base"]);
    let copy = |side: &str| {
        for file in ["dba.df", "dbb.df"] {
            let text = cli.project.read(&format!("schema/{file}"));
            cli.project.write(&format!("diff/{side}/{file}"), &text);
        }
    };
    copy("before");
    cli.project.change_the_schema();
    copy("after");

    let diff = ["db", "diff", "--databases"];
    let folders = ["diff/before", "diff/after"];
    let text = cli.run(1, &[&diff[..], &folders].concat()).out;
    contains(&text, "database dbb:\n~ field acct.kb");
    let json = cli.run(1, &[&diff[..], &["--format", "json"], &folders].concat());
    contains(&json.out, "\"name\":\"dbb\"");
    let df = cli.run(2, &[&diff[..], &["--format", "df"], &folders].concat());
    contains(&df.err, "--databases writes no delta");

    // A table with no uses gives no DF013 and no row, so both count the uses.
    let text = cli.run(1, &["db", "check", "--against", "HEAD"]).out;
    contains(
        &text,
        "`DROP TABLE \"acct\"` drops a table that 10 places of the code use",
    );
    contains(&text, "table dba.acct (dropped): used in 10 places");
    contains(&text, "src/read.p: dbb.acct.kb: the data type changes");

    let json = cli.run(1, &["db", "check", "--against", "HEAD", "--json"]);
    let report: Value = serde_json::from_str(&json.out).expect("JSON");
    let findings = report["findings"].as_array().expect("findings");
    assert!(findings.iter().any(|f| f["code"] == "DF013"), "{report:#}");
    names_both(&json.out);
}
