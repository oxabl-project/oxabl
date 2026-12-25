//! `oxabl db up`, `down` and `list`: throwaway test databases, on the fake AVM.
//!
//! The fake's database is the file `<path>.db`, and a load appends the text of
//! the `.df` file to it, so the file shows what was loaded and in what order.

use std::fs;
use std::os::unix::fs::{PermissionsExt, symlink};
use std::path::{Path, PathBuf};
use std::process::{Child, Command, Stdio};

use serde_json::{Value, json};

use crate::common::{Workspace, fake_avm, run, stderr, stdout, wait};

const BASE: &str = "ADD TABLE \"customer\"\n  AREA \"Schema Area\"\n\nADD FIELD \"Id\" OF \"customer\" AS integer\n\n";
const MORE: &str = "ADD TABLE \"item\"\n  AREA \"Schema Area\"\n\n";
const OTHER: &str = "ADD TABLE \"vendor\"\n  AREA \"Schema Area\"\n\n";
const REFUSED: &str = "ADD TABLE \"broken\"\n  DESCRIPTION \"FAKE-LOAD-ERROR no such area\"\n\n";
const HELD: &str = "ADD TABLE \"slow\"\n  DESCRIPTION \"FAKE-LOAD-HOLD release\"\n\n";

fn quoted(argv: &[String]) -> String {
    argv.iter()
        .map(|arg| format!("{arg:?}"))
        .collect::<Vec<_>>()
        .join(", ")
}

/// A workspace whose scratch databases the fake makes, with the schema files
/// `files` (name and text) in this order.
fn workspace(files: &[(&str, &str)]) -> Workspace {
    build(&[], files, "")
}

/// As [`workspace`], for the databases `databases`; `env` is more variables of
/// `[build.workers].env`.
fn build(databases: &[&str], files: &[(&str, &str)], env: &str) -> Workspace {
    let workspace = Workspace::new(
        &format!("count = 1\nenv = {{ FAKE_AVM_LOG = \"fake-avm.log\"{env} }}\n"),
        &["--env", "{root}/env.json"],
    );
    if !databases.is_empty() {
        workspace.declare_databases(databases);
    }
    workspace.env_file("env.json", &json!({ "databases": [] }));
    let fake = fake_avm().to_string_lossy().into_owned();
    let create = quoted(&[fake.clone(), "--create-db".into(), "{db}".into()]);
    let mut command = vec![
        fake,
        "{program}".into(),
        "--env".into(),
        "{root}/env.json".into(),
    ];
    if databases.len() > 1 {
        for ldb in databases {
            command.extend([
                "--db".to_string(),
                format!("{{db:{ldb}}}"),
                "--ld".to_string(),
                ldb.to_string(),
            ]);
        }
    } else {
        command.extend(["--db".to_string(), "{db}".to_string()]);
    }
    let names: Vec<String> = files
        .iter()
        .map(|(name, text)| {
            workspace.write(&format!("schema/{name}"), text);
            format!("schema/{name}")
        })
        .collect();
    let config = fs::read_to_string(workspace.path("oxabl.toml")).unwrap();
    workspace.write(
        "oxabl.toml",
        &format!(
            "{config}\n[workspace.schema]\nfiles = [{}]\n\n[build.scratch]\ncreate = [{create}]\ncommand = [{}]\n",
            quoted(&names),
            quoted(&command)
        ),
    );
    workspace
}

struct Outcome {
    code: Option<i32>,
    out: String,
    err: String,
}

fn command(workspace: &Workspace, args: &[&str]) -> Command {
    let mut command = Command::new(env!("CARGO_BIN_EXE_oxabl"));
    command.current_dir(workspace.root()).arg("db").args(args);
    command
}

fn outcome(output: std::process::Output) -> Outcome {
    Outcome {
        code: output.status.code(),
        out: stdout(&output),
        err: stderr(&output),
    }
}

fn db(workspace: &Workspace, args: &[&str]) -> Outcome {
    outcome(run(command(workspace, args)))
}

/// Runs a command that must end with `code`.
#[track_caller]
fn expect(workspace: &Workspace, args: &[&str], code: i32) -> Outcome {
    let got = db(workspace, args);
    assert_eq!(got.code, Some(code), "{args:?}\n{}{}", got.out, got.err);
    got
}

fn databases_dir(workspace: &Workspace) -> PathBuf {
    workspace.path(".oxabl/build/db")
}

fn named(workspace: &Workspace, name: &str) -> PathBuf {
    databases_dir(workspace).join(name)
}

fn record(dir: &Path) -> Value {
    serde_json::from_str(&fs::read_to_string(dir.join("oxabl-db.json")).unwrap()).unwrap()
}

fn loaded(dir: &Path, file: &str) -> String {
    fs::read_to_string(dir.join(file)).unwrap()
}

/// The lines of the fake's log that say a load happened.
fn loads(workspace: &Workspace) -> usize {
    fs::read_to_string(workspace.fake_log())
        .unwrap_or_default()
        .lines()
        .filter(|line| {
            line.split_once(' ')
                .is_some_and(|(_, rest)| rest.starts_with("load "))
        })
        .count()
}

fn entries(dir: &Path) -> Vec<String> {
    let mut names: Vec<String> = fs::read_dir(dir)
        .map(|found| {
            found
                .flatten()
                .map(|entry| entry.file_name().to_string_lossy().into_owned())
                .collect()
        })
        .unwrap_or_default();
    names.sort();
    names
}

/// Starts `db up` and waits until its load is held.
fn held_up(workspace: &Workspace, args: &[&str]) -> Child {
    let mut up = command(workspace, args);
    up.stdout(Stdio::piped()).stderr(Stdio::piped());
    let child = up.spawn().expect("oxabl starts");
    wait::until("the load is held", || {
        fs::read_to_string(workspace.fake_log())
            .unwrap_or_default()
            .contains(" hold ")
    });
    child
}

fn release(workspace: &Workspace) {
    workspace.write("release", "");
}

fn signal(child: &Child, name: &str) {
    let status = Command::new("kill")
        .args([&format!("-{name}"), &child.id().to_string()])
        .status()
        .unwrap();
    assert!(status.success());
}

#[test]
fn up_loads_the_files_in_order_and_writes_the_record_and_connect_pf() {
    let workspace = workspace(&[("a.df", BASE), ("b.df", MORE)]);

    let up = expect(&workspace, &["up"], 0);

    let dir = named(&workspace, "default");
    assert_eq!(loaded(&dir, "db.db"), format!("{BASE}{MORE}"));
    let database = fs::canonicalize(&dir).unwrap().join("db");
    let record = record(&dir);
    assert_eq!(record["format"], 1);
    assert_eq!(
        record["databases"],
        json!([{ "ldb": "db", "path": database }])
    );
    assert!(record["schema"].as_str().is_some_and(|d| d.len() == 64));
    let pf = fs::read_to_string(dir.join("connect.pf")).unwrap();
    assert_eq!(pf, format!("-db {} -ld db\n", database.display()));
    assert_eq!(
        entries(&dir),
        ["connect.pf", "db.db", "oxabl-db.json"],
        "no marker, lock or log stays"
    );
    let mode = fs::metadata(&dir).unwrap().permissions().mode();
    assert_eq!(mode & 0o777, 0o700);
    assert!(up.out.contains("connect.pf"), "{}", up.out);
    assert!(up.out.contains("oxabl db down default"), "{}", up.out);
    assert_eq!(entries(&workspace.path(".oxabl/build/schema")), [""; 0]);
}

#[test]
fn a_second_up_with_the_same_files_does_nothing() {
    let workspace = workspace(&[("a.df", BASE)]);
    let first = expect(&workspace, &["up", "t1", "--json"], 0);
    let dir = named(&workspace, "t1");
    fs::write(dir.join("rows"), "kept").unwrap();

    let second = expect(&workspace, &["up", "t1"], 0);

    assert!(second.out.contains("already"), "{}", second.out);
    assert_eq!(loads(&workspace), 1);
    assert!(dir.join("rows").exists());
    let file = fs::read_to_string(dir.join("oxabl-db.json")).unwrap();
    assert_eq!(first.out.trim(), file.trim(), "--json prints the record");
    let third = expect(&workspace, &["up", "t1", "--json"], 0);
    assert_eq!(third.out.trim(), file.trim());
}

#[test]
fn other_schema_files_are_refused_until_replace() {
    let workspace = workspace(&[("a.df", BASE)]);
    expect(&workspace, &["up"], 0);
    let dir = named(&workspace, "default");
    workspace.write("schema/a.df", OTHER);

    let refused = expect(&workspace, &["up"], 2);

    assert!(refused.err.contains("--replace"), "{}", refused.err);
    assert_eq!(loaded(&dir, "db.db"), BASE);
    expect(&workspace, &["up", "--replace"], 0);
    assert_eq!(loaded(&dir, "db.db"), OTHER);
}

#[test]
fn a_load_error_in_the_second_file_leaves_nothing_at_the_name() {
    let workspace = workspace(&[("a.df", BASE), ("b.df", REFUSED)]);

    let up = expect(&workspace, &["up"], 2);

    assert!(up.err.contains("b.df"), "{}", up.err);
    assert!(up.err.contains("no such area"), "{}", up.err);
    assert_eq!(loads(&workspace), 1, "the first file had loaded");
    assert!(!named(&workspace, "default").exists());
}

#[test]
fn a_schema_that_does_not_load_whole_makes_no_database() {
    let workspace = workspace(&[("a.df", BASE), ("b.df", BASE)]);

    expect(&workspace, &["up"], 2);

    assert!(!named(&workspace, "default").exists());
    assert!(!workspace.fake_log().exists(), "no worker started");
}

#[test]
fn a_create_that_fails_is_exit_3_and_leaves_nothing() {
    let workspace = build(&[], &[("a.df", BASE)], ", FAKE_AVM_CREATE_FAIL = \"1\"");

    let up = expect(&workspace, &["up"], 3);

    assert!(up.err.contains("create failed"), "{}", up.err);
    assert!(!named(&workspace, "default").exists());
}

#[test]
fn each_database_of_a_project_gets_its_own_files() {
    let workspace = build(
        &["ledger", "audit"],
        &[("ledger.df", BASE), ("audit.df", MORE)],
        "",
    );

    expect(&workspace, &["up"], 0);

    let dir = named(&workspace, "default");
    assert_eq!(loaded(&dir, "db0.db"), BASE);
    assert_eq!(loaded(&dir, "db1.db"), MORE);
    let real = fs::canonicalize(&dir).unwrap();
    let (first, second) = (real.join("db0"), real.join("db1"));
    assert_eq!(
        fs::read_to_string(dir.join("connect.pf")).unwrap(),
        format!(
            "-db {} -ld ledger\n-db {} -ld audit\n",
            first.display(),
            second.display()
        )
    );
    assert_eq!(
        record(&dir)["databases"],
        json!([{ "ldb": "ledger", "path": first }, { "ldb": "audit", "path": second }])
    );
}

#[test]
fn a_listed_database_with_no_schema_file_is_refused() {
    let workspace = build(&["ledger", "audit"], &[("ledger.df", BASE)], "");

    let up = expect(&workspace, &["up"], 2);

    assert!(up.err.contains("audit"), "{}", up.err);
    assert!(!named(&workspace, "default").exists());
}

#[test]
fn a_name_that_is_not_a_plain_word_is_refused() {
    let workspace = workspace(&[("a.df", BASE)]);
    // A directory above `db` that looks like one `up` made.
    workspace.write(".oxabl/build/oxabl-db.unfinished", "");
    workspace.write(".oxabl/build/keep", "kept");
    let long = "a".repeat(33);

    for name in [
        "..", ".", "../build", "a/b", "/tmp", "CON", "nul", "Lpt1", "a.b", "", &long,
    ] {
        for verb in ["up", "down"] {
            expect(&workspace, &[verb, name], 2);
        }
    }

    assert!(workspace.path(".oxabl/build/keep").exists());
    assert!(!databases_dir(&workspace).exists());
    for name in [&"a".repeat(32), "my-test_db", "com", "comx", "com12"] {
        expect(&workspace, &["up", name], 0);
    }
}

#[test]
fn down_removes_what_up_made_and_nothing_to_remove_is_exit_0() {
    let workspace = workspace(&[("a.df", BASE)]);
    expect(&workspace, &["up"], 0);

    expect(&workspace, &["down"], 0);

    assert!(!named(&workspace, "default").exists());
    let again = expect(&workspace, &["down"], 0);
    assert!(again.err.contains("nothing to remove"), "{}", again.err);
}

#[test]
fn a_directory_that_up_did_not_make_stays() {
    let workspace = workspace(&[("a.df", BASE)]);
    workspace.write(".oxabl/build/db/default/notes", "kept");

    for args in [&["down"][..], &["up"], &["up", "--replace"]] {
        let refused = expect(&workspace, args, 2);
        assert!(refused.err.contains("default"), "{}", refused.err);
    }
    expect(&workspace, &["down", "--all"], 0);

    assert!(named(&workspace, "default").join("notes").exists());
}

#[test]
fn a_link_at_the_name_stays_and_so_does_its_target() {
    let workspace = workspace(&[("a.df", BASE)]);
    workspace.write("elsewhere/oxabl-db.unfinished", "");
    workspace.write("elsewhere/keep", "kept");
    fs::create_dir_all(databases_dir(&workspace)).unwrap();
    symlink(workspace.path("elsewhere"), named(&workspace, "default")).unwrap();

    for args in [&["down"][..], &["up"], &["up", "--replace"]] {
        expect(&workspace, args, 2);
    }
    expect(&workspace, &["down", "--all"], 0);

    assert!(workspace.path("elsewhere/keep").exists());
    assert!(named(&workspace, "default").is_symlink());
}

#[test]
fn a_db_directory_that_is_a_link_is_refused() {
    let workspace = workspace(&[("a.df", BASE)]);
    workspace.write("elsewhere/default/oxabl-db.unfinished", "");
    fs::create_dir_all(workspace.path(".oxabl/build")).unwrap();
    symlink(workspace.path("elsewhere"), databases_dir(&workspace)).unwrap();

    for args in [&["down"][..], &["down", "--all"], &["up"], &["list"]] {
        expect(&workspace, args, 2);
    }

    assert_eq!(entries(&workspace.path("elsewhere")), ["default"]);
}

#[test]
fn a_link_at_the_lock_of_a_name_is_refused_and_its_target_keeps_its_text() {
    let workspace = workspace(&[("a.df", BASE)]);
    workspace.write("elsewhere/keep", "kept");
    fs::create_dir_all(databases_dir(&workspace)).unwrap();
    let lock = databases_dir(&workspace).join("default.lock");
    symlink(workspace.path("elsewhere/keep"), lock).unwrap();

    for args in [&["up"][..], &["down"]] {
        expect(&workspace, args, 2);
    }
    expect(&workspace, &["down", "--all"], 0);

    let kept = fs::read_to_string(workspace.path("elsewhere/keep")).unwrap();
    assert_eq!(kept, "kept");
}

#[test]
fn a_link_inside_the_directory_is_removed_and_its_target_stays() {
    let workspace = workspace(&[("a.df", BASE)]);
    expect(&workspace, &["up"], 0);
    workspace.write("elsewhere/keep", "kept");
    let dir = named(&workspace, "default");
    symlink(workspace.path("elsewhere"), dir.join("out")).unwrap();

    expect(&workspace, &["down"], 0);

    assert!(!dir.exists());
    assert!(workspace.path("elsewhere/keep").exists());
}

#[test]
fn a_marker_that_is_no_file_does_not_make_the_directory_ours() {
    let workspace = workspace(&[("a.df", BASE)]);
    workspace.write(".oxabl/build/db/default/oxabl-db.unfinished/notes", "kept");

    for args in [&["down"][..], &["up"], &["up", "--replace"]] {
        expect(&workspace, args, 2);
    }
    expect(&workspace, &["down", "--all"], 0);

    let marker = named(&workspace, "default").join("oxabl-db.unfinished");
    assert!(marker.join("notes").exists());
}

#[test]
fn a_record_that_cannot_be_trusted_keeps_the_directory() {
    let workspace = workspace(&[("a.df", BASE)]);
    expect(&workspace, &["up"], 0);
    let dir = named(&workspace, "default");
    let path = dir.join("oxabl-db.json");
    let good = fs::read_to_string(&path).unwrap();
    let mut other_format = record(&dir);
    other_format["format"] = json!(2);
    let mut no_database = record(&dir);
    no_database["databases"] = json!([]);
    // JSON takes the spaces, so only the limit refuses this one.
    let too_long = format!("{good}{}", " ".repeat(1 << 20));

    for bad in [
        other_format.to_string(),
        no_database.to_string(),
        too_long,
        good[..good.len() / 2].to_string(),
    ] {
        fs::write(&path, bad).unwrap();
        for args in [&["down"][..], &["up"], &["up", "--replace"]] {
            expect(&workspace, args, 2);
        }
        assert!(dir.join("db.db").exists());
    }

    workspace.write("elsewhere.json", &good);
    fs::remove_file(&path).unwrap();
    symlink(workspace.path("elsewhere.json"), &path).unwrap();
    expect(&workspace, &["down"], 2);
    assert!(dir.join("db.db").exists());
}

#[test]
fn an_interrupted_removal_is_not_a_finished_database() {
    let workspace = workspace(&[("a.df", BASE)]);
    expect(&workspace, &["up"], 0);
    let dir = named(&workspace, "default");
    // The state that a `down` leaves that was killed before the record went.
    fs::write(dir.join("oxabl-db.unfinished"), "").unwrap();
    let before = loads(&workspace);

    let listed = expect(&workspace, &["list"], 0);
    expect(&workspace, &["up"], 0);

    assert!(listed.out.contains("not finished"), "{}", listed.out);
    assert_eq!(loads(&workspace), before + 1);
    assert!(!dir.join("oxabl-db.unfinished").exists());
}

#[test]
fn a_directory_inside_the_database_directory_is_removed_with_it() {
    let workspace = workspace(&[("a.df", BASE)]);
    expect(&workspace, &["up"], 0);
    workspace.write(".oxabl/build/db/default/extents/one.d1", "");

    expect(&workspace, &["down"], 0);

    assert!(!named(&workspace, "default").exists());
}

#[test]
fn a_scratch_table_with_one_of_its_two_commands_is_refused() {
    for missing in ["create = ", "command = "] {
        let workspace = workspace(&[("a.df", BASE)]);
        let config = fs::read_to_string(workspace.path("oxabl.toml")).unwrap();
        let (before, scratch) = config.split_once("[build.scratch]").unwrap();
        let kept: Vec<&str> = scratch
            .lines()
            .filter(|line| !line.starts_with(missing))
            .collect();
        let config = format!("{before}[build.scratch]{}\n", kept.join("\n"));
        workspace.write("oxabl.toml", &config);

        let up = expect(&workspace, &["up"], 2);

        assert!(up.err.contains("[build.scratch]"), "{}", up.err);
        assert!(!named(&workspace, "default").exists());
    }
}

#[test]
fn a_record_that_names_another_path_is_not_removed() {
    let workspace = workspace(&[("a.df", BASE)]);
    expect(&workspace, &["up", "one"], 0);
    // A copy of the directory: its record still names the databases of `one`.
    let (one, two) = (named(&workspace, "one"), named(&workspace, "two"));
    fs::create_dir(&two).unwrap();
    for file in entries(&one) {
        fs::copy(one.join(&file), two.join(&file)).unwrap();
    }

    for args in [
        &["down", "two"][..],
        &["up", "two"],
        &["up", "two", "--replace"],
    ] {
        expect(&workspace, args, 2);
    }

    assert_eq!(entries(&two), entries(&one));
    let foreign = workspace.path("elsewhere/db");
    let mut changed = record(&one);
    changed["databases"][0]["path"] = json!(foreign);
    fs::write(one.join("oxabl-db.json"), changed.to_string()).unwrap();
    expect(&workspace, &["down", "one"], 2);
    assert!(one.join("db.db").exists());
}

#[test]
fn a_database_in_use_is_not_removed() {
    let workspace = workspace(&[("a.df", BASE)]);
    expect(&workspace, &["up"], 0);
    let dir = named(&workspace, "default");
    fs::write(dir.join("db.lk"), "").unwrap();

    for args in [&["down"][..], &["down", "--all"], &["up", "--replace"]] {
        let refused = expect(&workspace, args, 3);
        assert!(refused.err.contains("db.lk"), "{}", refused.err);
    }

    assert!(dir.join("db.db").exists());
    expect(&workspace, &["up"], 0);
}

#[test]
fn a_second_run_of_a_name_is_refused_while_the_first_works() {
    let workspace = workspace(&[("a.df", HELD)]);
    let first = held_up(&workspace, &["up"]);

    for args in [
        &["up"][..],
        &["up", "--replace"],
        &["down"],
        &["down", "--all"],
    ] {
        let refused = expect(&workspace, args, 3);
        assert!(refused.err.contains("in use"), "{}", refused.err);
    }
    release(&workspace);
    let first = outcome(wait::output("the first up", first));

    assert_eq!(first.code, Some(0), "{}{}", first.out, first.err);
    assert_eq!(loaded(&named(&workspace, "default"), "db.db"), HELD);
}

#[test]
fn a_cancel_during_a_load_leaves_nothing_at_the_name() {
    let workspace = workspace(&[("a.df", BASE), ("b.df", HELD)]);
    let up = held_up(&workspace, &["up"]);

    signal(&up, "INT");
    let up = outcome(wait::output("the cancel ends up", up));
    release(&workspace);

    assert_eq!(up.code, Some(130), "{}{}", up.out, up.err);
    assert!(!named(&workspace, "default").exists());
}

#[test]
fn a_killed_up_leaves_an_unfinished_directory_that_counts_as_absent() {
    let workspace = workspace(&[("a.df", HELD)]);
    let mut up = held_up(&workspace, &["up"]);
    up.kill().unwrap();
    up.wait().unwrap();
    release(&workspace);
    let dir = named(&workspace, "default");
    assert!(dir.join("oxabl-db.unfinished").exists());
    assert!(!dir.join("oxabl-db.json").exists());
    let listed = expect(&workspace, &["list"], 0);
    assert!(listed.out.contains("not finished"), "{}", listed.out);

    expect(&workspace, &["up"], 0);

    assert!(!dir.join("oxabl-db.unfinished").exists());
    assert_eq!(loaded(&dir, "db.db"), HELD);
    fs::write(dir.join("oxabl-db.unfinished"), "").unwrap();
    expect(&workspace, &["down"], 0);
    assert!(!dir.exists());
}

#[test]
fn down_all_removes_each_that_up_made() {
    let workspace = workspace(&[("a.df", BASE)]);
    expect(&workspace, &["up", "one"], 0);
    expect(&workspace, &["up", "two"], 0);
    workspace.write(".oxabl/build/db/other/notes", "kept");

    let down = expect(&workspace, &["down", "--all"], 0);

    assert!(down.err.contains("other"), "{}", down.err);
    assert!(!named(&workspace, "one").exists());
    assert!(!named(&workspace, "two").exists());
    assert!(named(&workspace, "other").join("notes").exists());
    assert!(!down.err.contains("nothing to remove"), "{}", down.err);
    let again = expect(&workspace, &["down", "--all"], 0);
    assert!(again.err.contains("nothing to remove"), "{}", again.err);
    expect(&workspace, &["down", "one", "--all"], 2);
}

#[test]
fn list_says_whether_the_schema_files_changed() {
    let workspace = workspace(&[("a.df", BASE)]);
    let empty = expect(&workspace, &["list", "--json"], 0);
    let empty: Value = serde_json::from_str(&empty.out).unwrap();
    assert_eq!(empty, json!({ "databases": [] }));
    expect(&workspace, &["up", "one"], 0);
    workspace.write(".oxabl/build/db/other/notes", "not listed");

    let same = expect(&workspace, &["list", "--json"], 0);
    workspace.write("schema/a.df", OTHER);
    let changed = expect(&workspace, &["list", "--json"], 0);
    let text = expect(&workspace, &["list"], 0);

    let directory = fs::canonicalize(named(&workspace, "one")).unwrap();
    let entry = |changed: bool| {
        json!({ "databases": [{
            "name": "one",
            "directory": directory,
            "finished": true,
            "databases": ["db"],
            "changed": changed,
        }] })
    };
    assert_eq!(
        serde_json::from_str::<Value>(&same.out).unwrap(),
        entry(false)
    );
    assert_eq!(
        serde_json::from_str::<Value>(&changed.out).unwrap(),
        entry(true)
    );
    assert!(text.out.contains("one"), "{}", text.out);
    assert!(text.out.contains("schema files changed"), "{}", text.out);
}

/// Puts the state directory of `workspace` at `state`.
fn state_dir(workspace: &Workspace, state: &str) {
    let config = fs::read_to_string(workspace.path("oxabl.toml")).unwrap();
    workspace.write(
        "oxabl.toml",
        &format!("{config}\n[build]\nstate = \"{state}\"\n"),
    );
}

#[test]
fn connect_pf_quotes_a_path_with_a_space_and_refuses_a_hash() {
    let spaced = workspace(&[("a.df", BASE)]);
    state_dir(&spaced, "out dir/build");

    expect(&spaced, &["up"], 0);

    let dir = spaced.path("out dir/build/db/default");
    let database = fs::canonicalize(&dir).unwrap().join("db");
    assert_eq!(
        fs::read_to_string(dir.join("connect.pf")).unwrap(),
        format!("-db \"{}\" -ld db\n", database.display())
    );
    let hashed = workspace(&[("a.df", BASE)]);
    state_dir(&hashed, "out#dir/build");
    let refused = expect(&hashed, &["up"], 2);
    assert!(refused.err.contains(".pf"), "{}", refused.err);
    assert!(!hashed.path("out#dir/build/db/default").exists());
}

#[test]
fn a_root_through_a_link_is_the_same_workspace() {
    let workspace = workspace(&[("a.df", BASE)]);
    let link = workspace.path("link");
    symlink(workspace.root(), &link).unwrap();
    let link = link.to_str().unwrap();
    expect(&workspace, &["up"], 0);

    expect(&workspace, &["up", "--root", link], 0);
    expect(&workspace, &["down", "--root", link], 0);

    assert_eq!(loads(&workspace), 1);
    assert!(!named(&workspace, "default").exists());
}
