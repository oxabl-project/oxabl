//! The build store as a user meets it: format changes, damage, a foreign file
//! and a lock held by another run.

use crate::build_support;

use std::fs::{self, File};
use std::time::{Duration, Instant};

use build_support::Workspace;
use oxabl::build::store::STORE_FORMAT;

fn workspace() -> Workspace {
    let workspace = Workspace::with_sources("include_paths = [\"inc\", \"src\"]");
    workspace.write("inc/a.i", "DEFINE VARIABLE fromA AS INTEGER NO-UNDO.\n");
    workspace.write("src/one.p", "{a.i}\nMESSAGE \"one\".\n");
    workspace.write("src/two.p", "MESSAGE \"two\".\n");
    workspace
}

fn store_path(workspace: &Workspace) -> std::path::PathBuf {
    workspace.state_dir().join("state.db")
}

fn user_version(workspace: &Workspace) -> i64 {
    let connection = rusqlite::Connection::open(store_path(workspace)).unwrap();
    connection
        .query_row("PRAGMA user_version", [], |row| row.get(0))
        .unwrap()
}

fn damaged_sets(workspace: &Workspace) -> Vec<String> {
    let mut names: Vec<String> = fs::read_dir(workspace.state_dir())
        .unwrap()
        .map(|entry| entry.unwrap().file_name().to_string_lossy().into_owned())
        .filter(|name| name.starts_with("state.db.corrupt-"))
        .collect();
    names.sort();
    names
}

#[test]
fn a_store_with_another_format_number_is_rebuilt() {
    let workspace = workspace();
    let fresh = workspace.plan();
    fresh.succeeded();
    let current = user_version(&workspace);
    assert_ne!(current, 0);

    let connection = rusqlite::Connection::open(store_path(&workspace)).unwrap();
    connection
        .pragma_update(None, "user_version", 4242)
        .unwrap();
    connection.close().unwrap();

    let rebuilt = workspace.plan();
    rebuilt.succeeded();
    assert_eq!(rebuilt.rebuild(), fresh.rebuild(), "{}", rebuilt.stdout);
    assert!(rebuilt.stderr.contains("4242"), "{}", rebuilt.stderr);
    assert_eq!(user_version(&workspace), current);

    let settled = workspace.plan();
    settled.succeeded();
    assert_eq!(settled.rebuild(), fresh.rebuild(), "{}", settled.stdout);
    assert_eq!(settled.generation(), rebuilt.generation());
}

/// The tables of a store of format 5, as oxabl 9.0.0 created them.
const FORMAT_5_TABLES: &str =
    include_str!("../../../oxabl_build/tests/fixtures/store/format-5.sql");

/// Make the store of `workspace` the store that oxabl 9.0.0 would have
/// written: its tables, format 5, and the rows of the current store in the
/// columns that format 5 has.
fn store_of_oxabl_9(workspace: &Workspace) {
    let path = store_path(workspace);
    let current = workspace.state_dir().join("current.db");
    let connection = rusqlite::Connection::open(&path).unwrap();
    connection
        .query_row("PRAGMA wal_checkpoint(TRUNCATE)", [], |_| Ok(()))
        .unwrap();
    connection.close().unwrap();
    fs::rename(&path, &current).unwrap();
    for side in ["state.db-wal", "state.db-shm"] {
        let side = workspace.state_dir().join(side);
        if side.exists() {
            fs::remove_file(side).unwrap();
        }
    }

    let connection = rusqlite::Connection::open(&path).unwrap();
    connection.execute_batch(FORMAT_5_TABLES).unwrap();
    // `OXBL`, the application id of every oxabl store.
    connection
        .execute_batch(&format!(
            "PRAGMA application_id = {}; PRAGMA user_version = 5;",
            0x4F58_424C
        ))
        .unwrap();
    connection
        .execute("ATTACH ?1 AS current", [current.to_str().unwrap()])
        .unwrap();
    let tables: Vec<String> = connection
        .prepare("SELECT name FROM main.sqlite_master WHERE type = 'table'")
        .unwrap()
        .query_map([], |row| row.get(0))
        .unwrap()
        .map(Result::unwrap)
        .collect();
    for table in &tables {
        let columns: Vec<String> = connection
            .prepare(&format!("PRAGMA main.table_info({table})"))
            .unwrap()
            .query_map([], |row| row.get(1))
            .unwrap()
            .map(Result::unwrap)
            .collect();
        let columns = columns.join(", ");
        connection
            .execute(
                &format!(
                    "INSERT INTO main.{table} ({columns}) SELECT {columns} FROM current.{table}"
                ),
                [],
            )
            .unwrap();
    }
    connection.execute("DETACH current", []).unwrap();
    for table in ["files", "analyses", "results", "outputs"] {
        let rows: i64 = connection
            .query_row(&format!("SELECT count(*) FROM {table}"), [], |row| {
                row.get(0)
            })
            .unwrap();
        assert!(rows > 0, "the store of oxabl 9.0.0 has no rows in {table}");
    }
    connection.close().unwrap();
    fs::remove_file(&current).unwrap();
    assert_eq!(user_version(workspace), 5);
}

/// A build of oxabl 9.0.0 left a store of format 5, which has no `ino_high`.
/// A plan that may not write reads none of it; a plan that may write replaces
/// it; a build then makes the units up to date.
#[test]
fn a_plan_replaces_the_store_of_oxabl_9() {
    let workspace = workspace();
    workspace.baseline_build();
    store_of_oxabl_9(&workspace);

    let lock = hold_lock(&workspace);
    let reader = workspace.plan();
    reader.succeeded();
    assert_eq!(reader.rebuild().len(), 2, "{}", reader.stdout);
    assert_eq!(user_version(&workspace), 5, "a plan without the lock wrote");
    drop(lock);

    let replaced = workspace.plan();
    replaced.succeeded();
    assert!(
        replaced.stderr.contains(&format!(
            "the build store has format 5, not {STORE_FORMAT}: replaced it"
        )),
        "{}",
        replaced.stderr
    );
    assert_eq!(replaced.rebuild().len(), 2, "{}", replaced.stdout);
    assert_eq!(user_version(&workspace), i64::from(STORE_FORMAT));

    workspace.baseline_build();
    let settled = workspace.plan();
    settled.succeeded();
    assert_eq!(
        settled.rebuild(),
        Vec::<String>::new(),
        "{}",
        settled.stdout
    );
}

#[test]
fn a_build_replaces_the_store_of_oxabl_9() {
    let workspace = workspace();
    workspace.baseline_build();
    store_of_oxabl_9(&workspace);

    let build = workspace.baseline_build_any();
    build.succeeded();
    assert!(
        build.stderr.contains(&format!(
            "the build store has format 5, not {STORE_FORMAT}: replaced it"
        )),
        "{}",
        build.stderr
    );
    assert_eq!(user_version(&workspace), i64::from(STORE_FORMAT));
    let settled = workspace.plan();
    settled.succeeded();
    assert_eq!(
        settled.rebuild(),
        Vec::<String>::new(),
        "{}",
        settled.stdout
    );
}

#[test]
fn a_truncated_store_file_is_moved_aside_and_rebuilt() {
    let workspace = workspace();
    let fresh = workspace.plan();
    fresh.succeeded();
    // A store this size has pages past the first quarter of the file.
    for i in 0..300 {
        workspace.write(&format!("src/extra{i}.p"), &format!("MESSAGE \"{i}\".\n"));
    }
    workspace.plan().succeeded();
    let length = fs::metadata(store_path(&workspace)).unwrap().len();
    File::options()
        .write(true)
        .open(store_path(&workspace))
        .unwrap()
        .set_len(length / 3)
        .unwrap();

    let rebuilt = workspace.plan();
    rebuilt.succeeded();
    assert!(
        rebuilt.stderr.contains("moved it to state.db.corrupt-"),
        "{}",
        rebuilt.stderr
    );
    assert_eq!(rebuilt.rebuild().len(), 302, "{}", rebuilt.stdout);
    assert_eq!(damaged_sets(&workspace).len(), 1);

    let settled = workspace.plan();
    settled.succeeded();
    assert!(
        settled.rebuild() == rebuilt.rebuild(),
        "{}",
        settled.summary()
    );
    assert_eq!(settled.generation(), rebuilt.generation());
    assert_eq!(damaged_sets(&workspace).len(), 1);
}

#[test]
fn a_store_cut_to_a_few_bytes_is_moved_aside_too() {
    let workspace = workspace();
    workspace.plan().succeeded();
    File::options()
        .write(true)
        .open(store_path(&workspace))
        .unwrap()
        .set_len(10)
        .unwrap();

    let rebuilt = workspace.plan();
    rebuilt.succeeded();
    assert_eq!(rebuilt.rebuild().len(), 2, "{}", rebuilt.stdout);
    assert_eq!(damaged_sets(&workspace).len(), 1);
}

#[test]
fn a_file_that_is_not_a_store_is_left_alone() {
    let workspace = workspace();
    workspace.plan().succeeded();
    let path = store_path(&workspace);
    fs::write(&path, "these are my notes, not a store\n").unwrap();

    let run = workspace.plan();
    assert_eq!(run.code, 3, "{}{}", run.stdout, run.stderr);
    assert!(
        run.stderr.contains("not an oxabl build store"),
        "{}",
        run.stderr
    );
    assert_eq!(
        fs::read_to_string(&path).unwrap(),
        "these are my notes, not a store\n"
    );
    assert!(damaged_sets(&workspace).is_empty());
}

#[test]
fn another_database_at_the_store_path_is_left_alone() {
    let workspace = workspace();
    workspace.plan().succeeded();
    let path = store_path(&workspace);
    fs::remove_file(&path).unwrap();
    let connection = rusqlite::Connection::open(&path).unwrap();
    connection
        .execute_batch("CREATE TABLE notes (text TEXT); INSERT INTO notes VALUES ('mine');")
        .unwrap();
    connection.close().unwrap();

    let run = workspace.plan();
    assert_eq!(run.code, 3, "{}{}", run.stdout, run.stderr);
    let connection = rusqlite::Connection::open(&path).unwrap();
    let text: String = connection
        .query_row("SELECT text FROM notes", [], |row| row.get(0))
        .unwrap();
    assert_eq!(text, "mine");
}

fn hold_lock(workspace: &Workspace) -> File {
    fs::create_dir_all(workspace.state_dir()).unwrap();
    let file = File::options()
        .read(true)
        .write(true)
        .create(true)
        .truncate(false)
        .open(workspace.state_dir().join("build.lock"))
        .unwrap();
    file.lock().unwrap();
    file
}

#[test]
fn two_plans_during_one_locked_build_both_succeed() {
    let workspace = workspace();
    workspace.baseline_build();
    let first = workspace.plan();
    first.succeeded();

    let lock = hold_lock(&workspace);
    workspace.write("inc/a.i", "DEFINE VARIABLE fromA AS CHARACTER NO-UNDO.\n");
    let started = Instant::now();
    let one = workspace.plan();
    let two = workspace.plan();
    assert!(
        started.elapsed() < Duration::from_secs(20),
        "a plan waited for the lock"
    );
    for run in [&one, &two] {
        run.succeeded();
        assert_eq!(
            run.rebuild(),
            ["rebuild src/one.p dependency-changed: inc/a.i"],
            "{}",
            run.stdout
        );
        assert!(
            run.summary().ends_with("(not committed)"),
            "{}",
            run.summary()
        );
        assert_eq!(run.generation(), first.generation());
    }

    drop(lock);
    let committed = workspace.plan();
    committed.succeeded();
    assert_eq!(
        committed.rebuild(),
        ["rebuild src/one.p dependency-changed: inc/a.i"],
        "nothing was written while the lock was held: {}",
        committed.stdout
    );
    assert!(
        !committed.summary().contains("not committed"),
        "{}",
        committed.summary()
    );
    assert!(committed.generation() > first.generation());
}

#[test]
fn a_plan_with_no_store_yet_runs_while_the_lock_is_held() {
    let workspace = workspace();
    let _lock = hold_lock(&workspace);
    let run = workspace.plan();
    run.succeeded();
    assert_eq!(run.rebuild().len(), 2, "{}", run.stdout);
    assert!(
        !store_path(&workspace).exists(),
        "a plan without the lock wrote a store"
    );
}
