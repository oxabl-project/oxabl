//! A unit that is XCODE-encrypted, or that reaches an encrypted file, reads
//! includes that the compiler does not report. Its key holds every file that
//! an include name can reach on its PROPATH, in a key kind of its own, or only
//! the files that `[build].encrypted_reads` declares.

use crate::common;

#[cfg(unix)]
use std::os::unix::fs::PermissionsExt;
use std::path::Path;
use std::time::{Duration, Instant};

use common::built::{Built, of_kind, unit};
use common::cache::entries;
use serde_json::{Value, json};
use tempfile::TempDir;

/// The header of the encrypted files seen so far, then bytes with the profile
/// of random data, then text the fake AVM can read includes from.
const ENCRYPTED: &str = "\u{13}Y/%\u{7}\t1I;%\u{11}\u{2}\u{5}\u{1b}\u{3} ((( %%% .\n";

const PLAIN_INCLUDE: &str = "DEFINE VARIABLE a AS INTEGER NO-UNDO.\n";

fn encrypted(include: &str) -> String {
    format!("{ENCRYPTED}{{{include}}}\n")
}

/// A workspace whose fake worker keeps its log and state outside the root:
/// the key of an encrypted unit reads every file below the root.
fn quiet(built: Built) -> Built {
    built.aside();
    built
}

fn fresh() -> Built {
    quiet(Built::new())
}

fn holds(cache: &Path, artifact: &str) -> bool {
    entries(cache)
        .iter()
        .any(|entry| entry.join("files").join(artifact).is_file())
}

fn strings(value: &Value) -> Vec<String> {
    value
        .as_array()
        .unwrap_or_else(|| panic!("not a list: {value}"))
        .iter()
        .map(|item| item.as_str().unwrap().to_string())
        .collect()
}

/// `src/enc.p` is encrypted and includes `inc/seen.i`; `src/other.p` is a
/// plain unit.
fn workspace() -> Built {
    let workspace = fresh();
    workspace.write("src/inc/seen.i", PLAIN_INCLUDE);
    workspace.write("src/enc.p", &encrypted("inc/seen.i"));
    workspace.write("src/other.p", "MESSAGE \"other\".\n");
    workspace
}

fn key_of(plan: &Value, path: &str) -> String {
    unit(plan, path)["key"]
        .as_str()
        .unwrap_or_else(|| panic!("{path} has no key: {plan}"))
        .to_string()
}

#[test]
fn an_encrypted_unit_has_a_key_of_its_own_kind_and_a_second_build_compiles_nothing() {
    let workspace = workspace();

    let plan = workspace.plan();
    let enc = unit(&plan, "src/enc.p");
    assert!(enc["key"].is_string(), "{plan}");
    assert_eq!(enc["closure"], "propath-tree", "{plan}");
    assert!(strings(&enc["unkeyable"]).is_empty(), "{plan}");
    assert_eq!(unit(&plan, "src/other.p")["closure"], "parsed", "{plan}");

    workspace.build().succeeded();
    assert_eq!(workspace.compiled(), ["enc.p", "other.p"]);
    let plan = workspace.plan();
    assert_eq!(unit(&plan, "src/enc.p")["action"], "up-to-date", "{plan}");
    workspace.clear_log();
    workspace.build().succeeded();
    assert!(
        workspace.compiled().is_empty(),
        "the second build compiles nothing: {:?}",
        workspace.compiled()
    );
}

#[test]
fn an_encrypted_unit_is_written_to_a_cache_and_fetched_from_it() {
    let cache = TempDir::new().unwrap();
    let workspace = workspace();
    workspace.cache_in(cache.path());

    workspace.build().succeeded();
    assert!(
        holds(cache.path(), "r/enc.r"),
        "a compile under a tree key is verified and cached"
    );

    workspace.remove("build/r/enc.r");
    workspace.clear_log();
    let run = workspace.build_with(&["--events"]);
    run.succeeded();
    assert!(
        workspace.compiled().is_empty(),
        "{:?}",
        workspace.compiled()
    );
    let events = run.events();
    let fetched: Vec<&str> = of_kind(&events, "unit-fetched")
        .iter()
        .map(|event| event["path"].as_str().unwrap())
        .collect();
    assert_eq!(fetched, ["src/enc.p"], "{events:?}");
}

#[test]
fn a_change_of_a_file_on_the_propath_compiles_the_unit_again() {
    let workspace = workspace();
    workspace.build().succeeded();
    let before = key_of(&workspace.plan(), "src/enc.p");

    for (path, text) in [
        ("src/inc/seen.i", "DEFINE VARIABLE c AS INTEGER NO-UNDO.\n"),
        // An include name can have any extension, and name any file below an
        // entry.
        ("src/inc/data.txt", "one\n"),
        ("src/inc/data.txt", "two\n"),
        ("src/deep/er/new.xyz", "new\n"),
    ] {
        workspace.write(path, text);
        let plan = workspace.plan();
        let enc = unit(&plan, "src/enc.p");
        assert_eq!(enc["action"], "rebuild", "{path}: {plan}");
        assert_ne!(key_of(&plan, "src/enc.p"), before, "{path}");
        workspace.clear_log();
        workspace.build().succeeded();
        assert!(
            workspace.compiled().contains(&"enc.p".to_string()),
            "{path}: {:?}",
            workspace.compiled()
        );
        let after = workspace.plan();
        assert_eq!(unit(&after, "src/enc.p")["action"], "up-to-date", "{path}");
    }

    workspace.remove("src/inc/data.txt");
    let plan = workspace.plan();
    assert_eq!(unit(&plan, "src/enc.p")["action"], "rebuild", "{plan}");
}

#[test]
fn a_change_of_any_file_below_the_root_compiles_the_unit_again() {
    // An include name with `..` reaches a sibling of the PROPATH entry, and
    // nothing in the source of an encrypted file says which names it holds,
    // so the key holds every file below the root.
    let workspace = fresh();
    workspace.write("shared/x.i", PLAIN_INCLUDE);
    workspace.write("src/enc.p", &encrypted("../shared/x.i"));
    workspace.write("src/other.p", "MESSAGE \"other\".\n");
    workspace.build().succeeded();
    let mut before = key_of(&workspace.plan(), "src/enc.p");

    for (path, text) in [
        ("shared/x.i", "DEFINE VARIABLE c AS INTEGER NO-UNDO.\n"),
        ("notes/readme.txt", "one\n"),
        ("other/new.p", "MESSAGE \"new\".\n"),
    ] {
        workspace.write(path, text);
        let plan = workspace.plan();
        assert_eq!(
            unit(&plan, "src/enc.p")["action"],
            "rebuild",
            "{path}: {plan}"
        );
        assert_ne!(key_of(&plan, "src/enc.p"), before, "{path}");
        workspace.clear_log();
        workspace.build().succeeded();
        assert!(
            workspace.compiled().contains(&"enc.p".to_string()),
            "{path}: {:?}",
            workspace.compiled()
        );
        before = key_of(&workspace.plan(), "src/enc.p");
    }
    workspace.clear_log();
    workspace.build().succeeded();
    assert!(
        workspace.compiled().is_empty(),
        "{:?}",
        workspace.compiled()
    );
}

/// The reasons of a unit, never a `closure-changed` that names no file.
fn reasons_of(plan: &Value, path: &str) -> Vec<Value> {
    let reasons = unit(plan, path)["reasons"]
        .as_array()
        .unwrap_or_else(|| panic!("{path} has no reasons: {plan}"));
    for reason in reasons {
        if reason["kind"] == "closure-changed" {
            assert!(!strings(&reason["paths"]).is_empty(), "{path}: {plan}");
        }
    }
    reasons.clone()
}

#[test]
fn a_change_below_the_root_that_no_closure_holds_says_so() {
    let workspace = workspace();
    workspace.build().succeeded();

    workspace.write("src/other.p", "MESSAGE \"other, edited\".\n");
    let plan = workspace.plan();
    assert_eq!(
        reasons_of(&plan, "src/enc.p"),
        [json!({
            "kind": "key-changed",
            "paths": [],
            "details": ["a file below the root or a $DLC directory of the PROPATH changed \
                         (propath-tree key)"]
        })],
        "{plan}"
    );
}

#[test]
fn an_edit_of_the_encrypted_unit_itself_is_the_only_reason() {
    let workspace = workspace();
    workspace.build().succeeded();

    workspace.write("src/enc.p", &format!("{}\n", encrypted("inc/seen.i")));
    let plan = workspace.plan();
    assert_eq!(
        reasons_of(&plan, "src/enc.p"),
        [json!({"kind": "source-changed", "paths": []})],
        "{plan}"
    );
}

#[test]
fn a_closure_change_that_an_earlier_plan_saw_is_not_an_empty_list() {
    let workspace = quiet(Built::with(
        "include_paths = [\"first\", \"second\", \"src\"]",
        "",
    ));
    workspace.write("first/x.i", PLAIN_INCLUDE);
    workspace.write("second/x.i", PLAIN_INCLUDE);
    workspace.write("src/uses.p", "{x.i}\n");
    // `second/x.i` is in the graph from the start, so it does not count as
    // changed when it enters the closure of `uses.p`.
    workspace.write("src/holder.p", "{../second/x.i}\n");
    workspace.build().succeeded();

    workspace.remove("first/x.i");
    let first = workspace.plan();
    assert_eq!(
        reasons_of(&first, "src/uses.p"),
        [json!({
            "kind": "closure-changed",
            "gained": ["second/x.i"],
            "lost": ["first/x.i"],
            "paths": ["second/x.i", "first/x.i"]
        })],
        "{first}"
    );
    // The refresh of the first plan committed the change, so this one sees
    // only that the closure part of the key differs.
    let second = workspace.plan();
    assert_eq!(
        reasons_of(&second, "src/uses.p"),
        [json!({
            "kind": "key-changed",
            "paths": [],
            "details": ["the closure part of the key changed; no file of the closure changed"]
        })],
        "{second}"
    );
}

#[test]
fn r_code_that_the_build_does_not_own_is_in_the_tree() {
    // A compile binds the r-code of a class that has no source on the PROPATH,
    // and no analysis sees the name inside encrypted source.
    let workspace = workspace();
    workspace.write("src/vendor/Bar.r", "r-code v1");
    let before = key_of(&workspace.plan(), "src/enc.p");
    workspace.write("src/vendor/Bar.r", "r-code v2");
    let plan = workspace.plan();
    assert_ne!(key_of(&plan, "src/enc.p"), before, "{plan}");
    // The key of a unit that is not encrypted does not hold it.
    assert_eq!(unit(&plan, "src/other.p")["closure"], "parsed", "{plan}");
}

#[test]
fn the_state_and_the_output_of_the_build_are_not_in_the_tree() {
    // `build` holds the r-code and the cross-reference of the build.
    let workspace = quiet(Built::with(
        "include_paths = [\"src\", \"build\"]",
        "[build.outputs]\nxref = \"build/xref\"\n",
    ));
    workspace.write("src/inc/seen.i", PLAIN_INCLUDE);
    workspace.write("src/enc.p", &encrypted("inc/seen.i"));
    // `build` is absent until the first build, and its entry digest then moves
    // once, for every unit.
    workspace.build().succeeded();
    assert!(workspace.exists("build/xref"), "the build wrote its xref");
    let before = key_of(&workspace.plan(), "src/enc.p");

    workspace.build().succeeded();
    let plan = workspace.plan();
    assert_eq!(unit(&plan, "src/enc.p")["action"], "up-to-date", "{plan}");
    assert_eq!(key_of(&plan, "src/enc.p"), before);
}

#[test]
fn the_r_code_beside_the_source_is_not_in_the_tree() {
    let workspace = workspace();
    workspace.beside_source();
    workspace.build().succeeded();
    assert!(
        workspace.exists("src/enc.r"),
        "the r-code is beside the source"
    );
    let before = key_of(&workspace.plan(), "src/enc.p");
    workspace.build().succeeded();
    let plan = workspace.plan();
    assert_eq!(unit(&plan, "src/enc.p")["action"], "up-to-date", "{plan}");
    assert_eq!(key_of(&plan, "src/enc.p"), before);
}

#[test]
fn a_unit_that_includes_an_encrypted_file_is_keyed_by_the_tree_too() {
    let workspace = fresh();
    workspace.write("src/inc/inner.i", PLAIN_INCLUDE);
    workspace.write("src/inc/locked.i", &encrypted("inc/inner.i"));
    workspace.write("src/use.p", "{inc/locked.i}\nMESSAGE \"use\".\n");
    workspace.build().succeeded();

    let plan = workspace.plan();
    assert_eq!(
        unit(&plan, "src/use.p")["closure"],
        "propath-tree",
        "{plan}"
    );
    assert_eq!(unit(&plan, "src/use.p")["action"], "up-to-date", "{plan}");

    workspace.write("src/inc/inner.i", "DEFINE VARIABLE z AS INTEGER NO-UNDO.\n");
    let plan = workspace.plan();
    assert_eq!(unit(&plan, "src/use.p")["action"], "rebuild", "{plan}");
}

#[test]
fn the_same_workspace_at_another_path_gets_the_same_key() {
    let first = workspace();
    let before = key_of(&first.plan(), "src/enc.p");
    let copy = TempDir::new().unwrap();
    common::dap::copy_tree(first.root(), copy.path());
    let mut command = first.command(&["--plan", "--probe", "--json", "--all"]);
    command.current_dir(copy.path());
    let output = command.output().unwrap();
    assert_eq!(output.status.code(), Some(0));
    let plan: Value = serde_json::from_slice(&output.stdout).unwrap();
    assert_eq!(key_of(&plan, "src/enc.p"), before);
}

#[test]
fn the_key_of_a_tree_is_not_the_key_of_the_same_unit_by_another_closure() {
    let first = workspace();
    let tree = key_of(&first.plan(), "src/enc.p");
    first.build().succeeded();
    // The same unit bytes with a readable include: no tree, a parsed key.
    let second = fresh();
    second.write("src/inc/seen.i", PLAIN_INCLUDE);
    second.write("src/enc.p", "{inc/seen.i}\n");
    second.write("src/other.p", "MESSAGE \"other\".\n");
    let parsed = key_of(&second.plan(), "src/enc.p");
    assert_ne!(tree, parsed);
}

/// A workspace whose worker has a `$DLC` with a `tty` directory on its own
/// PROPATH, as a real installation has. The directory is outside the root, so
/// only the hash of the worker's view can see a change there.
fn with_dlc() -> (Built, TempDir) {
    let dlc = TempDir::new().unwrap();
    let workspace = workspace();
    for (path, text) in [("tty/readme", "a file\n"), ("tty/deep/er/x.i", "x\n")] {
        let file = dlc.path().join(path);
        std::fs::create_dir_all(file.parent().unwrap()).unwrap();
        std::fs::write(&file, text).unwrap();
        settle(&file);
    }
    workspace.set_environment(&serde_json::json!({
        "dlc_dir": dlc.path().to_string_lossy(),
        "env": { "dlc": "/usr/dlc", "propath": "/usr/dlc/tty" },
    }));
    workspace.env(
        "OXABL_DLC_CACHE_DIR",
        Some(&dlc.path().join("oxabl-cache").to_string_lossy()),
    );
    (workspace, dlc)
}

/// The cache file of the hashes of the installation, when one was written.
fn dlc_cache(dlc: &Path) -> Option<std::path::PathBuf> {
    std::fs::read_dir(dlc.join("oxabl-cache"))
        .ok()?
        .flatten()
        .map(|entry| entry.path())
        .find(|path| path.extension().is_some_and(|extension| extension == "bin"))
}

/// Gives a file a fixed modification time that is long past, as an installed
/// file has. It is the same for every file, so that a file that a test
/// writes again has the time it had, whatever the second the test runs in.
fn settle(file: &Path) {
    let time = std::time::UNIX_EPOCH + Duration::from_secs(1_700_000_000);
    std::fs::File::options()
        .write(true)
        .open(file)
        .unwrap()
        .set_modified(time)
        .unwrap();
}

#[test]
fn a_propath_directory_under_dlc_is_hashed_by_the_worker_and_keys_the_unit() {
    let (workspace, dlc) = with_dlc();
    let plan = workspace.plan();
    let enc = unit(&plan, "src/enc.p");
    assert!(strings(&enc["unkeyable"]).is_empty(), "{plan}");
    assert_eq!(enc["closure"], "propath-tree", "{plan}");
    assert_eq!(enc["action"], "rebuild", "{plan}");
    workspace.build().succeeded();
    workspace.clear_log();
    workspace.build().succeeded();
    assert!(
        workspace.compiled().is_empty(),
        "a second build compiles nothing: {:?}",
        workspace.compiled()
    );
    let before = key_of(&workspace.plan(), "src/enc.p");
    assert_eq!(
        key_of(&plan, "src/other.p").len(),
        64,
        "a unit that is not encrypted keeps its key"
    );

    // Each change is made, seen in the key and the plan, and undone.
    let changes: [(&str, &str); 3] = [
        ("tty/readme", "another file\n"),
        ("tty/deep/er/x.i", "y\n"),
        ("tty/new.i", "new\n"),
    ];
    for (path, text) in changes {
        let file = dlc.path().join(path);
        let original = std::fs::read(&file).ok();
        std::fs::write(&file, text).unwrap();
        let plan = workspace.plan();
        assert_ne!(key_of(&plan, "src/enc.p"), before, "{path}: {plan}");
        assert_eq!(unit(&plan, "src/enc.p")["action"], "rebuild", "{path}");
        match original {
            Some(bytes) => std::fs::write(&file, bytes).unwrap(),
            None => std::fs::remove_file(&file).unwrap(),
        }
        if file.exists() {
            settle(&file);
        }
    }
    let plan = workspace.plan();
    assert_eq!(key_of(&plan, "src/enc.p"), before, "{plan}");
}

#[test]
fn a_file_of_a_dlc_directory_that_changed_in_the_same_second_is_read_again() {
    // A file that was changed less than 2 s ago may change again without a
    // new size or time, so no earlier hash stands for it.
    let (workspace, dlc) = with_dlc();
    let file = dlc.path().join("tty/readme");
    std::fs::write(&file, "aaaa\n").unwrap();
    let first = key_of(&workspace.plan(), "src/enc.p");
    std::fs::write(&file, "bbbb\n").unwrap();
    assert_ne!(key_of(&workspace.plan(), "src/enc.p"), first);
}

#[test]
fn a_hash_of_a_settled_dlc_file_is_kept_by_its_size_and_time() {
    let (workspace, dlc) = with_dlc();
    let file = dlc.path().join("tty/readme");
    let before = key_of(&workspace.plan(), "src/enc.p");
    let cache = dlc_cache(dlc.path()).expect("the phase keeps its hashes");

    // Same size, same time: the stored hash stands for the file, and no
    // worker reads it again.
    std::fs::write(&file, "A FILE\n").unwrap();
    settle(&file);
    assert_eq!(key_of(&workspace.plan(), "src/enc.p"), before);

    // A damaged cache file costs a read, never a wrong key.
    let mut bytes = std::fs::read(&cache).unwrap();
    let middle = bytes.len() / 2;
    bytes[middle] ^= 0xff;
    std::fs::write(&cache, &bytes).unwrap();
    assert_ne!(key_of(&workspace.plan(), "src/enc.p"), before);
}

/// A copy of the root of `built` with no state directory, as a workspace that
/// was never built in has, and the plan that `built` makes for it.
fn plan_in_copy(built: &Built) -> Value {
    let copy = TempDir::new().unwrap();
    common::dap::copy_tree(built.root(), copy.path());
    std::fs::remove_dir_all(copy.path().join(".oxabl")).ok();
    let mut command = built.command(&["--plan", "--probe", "--json", "--all"]);
    command.current_dir(copy.path());
    let output = command.output().unwrap();
    assert_eq!(output.status.code(), Some(0));
    serde_json::from_slice(&output.stdout).unwrap()
}

#[test]
fn the_hashes_of_an_installation_are_shared_by_workspaces_and_never_by_two_installations() {
    let (first, dlc) = with_dlc();
    let readme = dlc.path().join("tty/readme");
    settle(&readme);
    let before = key_of(&first.plan(), "src/enc.p");

    // The same size and time: where a row holds, no worker reads the file.
    std::fs::write(&readme, "A FILE\n").unwrap();
    settle(&readme);
    assert_eq!(
        key_of(&plan_in_copy(&first), "src/enc.p"),
        before,
        "a workspace with a new state directory uses the rows of the first"
    );

    // Another installation, at another path, reads the file.
    first.set_environment(&serde_json::json!({
        "dlc_dir": dlc.path().to_string_lossy(),
        "env": { "dlc": "/usr/other-dlc", "propath": "/usr/other-dlc/tty" },
    }));
    assert_ne!(
        key_of(&plan_in_copy(&first), "src/enc.p"),
        before,
        "the rows belong to the installation that made them"
    );
}

#[test]
fn two_installations_behind_one_dlc_value_do_not_share_hashes() {
    let (first, dlc) = with_dlc();
    let readme = dlc.path().join("tty/readme");
    let before = key_of(&first.plan(), "src/enc.p");
    std::fs::write(&readme, "A FILE\n").unwrap();
    settle(&readme);

    // The same `$DLC` value and size and time, behind another real path.
    first.set_environment(&serde_json::json!({
        "dlc_dir": dlc.path().to_string_lossy(),
        "env": { "dlc": "/usr/dlc", "dlc_real": "/opt/oe-b", "propath": "/usr/dlc/tty" },
    }));
    assert_ne!(
        key_of(&plan_in_copy(&first), "src/enc.p"),
        before,
        "the rows belong to the real path of the installation"
    );
}

#[test]
fn outside_developer_mode_the_dlc_hashes_stay_in_the_state_directory() {
    let (workspace, dlc) = with_dlc();
    workspace.env("OXABL_DLC_CACHE_DIR", None);
    workspace.env("OXABL_CACHE_MODE", Some("ci"));
    workspace.plan();
    let state = workspace.path(".oxabl/build");
    let kept = std::fs::read_dir(&state)
        .unwrap()
        .flatten()
        .any(|entry| entry.file_name().to_string_lossy().starts_with("dlc-"));
    assert!(kept, "no dlc-*.bin in {}", state.display());
    assert!(dlc_cache(dlc.path()).is_none());
}

#[test]
fn a_plan_that_lists_other_directories_keeps_the_rows_of_the_first() {
    let (workspace, dlc) = with_dlc();
    let first_plan = workspace.plan();
    assert!(first_plan.is_object());
    let cache = dlc_cache(dlc.path()).expect("the phase keeps its hashes");
    let size = std::fs::metadata(&cache).unwrap().len();

    // The same installation with a PROPATH of the subdirectory only.
    workspace.set_environment(&serde_json::json!({
        "dlc_dir": dlc.path().to_string_lossy(),
        "env": { "dlc": "/usr/dlc", "propath": "/usr/dlc/tty/deep" },
    }));
    workspace.plan();
    assert!(
        std::fs::metadata(&cache).unwrap().len() >= size,
        "the rows of $DLC/tty stay"
    );
}

#[cfg(unix)]
#[test]
fn a_file_of_a_dlc_directory_that_the_worker_cannot_read_gives_no_key_and_says_why() {
    if rustix::process::geteuid().is_root() {
        eprintln!("skipped: the superuser reads any file");
        return;
    }
    let (workspace, dlc) = with_dlc();
    let secret = dlc.path().join("tty/readme");
    std::fs::set_permissions(&secret, std::fs::Permissions::from_mode(0o000)).unwrap();
    let plan = workspace.plan();
    std::fs::set_permissions(&secret, std::fs::Permissions::from_mode(0o644)).unwrap();
    let enc = unit(&plan, "src/enc.p");
    assert_eq!(enc["key"], Value::Null, "{plan}");
    assert!(
        strings(&enc["unkeyable"]).iter().any(|reason| reason
            == "encrypted-propath: $DLC/tty/readme: the worker cannot read it"),
        "{plan}"
    );
    assert!(unit(&plan, "src/other.p")["key"].is_string(), "{plan}");
}

#[cfg(unix)]
#[test]
fn a_startup_library_that_the_worker_cannot_read_gives_no_key_and_is_not_an_absent_entry() {
    if rustix::process::geteuid().is_root() {
        eprintln!("skipped: the superuser reads any file");
        return;
    }
    let workspace = workspace();
    let dlc = TempDir::new().unwrap();
    let library = dlc.path().join("tty/Lib.pl");
    std::fs::create_dir_all(library.parent().unwrap()).unwrap();
    std::fs::write(&library, "library bytes").unwrap();
    std::fs::set_permissions(&library, std::fs::Permissions::from_mode(0o000)).unwrap();
    workspace.set_environment(&serde_json::json!({
        "dlc_dir": dlc.path().to_string_lossy(),
        "env": { "dlc": "/usr/dlc", "propath": "/usr/dlc/tty/Lib.pl" },
    }));
    let plan = workspace.plan();
    std::fs::set_permissions(&library, std::fs::Permissions::from_mode(0o644)).unwrap();
    for path in ["src/other.p", "src/enc.p"] {
        let planned = unit(&plan, path);
        assert_eq!(planned["key"], Value::Null, "{plan}");
        assert!(
            strings(&planned["unkeyable"])
                .iter()
                .any(|reason| reason.contains("$DLC/tty/Lib.pl")),
            "{plan}"
        );
    }
}

#[cfg(unix)]
#[test]
fn a_dlc_file_name_that_the_code_page_cannot_give_takes_the_key_of_its_users_and_not_the_build() {
    use std::os::unix::ffi::OsStrExt;
    let (workspace, dlc) = with_dlc();
    let name = std::ffi::OsStr::from_bytes(b"\xff.i");
    std::fs::write(dlc.path().join("tty").join(name), "x").unwrap();
    let plan = workspace.plan();
    let enc = unit(&plan, "src/enc.p");
    assert_eq!(enc["key"], Value::Null, "{plan}");
    assert!(
        strings(&enc["unkeyable"])
            .iter()
            .any(|reason| reason
                .starts_with("encrypted-propath: $DLC/tty: a file name cannot be read")),
        "{plan}"
    );
    assert!(unit(&plan, "src/other.p")["key"].is_string(), "{plan}");
}

#[test]
fn a_dlc_directory_with_more_files_than_the_limit_gives_no_key_and_says_why() {
    let parent = TempDir::new().unwrap();
    let marked = parent.path().join("OXABL-TEST-BOUND=build.tree-files@50");
    std::fs::create_dir_all(&marked).unwrap();
    let workspace = quiet(Built::new_in(&marked));
    workspace.write("src/enc.p", &encrypted("inc/seen.i"));
    let dlc = TempDir::new().unwrap();
    for at in 0..60 {
        std::fs::create_dir_all(dlc.path().join("tty")).unwrap();
        std::fs::write(dlc.path().join(format!("tty/f{at}.i")), "x").unwrap();
    }
    workspace.set_environment(&serde_json::json!({
        "dlc_dir": dlc.path().to_string_lossy(),
        "env": { "dlc": "/usr/dlc", "propath": "/usr/dlc/tty" },
    }));
    let plan = workspace.plan();
    let enc = unit(&plan, "src/enc.p");
    assert_eq!(enc["key"], Value::Null, "{plan}");
    assert!(
        strings(&enc["unkeyable"])
            .iter()
            .any(|reason| reason == "encrypted-propath: $DLC/tty holds more than 50 files"),
        "{plan}"
    );
}

#[cfg(unix)]
#[test]
fn a_link_loop_under_a_dlc_directory_is_bounded_by_depth_and_gives_no_key() {
    let (workspace, dlc) = with_dlc();
    std::os::unix::fs::symlink("..", dlc.path().join("tty/deep/loop")).unwrap();
    let plan = workspace.plan();
    let enc = unit(&plan, "src/enc.p");
    assert_eq!(enc["key"], Value::Null, "{plan}");
    assert!(
        strings(&enc["unkeyable"]).iter().any(|reason| reason
            == "encrypted-propath: $DLC/tty has a directory more than 32 levels down (a link loop?)"),
        "{plan}"
    );
    assert!(unit(&plan, "src/other.p")["key"].is_string(), "{plan}");
}

#[cfg(unix)]
#[test]
fn links_that_branch_back_under_a_dlc_directory_are_bounded_by_the_count() {
    let parent = TempDir::new().unwrap();
    let marked = parent.path().join("OXABL-TEST-BOUND=build.tree-files@50");
    std::fs::create_dir_all(&marked).unwrap();
    let workspace = quiet(Built::new_in(&marked));
    workspace.write("src/enc.p", &encrypted("inc/seen.i"));
    let dlc = TempDir::new().unwrap();
    std::fs::create_dir_all(dlc.path().join("tty/a")).unwrap();
    for name in ["x", "y"] {
        std::os::unix::fs::symlink("..", dlc.path().join("tty/a").join(name)).unwrap();
    }
    workspace.set_environment(&serde_json::json!({
        "dlc_dir": dlc.path().to_string_lossy(),
        "env": { "dlc": "/usr/dlc", "propath": "/usr/dlc/tty" },
    }));
    let plan = workspace.plan();
    let enc = unit(&plan, "src/enc.p");
    assert_eq!(enc["key"], Value::Null, "{plan}");
    assert!(
        strings(&enc["unkeyable"])
            .iter()
            .any(|reason| reason == "encrypted-propath: $DLC/tty holds more than 50 files"),
        "{plan}"
    );
}

#[test]
fn a_propath_entry_outside_the_workspace_gives_no_key_and_says_why() {
    let parent = TempDir::new().unwrap();
    let workspace = quiet(Built::new_in(parent.path()));
    workspace.reconfigure(
        "root_relative_include_paths = [\"../../outside\"]\ninclude_paths = [\"src\"]",
        "",
    );
    workspace.write("src/enc.p", &encrypted("inc/seen.i"));
    std::fs::create_dir_all(parent.path().join("outside")).unwrap();
    let plan = workspace.plan();
    let enc = unit(&plan, "src/enc.p");
    assert_eq!(enc["key"], Value::Null, "{plan}");
    assert!(
        strings(&enc["unkeyable"])
            .iter()
            .any(|reason| reason.starts_with("outside-workspace: ")),
        "{plan}"
    );
}

#[test]
fn a_propath_entry_inside_a_directory_that_the_walk_skips_gives_no_key_and_says_why() {
    let workspace = workspace();
    workspace.write("vendor/.hg/x.i", PLAIN_INCLUDE);
    workspace.reconfigure("include_paths = [\"src\", \"vendor/.hg\"]", "");
    let plan = workspace.plan();
    let enc = unit(&plan, "src/enc.p");
    assert_eq!(enc["key"], Value::Null, "{plan}");
    assert!(
        strings(&enc["unkeyable"]).iter().any(|reason| reason
            == "encrypted-propath: vendor/.hg is inside .hg, which the key does not read"),
        "{plan}"
    );
    assert!(unit(&plan, "src/other.p")["key"].is_string(), "{plan}");
}

#[test]
fn a_library_directory_on_the_propath_gives_no_key_and_says_why() {
    let workspace = quiet(Built::with(
        "include_paths = [\"src\", \"$LIB:acme\"]",
        "[build.libraries]\nacme = \"acme-r-code\"\n",
    ));
    workspace.write("acme-r-code/x.r", "r-code");
    workspace.write("src/enc.p", &encrypted("inc/seen.i"));
    let plan = workspace.plan();
    let enc = unit(&plan, "src/enc.p");
    assert_eq!(enc["key"], Value::Null, "{plan}");
    assert!(
        strings(&enc["unkeyable"])
            .iter()
            .any(|reason| reason == "unhashable-library: $LIB:acme"),
        "{plan}"
    );
}

#[test]
fn a_library_file_on_the_propath_is_covered_by_its_bytes_in_the_key() {
    let workspace = quiet(Built::with(
        "include_paths = [\"src\", \"$LIB:acme\"]",
        "[build.libraries]\nacme = \"libs/acme.pl\"\n",
    ));
    workspace.write("libs/acme.pl", "library bytes");
    workspace.write("src/enc.p", &encrypted("inc/seen.i"));
    let plan = workspace.plan();
    assert_eq!(
        unit(&plan, "src/enc.p")["closure"],
        "propath-tree",
        "{plan}"
    );
    let before = key_of(&plan, "src/enc.p");
    workspace.write("libs/acme.pl", "another library");
    assert_ne!(key_of(&workspace.plan(), "src/enc.p"), before);
}

#[test]
fn a_walk_that_a_limit_cuts_gives_no_key_and_says_why() {
    let parent = TempDir::new().unwrap();
    let marked = parent.path().join("OXABL-TEST-BOUND=build.tree-files@3");
    std::fs::create_dir_all(&marked).unwrap();
    let workspace = quiet(Built::new_in(&marked));
    for name in ["a", "b", "c", "d"] {
        workspace.write(&format!("src/inc/{name}.i"), PLAIN_INCLUDE);
    }
    workspace.write("src/enc.p", &encrypted("inc/a.i"));
    let plan = workspace.plan();
    let enc = unit(&plan, "src/enc.p");
    assert_eq!(enc["key"], Value::Null, "{plan}");
    assert!(
        strings(&enc["unkeyable"])
            .iter()
            .any(|reason| reason == "encrypted-propath: the workspace holds more than 3 files"),
        "{plan}"
    );
}

#[cfg(unix)]
#[test]
fn a_directory_the_build_cannot_list_gives_no_key_and_says_why() {
    if rustix::process::geteuid().is_root() {
        // A directory with no mode can still be listed by the superuser.
        eprintln!("skipped: the superuser lists any directory");
        return;
    }
    let workspace = workspace();
    workspace.write("src/locked/x.i", PLAIN_INCLUDE);
    let locked = workspace.path("src/locked");
    std::fs::set_permissions(&locked, std::fs::Permissions::from_mode(0o000)).unwrap();
    let plan = workspace.plan();
    std::fs::set_permissions(&locked, std::fs::Permissions::from_mode(0o755)).unwrap();
    let enc = unit(&plan, "src/enc.p");
    assert_eq!(enc["key"], Value::Null, "{plan}");
    assert!(
        strings(&enc["unkeyable"])
            .iter()
            .any(|reason| reason.starts_with("encrypted-propath: cannot list the workspace: ")),
        "{plan}"
    );
}

#[cfg(unix)]
#[test]
fn a_file_the_build_cannot_read_gives_no_key_and_says_why() {
    if rustix::process::geteuid().is_root() {
        eprintln!("skipped: the superuser reads any file");
        return;
    }
    let workspace = workspace();
    workspace.write("src/inc/secret.dat", "x\n");
    let secret = workspace.path("src/inc/secret.dat");
    std::fs::set_permissions(&secret, std::fs::Permissions::from_mode(0o000)).unwrap();
    let plan = workspace.plan();
    std::fs::set_permissions(&secret, std::fs::Permissions::from_mode(0o644)).unwrap();
    let enc = unit(&plan, "src/enc.p");
    assert_eq!(enc["key"], Value::Null, "{plan}");
    assert!(
        strings(&enc["unkeyable"])
            .iter()
            .any(|reason| reason.starts_with("encrypted-propath: cannot read src/inc/secret.dat")),
        "{plan}"
    );
}

#[cfg(unix)]
#[test]
fn a_dangling_link_is_no_file_and_does_not_take_the_key_away() {
    let workspace = workspace();
    std::os::unix::fs::symlink("missing.i", workspace.path("src/inc/dangling.i")).unwrap();
    let plan = workspace.plan();
    assert!(unit(&plan, "src/enc.p")["key"].is_string(), "{plan}");
}

#[test]
fn a_hash_cache_that_is_damaged_costs_a_read_and_not_a_wrong_key() {
    let workspace = workspace();
    let before = key_of(&workspace.plan(), "src/enc.p");
    let cache = workspace.path(".oxabl/build/tree-hashes.bin");
    assert!(cache.is_file(), "the scan keeps its hashes");
    let mut bytes = std::fs::read(&cache).unwrap();
    let middle = bytes.len() / 2;
    bytes[middle] ^= 0xff;
    std::fs::write(&cache, &bytes).unwrap();
    assert_eq!(key_of(&workspace.plan(), "src/enc.p"), before);
    std::fs::write(&cache, b"not a cache").unwrap();
    assert_eq!(key_of(&workspace.plan(), "src/enc.p"), before);
}

fn declared() -> Built {
    let workspace = fresh();
    workspace.write("src/inc/declared.i", PLAIN_INCLUDE);
    workspace.write("src/inc/other.i", PLAIN_INCLUDE);
    workspace.write("src/enc.p", &encrypted("inc/declared.i"));
    workspace.reconfigure(
        "include_paths = [\"src\"]",
        "[build.encrypted_reads]\n\"src/enc.p\" = [\"src/inc/declared.i\"]\n",
    );
    workspace
}

#[test]
fn a_declared_read_set_keys_the_unit_by_those_files_only() {
    let workspace = declared();
    let plan = workspace.plan();
    let enc = unit(&plan, "src/enc.p");
    assert_eq!(enc["closure"], "declared-reads", "{plan}");
    assert!(enc["key"].is_string(), "{plan}");
    workspace.build().succeeded();

    workspace.write("src/inc/other.i", "MESSAGE \"undeclared\".\n");
    workspace.write("src/more.p", "MESSAGE \"more\".\n");
    let plan = workspace.plan();
    assert_eq!(unit(&plan, "src/enc.p")["action"], "up-to-date", "{plan}");

    workspace.write(
        "src/inc/declared.i",
        "DEFINE VARIABLE d AS INTEGER NO-UNDO.\n",
    );
    let plan = workspace.plan();
    assert_eq!(unit(&plan, "src/enc.p")["action"], "rebuild", "{plan}");
    workspace.clear_log();
    workspace.build().succeeded();
    assert!(workspace.compiled().contains(&"enc.p".to_string()));
    let plan = workspace.plan();
    assert_eq!(unit(&plan, "src/enc.p")["action"], "up-to-date", "{plan}");
}

#[test]
fn a_declared_read_set_is_a_key_kind_of_its_own() {
    let declared = declared();
    let key = key_of(&declared.plan(), "src/enc.p");
    let tree = fresh();
    tree.write("src/inc/declared.i", PLAIN_INCLUDE);
    tree.write("src/inc/other.i", PLAIN_INCLUDE);
    tree.write("src/enc.p", &encrypted("inc/declared.i"));
    assert_ne!(key, key_of(&tree.plan(), "src/enc.p"));
}

#[test]
fn a_change_of_a_declared_file_that_no_closure_holds_says_so() {
    let workspace = declared();
    workspace.write("src/inc/extra.i", PLAIN_INCLUDE);
    workspace.reconfigure(
        "include_paths = [\"src\"]",
        "[build.encrypted_reads]\n\"src/enc.p\" = [\"src/inc/declared.i\", \"src/inc/extra.i\"]\n",
    );
    workspace.build().succeeded();

    workspace.write("src/inc/extra.i", "MESSAGE \"changed\".\n");
    let plan = workspace.plan();
    assert_eq!(
        reasons_of(&plan, "src/enc.p"),
        [json!({
            "kind": "key-changed",
            "paths": [],
            "details": ["a file of [build].encrypted_reads or the list itself changed \
                         (declared-reads key)"]
        })],
        "{plan}"
    );
}

#[test]
fn a_declaration_that_reads_none_keys_the_unit_by_its_own_bytes() {
    let workspace = declared();
    workspace.reconfigure(
        "include_paths = [\"src\"]",
        "[build.encrypted_reads]\n\"src/enc.p\" = []\n",
    );
    let before = key_of(&workspace.plan(), "src/enc.p");
    workspace.write("src/inc/declared.i", "MESSAGE \"changed\".\n");
    assert_eq!(key_of(&workspace.plan(), "src/enc.p"), before);
    workspace.write("src/enc.p", &encrypted("inc/other.i"));
    assert_ne!(key_of(&workspace.plan(), "src/enc.p"), before);
}

#[test]
fn a_declared_file_that_is_missing_gives_no_key_and_says_why() {
    let workspace = declared();
    workspace.remove("src/inc/declared.i");
    let plan = workspace.plan();
    let enc = unit(&plan, "src/enc.p");
    assert_eq!(enc["key"], Value::Null, "{plan}");
    assert!(
        strings(&enc["unkeyable"])
            .iter()
            .any(|reason| reason.starts_with("encrypted-reads: src/inc/declared.i cannot be read")),
        "{plan}"
    );
}

#[test]
fn an_encrypted_file_that_is_not_declared_keeps_the_tree() {
    let workspace = declared();
    workspace.write("src/enc2.p", &encrypted("inc/other.i"));
    let plan = workspace.plan();
    assert_eq!(
        unit(&plan, "src/enc.p")["closure"],
        "declared-reads",
        "{plan}"
    );
    assert_eq!(
        unit(&plan, "src/enc2.p")["closure"],
        "propath-tree",
        "{plan}"
    );
}

#[test]
fn a_declared_unit_is_keyed_by_the_classes_it_could_bind_too() {
    // A declaration lists files; it cannot list the classes that encrypted
    // source names, so the class part is in the key of both kinds.
    let workspace = declared();
    workspace.write("src/pkg/Foo.cls", "CLASS pkg.Foo:\nEND CLASS.\n");
    let plan = workspace.plan();
    assert_eq!(
        unit(&plan, "src/enc.p")["closure"],
        "declared-reads",
        "{plan}"
    );
    let before = key_of(&plan, "src/enc.p");
    workspace.build().succeeded();
    workspace.write(
        "src/pkg/Foo.cls",
        "CLASS pkg.Foo:\nMETHOD PUBLIC VOID Hi():\nEND METHOD.\nEND CLASS.\n",
    );
    let plan = workspace.plan();
    assert_ne!(key_of(&plan, "src/enc.p"), before, "{plan}");
    assert_eq!(unit(&plan, "src/enc.p")["action"], "rebuild", "{plan}");
}

/// `src/enc.p` declares `src/inc/enc2.i`, which is encrypted and includes
/// `inc/plain.i`.
fn declared_chain(second: &str) -> Built {
    let workspace = fresh();
    workspace.write("src/inc/plain.i", PLAIN_INCLUDE);
    workspace.write("src/inc/other.i", PLAIN_INCLUDE);
    workspace.write("src/inc/enc2.i", &encrypted("inc/plain.i"));
    workspace.write("src/enc.p", &encrypted("inc/enc2.i"));
    workspace.reconfigure(
        "include_paths = [\"src\"]",
        &format!("[build.encrypted_reads]\n\"src/enc.p\" = [\"src/inc/enc2.i\"]\n{second}"),
    );
    workspace
}

/// `src/enc.p` (encrypted) includes `inc/plain.i`, which it declares; `plain`
/// is the text of that file. `inc/x.i` is a plain include and `inc/enc3.i` an
/// encrypted one that includes `inc/x.i`.
fn declared_plain(plain: &str) -> Built {
    let workspace = fresh();
    workspace.write("src/inc/x.i", PLAIN_INCLUDE);
    workspace.write("src/inc/enc3.i", &encrypted("inc/x.i"));
    workspace.write("src/inc/plain.i", plain);
    workspace.write("src/enc.p", &encrypted("inc/plain.i"));
    workspace.reconfigure(
        "include_paths = [\"src\"]",
        "[build.encrypted_reads]\n\"src/enc.p\" = [\"src/inc/plain.i\"]\n",
    );
    workspace
}

#[test]
fn a_declared_file_that_is_not_encrypted_keys_the_unit_by_the_includes_it_reads() {
    let workspace = declared_plain("{inc/x.i}\n");
    let plan = workspace.plan();
    assert_eq!(
        unit(&plan, "src/enc.p")["closure"],
        "declared-reads",
        "{plan}"
    );
    let before = key_of(&plan, "src/enc.p");
    workspace.build().succeeded();
    workspace.write("src/inc/x.i", "MESSAGE \"changed\".\n");
    let plan = workspace.plan();
    assert_ne!(key_of(&plan, "src/enc.p"), before, "{plan}");
    assert_eq!(unit(&plan, "src/enc.p")["action"], "rebuild", "{plan}");
}

#[test]
fn an_encrypted_file_that_a_declared_file_includes_needs_its_own_declaration() {
    let workspace = declared_plain("{inc/enc3.i}\n");
    let plan = workspace.plan();
    assert_eq!(
        unit(&plan, "src/enc.p")["closure"],
        "propath-tree",
        "{plan}"
    );
    let before = key_of(&plan, "src/enc.p");
    workspace.write("src/inc/x.i", "MESSAGE \"changed\".\n");
    assert_ne!(key_of(&workspace.plan(), "src/enc.p"), before);

    // With a declaration of its own, the key is a declared one again.
    workspace.reconfigure(
        "include_paths = [\"src\"]",
        "[build.encrypted_reads]\n\"src/enc.p\" = [\"src/inc/plain.i\"]\n\"src/inc/enc3.i\" = [\"src/inc/x.i\"]\n",
    );
    let plan = workspace.plan();
    assert_eq!(
        unit(&plan, "src/enc.p")["closure"],
        "declared-reads",
        "{plan}"
    );
}

#[test]
fn a_declared_file_whose_includes_depend_on_its_context_takes_the_tree() {
    for plain in [
        "{inc/x.i &A=1}\n",
        "{inc/{1}.i}\n",
        "{&path}/x.i\n",
        "&IF DEFINED(a) &THEN {inc/x.i} &ENDIF\n",
        "{inc/missing.i}\n",
        "{../outside.i}\n",
    ] {
        let workspace = declared_plain(plain);
        let plan = workspace.plan();
        assert_eq!(
            unit(&plan, "src/enc.p")["closure"],
            "propath-tree",
            "{plain}: {plan}"
        );
    }
}

#[test]
fn a_declared_file_that_is_encrypted_needs_a_declaration_of_its_own() {
    let workspace = declared_chain("");
    let plan = workspace.plan();
    let enc = unit(&plan, "src/enc.p");
    assert_eq!(enc["closure"], "propath-tree", "{plan}");
    let before = key_of(&plan, "src/enc.p");
    workspace.write("src/inc/plain.i", "MESSAGE \"changed\".\n");
    let plan = workspace.plan();
    assert_ne!(key_of(&plan, "src/enc.p"), before, "{plan}");
}

#[test]
fn declarations_that_chain_through_encrypted_files_give_a_declared_key() {
    let workspace = declared_chain("\"src/inc/enc2.i\" = [\"src/inc/plain.i\"]\n");
    let plan = workspace.plan();
    assert_eq!(
        unit(&plan, "src/enc.p")["closure"],
        "declared-reads",
        "{plan}"
    );
    let before = key_of(&plan, "src/enc.p");
    workspace.write("src/inc/other.i", "MESSAGE \"undeclared\".\n");
    assert_eq!(key_of(&workspace.plan(), "src/enc.p"), before);
    workspace.write("src/inc/plain.i", "MESSAGE \"declared\".\n");
    assert_ne!(key_of(&workspace.plan(), "src/enc.p"), before);
}

#[test]
fn a_declaration_of_a_file_that_is_not_encrypted_changes_nothing() {
    let workspace = declared();
    workspace.write("src/plain.p", "{inc/other.i}\n");
    workspace.reconfigure(
        "include_paths = [\"src\"]",
        "[build.encrypted_reads]\n\"src/plain.p\" = []\n",
    );
    let plan = workspace.plan();
    assert_eq!(unit(&plan, "src/plain.p")["closure"], "parsed", "{plan}");
}

#[test]
fn r_code_with_no_source_that_a_declared_unit_could_bind_is_in_its_key() {
    let workspace = declared();
    workspace.reconfigure(
        "include_paths = [\"src\"]",
        "[build.encrypted_reads]\n\"src/enc.p\" = []\n",
    );
    workspace.write("src/vendor/Bar.r", "one");
    let plan = workspace.plan();
    assert_eq!(
        unit(&plan, "src/enc.p")["closure"],
        "declared-reads",
        "{plan}"
    );
    let before = key_of(&plan, "src/enc.p");
    workspace.write("src/vendor/Bar.r", "two");
    assert_ne!(key_of(&workspace.plan(), "src/enc.p"), before);
}

#[test]
fn a_declared_read_set_is_not_a_setting_for_an_overlay_or_a_path_outside_the_root() {
    let workspace = declared();
    workspace.write(
        "overlay.toml",
        "[build.encrypted_reads]\n\"src/enc.p\" = []\n",
    );
    let run = workspace.build_with(&["--plan", "--config-overlay", "overlay.toml"]);
    assert_eq!(run.code, 2, "{}", run.stderr);
    assert!(run.stderr.contains("encrypted_reads"), "{}", run.stderr);

    workspace.reconfigure(
        "include_paths = [\"src\"]",
        "[build.encrypted_reads]\n\"src/enc.p\" = [\"../outside.i\"]\n",
    );
    let run = workspace.build_with(&["--plan"]);
    assert_eq!(run.code, 2, "{}", run.stderr);
    assert!(run.stderr.contains("encrypted_reads"), "{}", run.stderr);
}

#[test]
fn a_declared_read_set_names_no_absolute_path() {
    let workspace = declared();
    let absolute: &[&str] = match cfg!(windows) {
        true => &["/vendor/x.i", "C:/vendor/x.i", "c:/vendor/x.i"],
        false => &["/vendor/x.i"],
    };
    // A drive-relative path and a name with a colon are refused on every system: on Windows
    // `C:foo/x.i` leaves the root, and `:` is never part of a path below it.
    let absolute: Vec<&str> = absolute
        .iter()
        .copied()
        .chain(["C:foo/x.i", "a:b.i"])
        .collect();
    for path in absolute {
        for body in [
            format!("\"src/enc.p\" = [{path:?}]\n"),
            format!("{path:?} = []\n"),
        ] {
            workspace.reconfigure(
                "include_paths = [\"src\"]",
                &format!("[build.encrypted_reads]\n{body}"),
            );
            let run = workspace.build_with(&["--plan"]);
            assert_eq!(run.code, 2, "{path}: {}", run.stderr);
            assert!(
                run.stderr
                    .contains("must be a file path below the workspace root"),
                "{path}: {}",
                run.stderr
            );
        }
    }
}

#[test]
fn an_encrypted_unit_compiles_after_every_class_unit_of_the_build() {
    let workspace = fresh();
    workspace.workers("count = 2");
    workspace.write(
        "src/pkg/Slow.cls",
        "CLASS pkg.Slow:\n/* FAKE-SLOW */\nEND CLASS.\n",
    );
    workspace.write("src/enc.p", &encrypted("inc/seen.i"));
    workspace.write("src/inc/seen.i", PLAIN_INCLUDE);

    let run = workspace.build_with(&["--events"]);
    run.succeeded();

    let events = run.events();
    let position = |kind: &str, path: &str| {
        events
            .iter()
            .position(|event| event["event"] == kind && event["path"] == path)
            .unwrap_or_else(|| panic!("no {kind} for {path}: {events:?}"))
    };
    assert!(
        position("unit-finished", "src/pkg/Slow.cls") < position("unit-started", "src/enc.p"),
        "{events:?}"
    );
}

#[test]
fn a_class_that_includes_an_encrypted_file_gives_its_users_a_tree_key() {
    let workspace = fresh();
    workspace.write("src/inc/inner.i", PLAIN_INCLUDE);
    workspace.write("src/inc/locked.i", &encrypted("inc/inner.i"));
    workspace.write(
        "src/pkg/Holder.cls",
        "CLASS pkg.Holder:\n{inc/locked.i}\nEND CLASS.\n",
    );
    workspace.write(
        "src/use.p",
        "DEFINE VARIABLE h AS pkg.Holder NO-UNDO.\nh = NEW pkg.Holder().\n",
    );
    let plan = workspace.plan();
    assert_eq!(
        unit(&plan, "src/use.p")["closure"],
        "propath-tree",
        "{plan}"
    );
}

#[test]
fn a_class_the_compile_could_read_that_has_no_key_takes_the_tree_key_away() {
    let workspace = workspace();
    workspace.write(
        "src/pkg/Bad.cls",
        "CLASS pkg.Bad:\n{{&computed}.i}\nEND CLASS.\n",
    );
    let plan = workspace.plan();
    let enc = unit(&plan, "src/enc.p");
    assert_eq!(enc["key"], Value::Null, "{plan}");
    assert!(
        strings(&enc["unkeyable"])
            .iter()
            .any(|reason| reason.starts_with("observed-class: src/pkg/Bad.cls")),
        "{plan}"
    );
}

/// A code-generator template: its include name is computed, so the rules of
/// the key take the tree key away from every unit when the template is a class
/// the compile could read.
const TEMPLATE: &str = "CLASS gen.Tpl:\n{{&computed}.i}\nEND CLASS.\n";

#[test]
fn a_class_that_the_sources_exclude_is_no_class_of_the_tree_key_and_its_bytes_stay_in_the_tree() {
    let workspace = workspace();
    workspace.write("src/gen/Tpl.cls", TEMPLATE);
    workspace.reconfigure("include_paths = [\"src\"]\nexclude = [\"src/gen\"]", "");

    let plan = workspace.plan();
    let enc = unit(&plan, "src/enc.p");
    assert_eq!(enc["closure"], "propath-tree", "{plan}");
    assert!(strings(&enc["unkeyable"]).is_empty(), "{plan}");
    let before = key_of(&plan, "src/enc.p");
    workspace.build().succeeded();

    workspace.write("src/gen/Tpl.cls", &format!("/* edited */\n{TEMPLATE}"));
    let plan = workspace.plan();
    assert_ne!(
        key_of(&plan, "src/enc.p"),
        before,
        "the tree holds every file below the root, an excluded one too: {plan}"
    );
    assert_eq!(unit(&plan, "src/enc.p")["action"], "rebuild", "{plan}");
}

#[test]
fn a_class_that_only_the_build_excludes_is_still_a_class_the_compile_could_read() {
    // `[build].exclude` says that a file is no unit, not that no compile
    // reads it: the build does not analyse it, so the tree key cannot judge it.
    let workspace = workspace();
    workspace.write("src/gen/Tpl.cls", TEMPLATE);
    workspace.build_keys("exclude = [\"src/gen\"]");

    let plan = workspace.plan();
    let enc = unit(&plan, "src/enc.p");
    assert_eq!(enc["key"], Value::Null, "{plan}");
    assert!(
        strings(&enc["unkeyable"])
            .contains(&"observed-class-unanalysed: src/gen/Tpl.cls".to_string()),
        "{plan}"
    );
}

/// Waits until the fake logged the start of `name`.
fn wait_for_compile(workspace: &Built, name: &str) {
    let deadline = Instant::now() + Duration::from_secs(30);
    let suffix = format!(" {name}");
    while Instant::now() < deadline {
        let text = std::fs::read_to_string(workspace.log()).unwrap_or_default();
        if text.lines().any(|line| line.ends_with(&suffix)) {
            return;
        }
        std::thread::sleep(Duration::from_millis(10));
    }
    panic!("{name} never started");
}

#[test]
fn a_file_added_to_the_propath_while_the_unit_compiles_blocks_the_cache_write() {
    let cache = TempDir::new().unwrap();
    let workspace = fresh();
    workspace.cache_in(cache.path());
    workspace.write("src/inc/seen.i", PLAIN_INCLUDE);
    workspace.write(
        "src/enc.p",
        &format!("/* FAKE-SLOW */\n{ENCRYPTED}{{inc/seen.i}}\n"),
    );
    workspace.write("src/other.p", "MESSAGE \"other\".\n");

    let child = workspace.spawn(&[]);
    wait_for_compile(&workspace, "enc.p");
    workspace.write("src/inc/late.i", "DEFINE VARIABLE l AS INTEGER NO-UNDO.\n");
    let output = child.wait_with_output().unwrap();

    assert_eq!(output.status.code(), Some(0));
    assert!(
        holds(cache.path(), "r/other.r"),
        "the untouched unit is cached"
    );
    assert!(
        !holds(cache.path(), "r/enc.r"),
        "a file that appeared while it compiled may have been read"
    );
    assert!(
        String::from_utf8_lossy(&output.stderr).contains("a file changed while they compiled"),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    workspace.clear_log();
    workspace.build().succeeded();
    assert!(workspace.compiled().contains(&"enc.p".to_string()));
    assert!(holds(cache.path(), "r/enc.r"), "and now caches it");
}

#[test]
fn a_read_outside_the_root_blocks_the_cache_write() {
    // The key holds every file below the root, so a read there is covered; a
    // file that no walk of the root reaches is not.
    let cache = TempDir::new().unwrap();
    let parent = TempDir::new().unwrap();
    let workspace = quiet(Built::new_in(parent.path()));
    workspace.cache_in(cache.path());
    let outside = parent.path().join("secret.txt");
    std::fs::write(&outside, "outside the root\n").unwrap();
    workspace.write(
        "src/enc.p",
        &format!("{ENCRYPTED}\n/* FAKE-READ {} */\n", outside.display()),
    );

    let run = workspace.build();

    run.succeeded();
    assert!(!holds(cache.path(), "r/enc.r"));
    assert!(run.stderr.contains("secret.txt"), "{}", run.stderr);
}

#[test]
fn a_read_of_an_undeclared_file_blocks_the_cache_write_of_a_declared_unit() {
    let cache = TempDir::new().unwrap();
    let workspace = declared();
    workspace.cache_in(cache.path());
    workspace.write(
        "src/enc.p",
        &format!("{ENCRYPTED}{{inc/declared.i}}\n/* FAKE-READ src/inc/other.i */\n"),
    );

    let run = workspace.build();

    run.succeeded();
    assert!(!holds(cache.path(), "r/enc.r"));
    assert!(run.stderr.contains("src/inc/other.i"), "{}", run.stderr);
}
