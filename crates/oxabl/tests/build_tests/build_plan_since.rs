//! `oxabl build --plan --since <rev>`: the files git says differ from a
//! revision count as changed.

use crate::build_support;

use build_support::Workspace;

fn workspace() -> Workspace {
    let workspace = Workspace::with_sources("include_paths = [\"inc\", \"src\"]");
    workspace.write("inc/outer.i", "{inner.i}\n");
    workspace.write("inc/inner.i", "DEFINE VARIABLE inner AS INTEGER NO-UNDO.\n");
    workspace.write(
        "inc/members.i",
        "DEFINE PUBLIC PROPERTY P AS INTEGER NO-UNDO GET. SET.\n",
    );
    workspace.write("src/deep.p", "{outer.i}\n");
    workspace.write("src/direct.p", "{inner.i}\n");
    workspace.write("src/alone.p", "MESSAGE \"a\".\n");
    workspace.write(
        "src/app/Holder.cls",
        "CLASS app.Holder:\n{members.i}\nEND CLASS.\n",
    );
    workspace.write("src/user.p", "DEFINE VARIABLE h AS app.Holder NO-UNDO.\n");
    workspace.commit_all("base");
    workspace.baseline_build();
    workspace
}

#[test]
fn a_tree_equal_to_the_revision_rebuilds_nothing() {
    let workspace = workspace();
    let run = workspace.run(&["--plan", "--since", "HEAD"]);
    run.succeeded();
    assert!(run.rebuild().is_empty(), "{}", run.stdout);
}

#[test]
fn an_uncommitted_edit_names_the_units_that_reach_the_file() {
    let workspace = workspace();
    workspace.write("inc/inner.i", "DEFINE VARIABLE other AS INTEGER NO-UNDO.\n");
    let run = workspace.run(&["--plan", "--since", "HEAD"]);
    run.succeeded();
    assert_eq!(
        run.rebuild(),
        [
            "rebuild src/deep.p named: inc/inner.i",
            "rebuild src/direct.p named: inc/inner.i"
        ],
        "{}",
        run.stdout
    );
}

#[test]
fn a_staged_edit_counts_too() {
    let workspace = workspace();
    workspace.write("src/alone.p", "MESSAGE \"b\".\n");
    workspace.git(&["add", "src/alone.p"]);
    let run = workspace.run(&["--plan", "--since", "HEAD"]);
    run.succeeded();
    assert_eq!(
        run.rebuild(),
        ["rebuild src/alone.p named: src/alone.p"],
        "{}",
        run.stdout
    );
}

#[test]
fn a_committed_edit_counts_when_the_revision_is_older() {
    let workspace = workspace();
    workspace.write("inc/inner.i", "DEFINE VARIABLE other AS INTEGER NO-UNDO.\n");
    workspace.commit_all("edit the include");
    workspace.baseline_build();
    let head = workspace.run(&["--plan", "--since", "HEAD"]);
    head.succeeded();
    assert!(head.rebuild().is_empty(), "{}", head.stdout);
    let older = workspace.run(&["--plan", "--since", "HEAD~1"]);
    older.succeeded();
    assert_eq!(
        older.rebuild(),
        [
            "rebuild src/deep.p named: inc/inner.i",
            "rebuild src/direct.p named: inc/inner.i"
        ],
        "{}",
        older.stdout
    );
}

#[test]
fn an_untracked_include_that_a_unit_now_finds_names_that_unit() {
    let workspace = workspace();
    workspace.write("src/late.p", "{late.i}\n");
    workspace.commit_all("a unit with a missing include");
    workspace.write("inc/late.i", "DEFINE VARIABLE late AS INTEGER NO-UNDO.\n");
    let run = workspace.run(&["--plan", "--since", "HEAD", "--json"]);
    // `late.p` has no result, so it is `new` too; the `named` reason is what
    // the include adds.
    assert_eq!(
        run.reasons("src/late.p"),
        [
            serde_json::json!({"kind": "new", "paths": []}),
            serde_json::json!({
                "kind": "named",
                "paths": ["inc/late.i"],
                "via": [["src/late.p", "inc/late.i"]]
            }),
        ],
        "{}",
        run.stdout
    );
    assert_eq!(run.json()["summary"]["rebuild"], 1, "{}", run.stdout);
}

/// A store with no build: every unit is `new`, and `--files` and `--since`
/// still say which units a file reaches.
fn fresh_workspace() -> Workspace {
    let workspace = Workspace::with_sources("include_paths = [\"inc\", \"src\"]");
    workspace.write("inc/a.i", "DEFINE VARIABLE a AS INTEGER NO-UNDO.\n");
    workspace.write("src/one.p", "{a.i}\n");
    workspace.write("src/two.p", "MESSAGE \"two\".\n");
    workspace.commit_all("base");
    workspace
}

#[test]
fn on_a_fresh_store_since_names_the_units_that_reach_an_edited_file() {
    let workspace = fresh_workspace();
    workspace.write("inc/a.i", "DEFINE VARIABLE a AS CHARACTER NO-UNDO.\n");
    let run = workspace.run(&["--plan", "--since", "HEAD", "--json"]);
    let named = serde_json::json!({
        "kind": "named",
        "paths": ["inc/a.i"],
        "via": [["src/one.p", "inc/a.i"]]
    });
    assert_eq!(
        run.reasons("src/one.p"),
        [serde_json::json!({"kind": "new", "paths": []}), named],
        "{}",
        run.stdout
    );
    assert_eq!(
        run.reasons("src/two.p"),
        [serde_json::json!({"kind": "new", "paths": []})],
        "{}",
        run.stdout
    );

    let text = workspace.run(&["--plan", "--since", "HEAD"]);
    text.succeeded();
    assert_eq!(
        text.rebuild(),
        [
            "rebuild src/one.p new; named: inc/a.i",
            "rebuild src/two.p new"
        ],
        "{}",
        text.stdout
    );
}

#[test]
fn on_a_fresh_store_files_names_the_units_that_reach_a_file() {
    let workspace = fresh_workspace();
    let run = workspace.run(&["--plan", "--files", "inc/a.i", "--json"]);
    let kinds = |unit: &str| -> Vec<String> {
        run.reasons(unit)
            .iter()
            .map(|r| r["kind"].as_str().unwrap().to_string())
            .collect()
    };
    assert_eq!(kinds("src/one.p"), ["new", "named"], "{}", run.stdout);
    assert_eq!(kinds("src/two.p"), ["new"], "{}", run.stdout);
}

#[test]
fn an_untracked_unit_is_new() {
    let workspace = workspace();
    workspace.write("src/fresh.p", "MESSAGE \"fresh\".\n");
    let run = workspace.run(&["--plan", "--since", "HEAD"]);
    run.succeeded();
    assert_eq!(run.rebuild(), ["rebuild src/fresh.p new"], "{}", run.stdout);
}

#[test]
fn an_ignored_untracked_file_is_not_named() {
    let workspace = workspace();
    workspace.write(".gitignore", ".oxabl/\nsrc/skip.p\n");
    workspace.git(&["add", ".gitignore"]);
    workspace.git(&["commit", "--quiet", "-m", "ignore"]);
    workspace.write("src/skip.p", "MESSAGE \"skip\".\n");
    workspace.baseline_build();
    let run = workspace.run(&["--plan", "--since", "HEAD"]);
    run.succeeded();
    assert!(run.rebuild().is_empty(), "{}", run.stdout);
}

#[test]
fn a_deleted_class_is_removed_and_its_users_rebuild() {
    let workspace = workspace();
    workspace.remove("src/app/Holder.cls");
    let run = workspace.run(&["--plan", "--since", "HEAD"]);
    run.succeeded();
    assert!(run.summary().contains("1 removed"), "{}", run.stdout);
    assert!(
        run.rebuild()
            .iter()
            .any(|l| l.starts_with("rebuild src/user.p ")),
        "{}",
        run.stdout
    );
}

#[test]
fn a_deleted_include_rebuilds_its_includers() {
    let workspace = workspace();
    workspace.remove("inc/outer.i");
    let run = workspace.run(&["--plan", "--since", "HEAD"]);
    run.succeeded();
    assert_eq!(
        run.rebuild(),
        ["rebuild src/deep.p closure-changed: -inc/inner.i, -inc/outer.i"],
        "{}",
        run.stdout
    );
}

#[test]
fn a_renamed_unit_is_the_old_one_removed_and_the_new_one_new() {
    let workspace = workspace();
    workspace.git(&["mv", "src/alone.p", "src/renamed.p"]);
    let run = workspace.run(&["--plan", "--since", "HEAD"]);
    run.succeeded();
    assert_eq!(
        run.rebuild(),
        ["rebuild src/renamed.p new"],
        "{}",
        run.stdout
    );
    assert!(run.summary().contains("1 removed"), "{}", run.stdout);
}

#[test]
fn a_renamed_include_rebuilds_its_includers() {
    let workspace = workspace();
    workspace.git(&["mv", "inc/inner.i", "inc/inner2.i"]);
    let run = workspace.run(&["--plan", "--since", "HEAD"]);
    run.succeeded();
    let rebuilt: Vec<String> = run
        .rebuild()
        .iter()
        .map(|l| l.split(' ').take(2).collect::<Vec<_>>().join(" "))
        .collect();
    assert_eq!(
        rebuilt,
        ["rebuild src/deep.p", "rebuild src/direct.p"],
        "{}",
        run.stdout
    );
}

#[test]
fn a_file_that_is_not_in_the_graph_changes_nothing() {
    let workspace = workspace();
    workspace.write("README.md", "notes\n");
    let run = workspace.run(&["--plan", "--since", "HEAD"]);
    run.succeeded();
    assert!(run.rebuild().is_empty(), "{}", run.stdout);
    assert!(!run.stdout.contains("README"), "{}", run.stdout);
}

#[test]
fn outside_a_git_work_tree_it_is_a_usage_error() {
    let workspace = Workspace::with_sources("");
    workspace.write("src/a.p", "MESSAGE \"a\".\n");
    // A temporary directory can be below a checkout (a CI runner puts it there): git must not look
    // above the workspace for a work tree.
    let mut command = workspace.command(&["--plan", "--since", "HEAD"]);
    command.env(
        "GIT_CEILING_DIRECTORIES",
        workspace.root().parent().unwrap(),
    );
    let run = build_support::run_of(command.output().unwrap());
    assert_eq!(run.code, 2, "{}{}", run.stdout, run.stderr);
    assert!(run.stderr.contains("git work tree"), "{}", run.stderr);
}

#[test]
fn an_unknown_revision_is_a_usage_error() {
    let workspace = workspace();
    let run = workspace.run(&["--plan", "--since", "no-such-rev"]);
    assert_eq!(run.code, 2, "{}{}", run.stdout, run.stderr);
    assert!(run.stderr.contains("not a git revision"), "{}", run.stderr);
}

#[test]
fn a_revision_that_looks_like_an_option_is_a_usage_error() {
    let workspace = workspace();
    let run = workspace.run(&["--plan", "--since=--output=x"]);
    assert_eq!(run.code, 2, "{}{}", run.stdout, run.stderr);
    assert!(!workspace.path("x").exists());
}

#[test]
fn since_and_files_cannot_be_combined() {
    let workspace = workspace();
    let run = workspace.run(&["--plan", "--since", "HEAD", "--files", "src/alone.p"]);
    assert_eq!(run.code, 2, "{}{}", run.stdout, run.stderr);
}

#[test]
fn since_needs_plan() {
    let workspace = workspace();
    let run = workspace.run(&["--since", "HEAD"]);
    assert_eq!(run.code, 2, "{}{}", run.stdout, run.stderr);
}

#[test]
fn a_workspace_below_the_git_root_sees_only_its_own_files() {
    let workspace = Workspace::with_sources("include_paths = [\"src\"]");
    workspace.write("src/a.p", "MESSAGE \"a\".\n");
    workspace.write("other/b.p", "MESSAGE \"b\".\n");
    workspace.commit_all("base");
    let root = workspace.path("sub");
    std::fs::create_dir_all(&root).unwrap();
    std::fs::rename(workspace.path("oxabl.toml"), root.join("oxabl.toml")).unwrap();
    std::fs::rename(workspace.path("src"), root.join("src")).unwrap();
    workspace.git(&["add", "-A"]);
    workspace.git(&["commit", "--quiet", "-m", "move"]);
    let overlay = workspace.fake_overlay(None);
    let command = |args: &[&str]| {
        let mut command = std::process::Command::new(env!("CARGO_BIN_EXE_oxabl"));
        command
            .arg("build")
            .arg("--root")
            .arg(&root)
            .arg("--config-overlay")
            .arg(&overlay)
            .args(args)
            .env("OXABL_CACHE_MODE", "ci")
            .current_dir(&root);
        build_support::run_of(command.output().unwrap())
    };
    command(&[]).succeeded();
    workspace.write("sub/src/a.p", "MESSAGE \"a2\".\n");
    workspace.write("other/b.p", "MESSAGE \"b2\".\n");
    let run = command(&["--plan", "--since", "HEAD"]);
    run.succeeded();
    assert_eq!(
        run.rebuild(),
        ["rebuild src/a.p named: src/a.p"],
        "{}",
        run.stdout
    );
}
