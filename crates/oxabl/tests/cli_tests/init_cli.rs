//! End-to-end CLI tests for `oxabl init`.

use std::fs;
use std::path::Path;
use std::process::{Command, Output};

use oxabl_workspace::WorkspaceConfig;
use tempfile::TempDir;

/// Run `oxabl init` in `dir` with the environment of a machine that has no OpenEdge.
fn init(dir: &Path) -> Command {
    let mut command = Command::new(env!("CARGO_BIN_EXE_oxabl"));
    command
        .current_dir(dir)
        .env_remove("DLC")
        .env_remove("OXABL_TEST_INIT_ROOTS")
        .env("PATH", dir.join("no-path"))
        .arg("init");
    command
}

fn oxabl(dir: &Path) -> Command {
    let mut command = Command::new(env!("CARGO_BIN_EXE_oxabl"));
    command.current_dir(dir);
    command
}

fn write_file(path: &Path, contents: &str) {
    if let Some(parent) = path.parent() {
        fs::create_dir_all(parent).unwrap();
    }
    fs::write(path, contents).unwrap();
}

fn run_text(command: &mut Command) -> (Option<i32>, String, String) {
    let output: Output = command.output().unwrap();
    (
        output.status.code(),
        String::from_utf8_lossy(&output.stdout).into_owned(),
        String::from_utf8_lossy(&output.stderr).into_owned(),
    )
}

fn dir_names(dir: &Path) -> Vec<String> {
    let mut names: Vec<String> = fs::read_dir(dir)
        .unwrap()
        .map(|entry| entry.unwrap().file_name().to_string_lossy().into_owned())
        .collect();
    names.sort();
    names
}

// ===========================================================================
// Contract: creation, refusal, force, dry-run, stdout, flags, errors
// ===========================================================================

#[test]
fn empty_dir_creates_valid_config_and_second_run_refuses() {
    let tmp = TempDir::new().unwrap();
    let root = tmp.path();

    let (code, stdout, stderr) = run_text(&mut init(root));
    assert_eq!(code, Some(0), "stderr: {stderr}");
    assert_eq!(stdout.trim(), "created oxabl.toml");
    assert!(stderr.contains("source: scan of ."), "stderr: {stderr}");
    assert!(
        stderr.contains("warning: no ABL source found"),
        "stderr: {stderr}"
    );
    assert_eq!(dir_names(root), ["oxabl.toml"]);

    let config = WorkspaceConfig::from_path(root).unwrap();
    assert!(!config.workspace.name.is_empty());

    let original = fs::read_to_string(root.join("oxabl.toml")).unwrap();
    let (code2, stdout2, stderr2) = run_text(&mut init(root));
    assert_eq!(code2, Some(2));
    assert!(stdout2.is_empty());
    assert!(stderr2.contains("exists"), "stderr: {stderr2}");
    assert!(stderr2.contains("--force"), "stderr: {stderr2}");
    assert_eq!(
        fs::read_to_string(root.join("oxabl.toml")).unwrap(),
        original
    );
    assert_eq!(dir_names(root), ["oxabl.toml"]);
}

#[test]
fn force_replaces_existing_file_and_preserves_unix_mode() {
    let tmp = TempDir::new().unwrap();
    let root = tmp.path();
    let target = root.join("oxabl.toml");
    fs::write(&target, "[workspace]\nname = \"old\"\n").unwrap();

    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        fs::set_permissions(&target, fs::Permissions::from_mode(0o600)).unwrap();
    }

    let (code, stdout, stderr) = run_text(init(root).arg("--force"));
    assert_eq!(code, Some(0), "stderr: {stderr}");
    assert_eq!(stdout.trim(), "replaced oxabl.toml");
    let content = fs::read_to_string(&target).unwrap();
    assert!(!content.contains("name = \"old\""));
    WorkspaceConfig::from_toml(&content).unwrap();

    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        let mode = fs::metadata(&target).unwrap().permissions().mode() & 0o777;
        assert_eq!(mode, 0o600);
    }
}

#[test]
fn dry_run_and_stdout_never_write_files() {
    let tmp = TempDir::new().unwrap();
    let root = tmp.path();

    // --dry-run on absent file
    let (code, stdout, stderr) = run_text(init(root).arg("--dry-run"));
    assert_eq!(code, Some(0), "stderr: {stderr}");
    assert_eq!(stdout.trim(), "would create oxabl.toml");
    assert!(!root.join("oxabl.toml").exists());
    assert!(dir_names(root).is_empty());

    // --stdout on absent file matches plain write byte-for-byte
    let (code_s, stdout_s, stderr_s) = run_text(init(root).arg("--stdout"));
    assert_eq!(code_s, Some(0), "stderr: {stderr_s}");
    assert!(!root.join("oxabl.toml").exists());
    WorkspaceConfig::from_toml(&stdout_s).unwrap();

    let (code_w, _, _) = run_text(&mut init(root));
    assert_eq!(code_w, Some(0));
    let written = fs::read_to_string(root.join("oxabl.toml")).unwrap();
    assert_eq!(stdout_s, written);

    // --dry-run on existing file refuses with exit 2
    let (code_d2, _, stderr_d2) = run_text(init(root).arg("--dry-run"));
    assert_eq!(code_d2, Some(2));
    assert!(stderr_d2.contains("exists"), "stderr: {stderr_d2}");

    // --dry-run --force on existing file exits 0 and leaves file untouched
    fs::write(root.join("oxabl.toml"), "SENTINEL\n").unwrap();
    let (code_df, stdout_df, _) = run_text(init(root).args(["--dry-run", "--force"]));
    assert_eq!(code_df, Some(0));
    assert_eq!(stdout_df.trim(), "would replace oxabl.toml");
    assert_eq!(
        fs::read_to_string(root.join("oxabl.toml")).unwrap(),
        "SENTINEL\n"
    );

    // --stdout on existing file exits 0, notes existing, leaves file untouched
    let (code_se, stdout_se, stderr_se) = run_text(init(root).arg("--stdout"));
    assert_eq!(code_se, Some(0));
    assert!(
        stderr_se.contains("exists and was not changed"),
        "stderr: {stderr_se}"
    );
    WorkspaceConfig::from_toml(&stdout_se).unwrap();
    assert_eq!(
        fs::read_to_string(root.join("oxabl.toml")).unwrap(),
        "SENTINEL\n"
    );
}

#[test]
fn conflicting_flags_and_invalid_targets_exit_two() {
    let tmp = TempDir::new().unwrap();
    let root = tmp.path();

    for args in [
        &["--stdout", "--force"][..],
        &["--stdout", "--dry-run"][..],
        &["--from", "x", "--no-import"][..],
        &["--profile", "x", "--no-import"][..],
    ] {
        let (code, _, _) = run_text(init(root).args(args));
        assert_eq!(code, Some(2), "args {args:?}");
        assert!(!root.join("oxabl.toml").exists());
    }

    // Missing dir and file-as-dir
    let (code_m, _, stderr_m) = run_text(init(root).arg("missing-dir"));
    assert_eq!(code_m, Some(2));
    assert!(
        stderr_m.contains("is not a directory"),
        "stderr: {stderr_m}"
    );

    write_file(&root.join("a-file"), "hi");
    let (code_f, _, stderr_f) = run_text(init(root).arg("a-file"));
    assert_eq!(code_f, Some(2));
    assert!(
        stderr_f.contains("is not a directory"),
        "stderr: {stderr_f}"
    );

    // oxabl.toml is a directory: refused with and without --force
    fs::create_dir(root.join("oxabl.toml")).unwrap();
    let (code_dir1, _, stderr_dir1) = run_text(&mut init(root));
    assert_eq!(code_dir1, Some(2));
    assert!(
        stderr_dir1.contains("is a directory"),
        "stderr: {stderr_dir1}"
    );
    let (code_dir2, _, stderr_dir2) = run_text(init(root).arg("--force"));
    assert_eq!(code_dir2, Some(2));
    assert!(
        stderr_dir2.contains("is a directory"),
        "stderr: {stderr_dir2}"
    );
}

#[test]
fn init_subdirectory_writes_inside_sub_with_relative_paths() {
    let tmp = TempDir::new().unwrap();
    let root = tmp.path();
    write_file(&root.join("sub/src/hello.p"), "MESSAGE \"hi\".\n");

    let (code, stdout, stderr) = run_text(init(root).arg("sub"));
    assert_eq!(code, Some(0), "stderr: {stderr}");
    assert_eq!(
        stdout.trim(),
        format!("created {}", Path::new("sub").join("oxabl.toml").display())
    );
    let config = WorkspaceConfig::from_path(&root.join("sub")).unwrap();
    assert_eq!(config.workspace.name, "sub");
    assert_eq!(
        config.workspace.sources.directories,
        [std::path::PathBuf::from("src")]
    );
}

// ===========================================================================
// Sources: openedge-project.json, profiles, .propath, plain scan, --from
// ===========================================================================

const SAMPLE_PROJECT_JSON: &str = r#"{
  // Riverside project with comments and secrets
  "artifactId": "sports-demo",
  "version": "1.0",
  "charset": "iso8859-1",
  "oeversion": "12.8",
  "buildDirectory": "build/r",
  "extraParameters": "-U admin -P hunter2",
  "buildPath": [
    { "type": "source", "path": "src/app", "excludes": "gen/**" },
    { "type": "source", "path": "src/shared" },
    { "type": "propath", "path": "${DLC}/tty/netlib/OpenEdge.Net.pl" },
    { "type": "propath", "path": "/opt/shared/inc" }
  ],
  "dbConnections": [
    {
      "name": "sp2k",
      "schemaFile": "dump/sp2k.df",
      "connect": "-db sp2k -U admin -P hunter2"
    }
  ]
}
"#;

const EXPECTED_PROJECT_TOML: &str = r#"# oxabl.toml: written by `oxabl init` from openedge-project.json (profile "default").
# Review it, then commit it. Paths are relative to this file.
# Keys: https://docs.oxabl.org/toolchain/configure/oxabl-toml/ (`oxabl schema` prints the JSON Schema).

[workspace]
name = "sports-demo"

[workspace.sources]
# Directories that hold compile units (.p, .w, .cls, .v). Without the key: all of them.
directories = [
    "src/app",
    "src/shared",
]
# The PROPATH, in search order.
include_paths = [
    "src/app",
    "src/shared",
    "$DLC/tty/netlib/OpenEdge.Net.pl",
    # "/opt/shared/inc",  # a path outside the project
]
exclude = [
    "src/app/gen/**",
]
encoding = "iso-8859-1"
# "$DLC/..." entries resolve under the OpenEdge installation of each machine.
# Set OXABL_DLC_SOURCES there. Do not commit a path of one machine.
# dlc = "/usr/dlc"

[workspace.schema]
# One .df dump for each database. The file name is the logical database name.
files = [
    "dump/sp2k.df",
]

[workspace.preprocessor]
# The OpenEdge version the code compiles with: what PROVERSION gives.
proversion = "12.8"
# Logical database names, in the order of connection.
databases = [
    "sp2k",
]

# To compile with `oxabl build`, remove the '#' and check each line.
# oxabl owns the output directory: it must be empty at the first build.
# The databases connect through the .pf of the worker command.
# [build]
# output = "build/r"
#
# [build.workers]
# command = ["_progres", "-b", "-q", "-pf", "build.pf", "-p", "{program}"]
"#;

#[test]
fn openedge_project_json_imports_cleanly_redacts_secrets_and_works_with_check_and_build() {
    let tmp = TempDir::new().unwrap();
    let root = tmp.path();
    write_file(&root.join("openedge-project.json"), SAMPLE_PROJECT_JSON);
    write_file(&root.join(".propath"), "<propath/>");
    write_file(&root.join("src/app/hello.p"), "MESSAGE \"hello\".\n");
    fs::create_dir_all(root.join("src/shared")).unwrap();
    write_file(&root.join("dump/sp2k.df"), "");

    let (code, stdout, stderr) = run_text(&mut init(root));
    assert_eq!(code, Some(0), "stderr: {stderr}");
    assert_eq!(stdout.trim(), "created oxabl.toml");
    assert!(
        stderr.contains(".propath also found and not read"),
        "stderr: {stderr}"
    );
    assert!(!stdout.contains("hunter2"));
    assert!(!stderr.contains("hunter2"));

    let actual = fs::read_to_string(root.join("oxabl.toml")).unwrap();
    assert_eq!(actual, EXPECTED_PROJECT_TOML);
    assert!(!actual.contains("hunter2"));

    // Round-trip through `oxabl check` (must not exit 2).
    let (check_code, _, check_stderr) = run_text(oxabl(root).args(["check", "."]));
    assert_ne!(check_code, Some(2), "check stderr: {check_stderr}");

    // Round-trip through `oxabl build --print-config` on Unix.
    #[cfg(unix)]
    {
        let (build_code, _, build_stderr) =
            run_text(oxabl(root).args(["build", "--print-config", "--root", "."]));
        assert_eq!(build_code, Some(0), "build stderr: {build_stderr}");
    }

    // `--from .propath` overrides detection of `openedge-project.json`.
    let (code_p, stdout_p, stderr_p) =
        run_text(init(root).args(["--from", ".propath", "--stdout"]));
    assert_eq!(code_p, Some(0), "stderr: {stderr_p}");
    assert!(stdout_p.contains("from .propath."));
}

#[test]
fn project_json_profiles_errors_and_no_import_escape_hatch() {
    let tmp = TempDir::new().unwrap();
    let root = tmp.path();
    let json = r#"{
        "name": "prof-demo",
        "oeversion": "12.8",
        "buildPath": [{ "type": "source", "path": "src" }],
        "profiles": [
            {
                "name": "V11",
                "inherits": "default",
                "value": { "oeversion": "11.7" }
            }
        ]
    }"#;
    write_file(&root.join("openedge-project.json"), json);
    fs::create_dir_all(root.join("src")).unwrap();
    write_file(&root.join(".vscode/profile.json"), r#"{"profile":"V11"}"#);

    let (c_auto, out_auto, _) = run_text(init(root).arg("--stdout"));
    let (c_flag, out_flag, _) = run_text(init(root).args(["--profile", "V11", "--stdout"]));
    let (c_def, out_def, _) = run_text(init(root).args(["--profile", "default", "--stdout"]));
    assert_eq!(c_auto, Some(0));
    assert_eq!(c_flag, Some(0));
    assert_eq!(c_def, Some(0));
    assert_eq!(out_auto, out_flag);
    assert!(out_auto.contains("proversion = \"11.7\""));
    assert!(out_def.contains("proversion = \"12.8\""));

    // Unknown profile exits 2 and lists available profiles.
    let (c_bad, _, err_bad) = run_text(init(root).args(["--profile", "nope"]));
    assert_eq!(c_bad, Some(2));
    assert!(err_bad.contains("default, V11"), "stderr: {err_bad}");
    assert!(!root.join("oxabl.toml").exists());

    // Malformed JSON exits 2 with --no-import hint, and --no-import works.
    write_file(&root.join("openedge-project.json"), "{\n  \"name\": \n}");
    let (c_mal, _, err_mal) = run_text(&mut init(root));
    assert_eq!(c_mal, Some(2));
    assert!(
        err_mal.contains("openedge-project.json"),
        "stderr: {err_mal}"
    );
    assert!(err_mal.contains("--no-import"), "stderr: {err_mal}");
    assert!(!root.join("oxabl.toml").exists());

    let (c_scan, _, err_scan) = run_text(init(root).arg("--no-import"));
    assert_eq!(c_scan, Some(0), "stderr: {err_scan}");
    assert!(err_scan.contains("source: scan of ."), "stderr: {err_scan}");
}

#[test]
fn propath_xml_imports_and_malformed_xml_reports_line() {
    let tmp = TempDir::new().unwrap();
    let root = tmp.path();
    let propath = r#"<?xml version="1.0" encoding="UTF-8" standalone="no"?>
<propath version="11.7">
    <propathentry env="all" kind="src" path="@{ROOT}\src" output="@{ROOT}\rcode" platform="All"/>
    <propathentry env="all" kind="dir" path="@{ROOT}\inc" platform="All"/>
    <propathentry env="gui" kind="con" path="com.openedge.pdt.text.GUI_LIBRARIES" platform="All"/>
</propath>
"#;
    write_file(&root.join(".propath"), propath);
    write_file(&root.join("src/a.p"), "MESSAGE \"a\".\n");
    fs::create_dir_all(root.join("inc")).unwrap();

    // --profile with .propath is an error.
    let (c_prof, _, err_prof) = run_text(init(root).args(["--profile", "x"]));
    assert_eq!(c_prof, Some(2));
    assert!(
        err_prof.contains("--profile needs an openedge-project.json"),
        "stderr: {err_prof}"
    );

    let (code, stdout, stderr) = run_text(&mut init(root));
    assert_eq!(code, Some(0), "stderr: {stderr}");
    assert_eq!(stdout.trim(), "created oxabl.toml");
    let content = fs::read_to_string(root.join("oxabl.toml")).unwrap();
    assert!(content.contains("from .propath."));
    assert!(content.contains("# proversion = \"11.7\""));
    assert!(content.contains("# output = \"rcode\""));
    let cfg = WorkspaceConfig::from_toml(&content).unwrap();
    assert_eq!(
        cfg.workspace.sources.directories,
        [std::path::PathBuf::from("src")]
    );
    assert_eq!(
        cfg.workspace.sources.include_paths,
        [
            std::path::PathBuf::from("src"),
            std::path::PathBuf::from("inc")
        ]
    );
    assert_eq!(cfg.workspace.preprocessor.proversion, None);

    let (check_code, _, check_err) = run_text(oxabl(root).args(["check", "."]));
    assert_ne!(check_code, Some(2), "check stderr: {check_err}");

    // Malformed XML reports line number.
    write_file(
        &root.join(".propath"),
        "<propath>\n  <broken/>\n</propath>\n",
    );
    let (c_bad, _, err_bad) = run_text(init(root).arg("--force"));
    assert_eq!(c_bad, Some(2));
    assert!(err_bad.contains("line 2"), "stderr: {err_bad}");
}

#[test]
fn plain_scan_and_from_outside_root() {
    let tmp = TempDir::new().unwrap();
    let proj = tmp.path().join("myshop");
    write_file(&proj.join("src/a.p"), "MESSAGE \"a\".\n");
    write_file(&proj.join("src/pkg/B.cls"), "CLASS pkg.B: END CLASS.\n");
    write_file(&proj.join("inc/c.i"), "/* include */\n");
    write_file(&proj.join("schema/shop.df"), "");
    write_file(&proj.join(".git/x.p"), "MESSAGE \"ignored\".\n");
    write_file(&proj.join("build/y.p"), "MESSAGE \"ignored\".\n");

    let (code, _, stderr) = run_text(&mut init(&proj));
    assert_eq!(code, Some(0), "stderr: {stderr}");
    let cfg = WorkspaceConfig::from_path(&proj).unwrap();
    assert_eq!(cfg.workspace.name, "myshop");
    assert_eq!(
        cfg.workspace.sources.directories,
        [std::path::PathBuf::from("src")]
    );
    assert_eq!(
        cfg.workspace.sources.include_paths,
        [
            std::path::PathBuf::from("."),
            std::path::PathBuf::from("inc"),
            std::path::PathBuf::from("src"),
        ]
    );
    assert_eq!(
        cfg.workspace.schema.files,
        [std::path::PathBuf::from("schema/shop.df")]
    );

    let (check_code, _, check_err) = run_text(oxabl(&proj).args(["check", "."]));
    assert_ne!(check_code, Some(2), "check stderr: {check_err}");
    #[cfg(unix)]
    {
        let (build_code, _, build_err) =
            run_text(oxabl(&proj).args(["build", "--print-config", "--root", "."]));
        assert_eq!(build_code, Some(0), "build stderr: {build_err}");
    }

    // --from outside DIR marks relative paths as outside the project.
    let other = tmp.path().join("other");
    write_file(
        &other.join("openedge-project.json"),
        r#"{"name":"ext","buildPath":[{"type":"source","path":"src"}]}"#,
    );
    let (c_out, out_toml, err_out) =
        run_text(init(&proj).args(["--from", "../other/openedge-project.json", "--stdout"]));
    assert_eq!(c_out, Some(0), "stderr: {err_out}");
    assert!(err_out.contains("is not below"), "stderr: {err_out}");
    let parsed = WorkspaceConfig::from_toml(&out_toml).unwrap();
    assert!(parsed.workspace.sources.directories.is_empty());
    assert!(parsed.workspace.sources.include_paths.is_empty());
}

// ===========================================================================
// Runtime discovery: DLC, PATH, OXABL_TEST_INIT_ROOTS, no process spawned
// ===========================================================================

#[test]
fn runtime_scan_uses_dlc_path_and_test_roots_without_leaking_host_paths_or_spawning() {
    let tmp = TempDir::new().unwrap();
    let proj = tmp.path().join("proj");
    fs::create_dir_all(&proj).unwrap();
    let fake_dlc = tmp.path().join("fake-dlc");
    write_file(
        &fake_dlc.join("version"),
        "OpenEdge Release 12.8.9 as of Mon Jan  1 00:00:00 EST 2026\n",
    );
    fs::create_dir_all(fake_dlc.join("src")).unwrap();

    #[cfg(unix)]
    let marker = tmp.path().join("ran");
    #[cfg(unix)]
    let fake_exe = fake_dlc.join("bin/_progres");
    #[cfg(not(unix))]
    let fake_exe = fake_dlc.join("bin/_progres.exe");

    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        write_file(
            &fake_exe,
            &format!("#!/bin/sh\necho ran > \"{}\"\n", marker.display()),
        );
        fs::set_permissions(&fake_exe, fs::Permissions::from_mode(0o755)).unwrap();
        // Prove that the trap script works. The shell reads it: to execute a
        // file that a process of another test still holds open for writing fails.
        let ran = Command::new("sh").arg(&fake_exe).status().unwrap();
        assert!(ran.success());
        assert!(marker.exists());
        fs::remove_file(&marker).unwrap();
    }
    #[cfg(not(unix))]
    write_file(&fake_exe, "");

    // 1. Found via DLC: proversion set, host path on stderr only, never in file, no spawn.
    let (code, _, stderr) = run_text(init(&proj).env("DLC", &fake_dlc));
    assert_eq!(code, Some(0), "stderr: {stderr}");
    assert!(
        stderr.contains("OpenEdge 12.8.9 found at"),
        "stderr: {stderr}"
    );
    assert!(stderr.contains("OXABL_DLC_SOURCES="), "stderr: {stderr}");
    let content = fs::read_to_string(proj.join("oxabl.toml")).unwrap();
    assert!(content.contains("proversion = \"12.8\""));
    assert!(
        !content.contains(&tmp.path().display().to_string()),
        "host path leaked into oxabl.toml:\n{content}"
    );
    #[cfg(unix)]
    assert!(!marker.exists(), "oxabl init must never execute _progres");

    // 2. --no-runtime-scan suppresses proversion and notes.
    let (c_no, out_no, err_no) = run_text(
        init(&proj)
            .env("DLC", &fake_dlc)
            .args(["--no-runtime-scan", "--stdout"]),
    );
    assert_eq!(c_no, Some(0));
    let parsed_no = WorkspaceConfig::from_toml(&out_no).unwrap();
    assert_eq!(parsed_no.workspace.preprocessor.proversion, None);
    assert!(!err_no.contains("found at"));

    // 3. Invalid DLC warns and exits 0.
    let bad_dlc = tmp.path().join("bad-dlc");
    fs::create_dir_all(&bad_dlc).unwrap();
    let (c_bad, out_bad, err_bad) = run_text(init(&proj).env("DLC", &bad_dlc).arg("--stdout"));
    assert_eq!(c_bad, Some(0));
    assert!(
        err_bad.contains("is not an OpenEdge installation"),
        "stderr: {err_bad}"
    );
    let parsed_bad = WorkspaceConfig::from_toml(&out_bad).unwrap();
    assert_eq!(parsed_bad.workspace.preprocessor.proversion, None);

    // 4. Found via OXABL_TEST_INIT_ROOTS.
    let (c_root, out_root, err_root) = run_text(
        init(&proj)
            .env("OXABL_TEST_INIT_ROOTS", &fake_dlc)
            .arg("--stdout"),
    );
    assert_eq!(c_root, Some(0));
    assert!(
        err_root.contains("an install directory"),
        "stderr: {err_root}"
    );
    assert!(out_root.contains("proversion = \"12.8\""));

    // 5. Found via PATH.
    let (c_path, out_path, err_path) = run_text(
        init(&proj)
            .env("PATH", fake_dlc.join("bin"))
            .arg("--stdout"),
    );
    assert_eq!(c_path, Some(0));
    assert!(err_path.contains("(PATH)"), "stderr: {err_path}");
    assert!(out_path.contains("proversion = \"12.8\""));

    // 6. Project oeversion beats local installation and warns on mismatch.
    write_file(
        &proj.join("openedge-project.json"),
        r#"{"name":"p","oeversion":"12.2"}"#,
    );
    let (c_mis, out_mis, err_mis) = run_text(init(&proj).env("DLC", &fake_dlc).arg("--stdout"));
    assert_eq!(c_mis, Some(0));
    assert!(out_mis.contains("proversion = \"12.2\""));
    assert!(
        err_mis.contains("the project says OpenEdge 12.2; the local installation is 12.8"),
        "stderr: {err_mis}"
    );
}

#[test]
fn bare_from_filename_non_ascii_files_and_error_sanitization() {
    let tmp = TempDir::new().unwrap();
    let root = tmp.path();
    fs::create_dir_all(root.join("sub")).unwrap();
    write_file(
        &root.join("other.json"),
        r#"{"name":"ext","dbConnections":[],"buildPath":[{"type":"source","path":"src"}]}"#,
    );

    // Bare filename in CWD with DIR in a subdirectory treats relative paths as outside.
    let (code, stdout, stderr) = run_text(init(root).args([
        "sub",
        "--from",
        "other.json",
        "--stdout",
        "--no-runtime-scan",
    ]));
    assert_eq!(code, Some(0), "stderr: {stderr}");
    assert!(stderr.contains("is not below"), "stderr: {stderr}");
    let cfg = WorkspaceConfig::from_toml(&stdout).unwrap();
    assert!(cfg.workspace.sources.directories.is_empty());
    assert!(cfg.workspace.sources.include_paths.is_empty());

    // Non-ASCII source file names never panic in scan or JSON import.
    let uni = root.join("uni");
    write_file(&uni.join("src/menü.w"), "MESSAGE \"hi\".\n");
    write_file(&uni.join("src/données.p"), "MESSAGE \"hi\".\n");
    let (c_uni, out_uni, err_uni) = run_text(init(&uni).args(["--stdout", "--no-runtime-scan"]));
    assert_eq!(c_uni, Some(0), "stderr: {err_uni}");
    WorkspaceConfig::from_toml(&out_uni).unwrap();

    // ANSI escape bytes in untrusted profile names are sanitized on stderr.
    let esc_dir = root.join("esc");
    write_file(
        &esc_dir.join("openedge-project.json"),
        "{\"name\":\"p\",\"profiles\":[{\"name\":\"a\\u001b[31mRED\",\"value\":{}}]}",
    );
    let (c_esc, _, err_esc) =
        run_text(init(&esc_dir).args(["--profile", "nope", "--no-runtime-scan"]));
    assert_eq!(c_esc, Some(2));
    assert!(!err_esc.contains('\u{001b}'), "raw ESC leaked: {err_esc:?}");

    // Dangling symlink with --force reports a clear error (Unix).
    #[cfg(unix)]
    {
        use std::os::unix::fs::symlink;
        let sym_dir = root.join("sym");
        fs::create_dir_all(&sym_dir).unwrap();
        symlink(sym_dir.join("nowhere.toml"), sym_dir.join("oxabl.toml")).unwrap();
        let (c_sym, _, err_sym) = run_text(init(&sym_dir).args(["--force", "--no-runtime-scan"]));
        assert_eq!(c_sym, Some(2));
        assert!(
            err_sym.contains("symbolic link to a file that does not exist"),
            "stderr: {err_sym}"
        );
    }
}

// ===========================================================================
// Two or more databases (`docs/design/multi-database.md`, "The configuration")
// ===========================================================================

fn stdout_of_init(dir: &Path) -> (String, String) {
    let (code, stdout, stderr) = run_text(init(dir).args(["--stdout", "--no-runtime-scan"]));
    assert_eq!(code, Some(0), "stderr: {stderr}");
    (stdout, stderr)
}

fn dump(table: &str) -> String {
    format!(
        "ADD TABLE \"{table}\"\n  LABEL \"Update\"\n\n\
         ADD FIELD \"id\" OF \"{table}\" AS integer\n  ORDER 10\n\n"
    )
}

#[test]
fn two_dumps_give_a_commented_databases_line() {
    let tmp = TempDir::new().unwrap();
    let root = tmp.path();
    write_file(&root.join("schema/stock.df"), &dump("item"));
    write_file(&root.join("schema/Ledger.df"), &dump("account"));

    let (stdout, _) = stdout_of_init(root);
    let line = "# databases = [\"Ledger\", \"stock\"]  # in connection order\n";
    assert!(stdout.contains(line), "{stdout}");
    let config = WorkspaceConfig::from_toml(&stdout).unwrap();
    assert_eq!(config.workspace.preprocessor.databases, None);

    // A stem that is no logical name would make the line wrong.
    write_file(&root.join("schema/old.stock.df"), &dump("item"));
    let (stdout_dotted, _) = stdout_of_init(root);
    assert!(!stdout_dotted.contains("databases ="), "{stdout_dotted}");

    // Removing the `#` is all that states the databases.
    let stated = stdout.replace(line, line.strip_prefix("# ").unwrap());
    let config = WorkspaceConfig::from_toml(&stated).unwrap();
    assert_eq!(
        config.workspace.preprocessor.databases,
        Some(vec!["Ledger".to_string(), "stock".to_string()])
    );
}

#[test]
fn a_delta_among_the_dumps_gives_no_databases_line() {
    for directive in [
        "UPDATE TABLE \"account\"\n  LABEL \"a\"\n",
        "rename FIELD \"id\" OF \"account\" TO \"key\"\n",
        "\u{feff}RENAME TABLE \"account\" TO \"ledger\"\n",
    ] {
        let tmp = TempDir::new().unwrap();
        let root = tmp.path();
        write_file(&root.join("schema/base.df"), &dump("account"));
        write_file(&root.join("schema/changes.df"), directive);
        let (stdout, _) = stdout_of_init(root);
        assert!(stdout.contains("schema/changes.df"), "{stdout}");
        assert!(!stdout.contains("databases ="), "{directive}: {stdout}");
    }
}

/// A project file with one `dbConnections` entry for each `(name, schema, aliases)`.
fn project_with_connections(root: &Path, connections: &[(&str, &str, &str)]) {
    let entries: Vec<String> = connections
        .iter()
        .map(|(name, schema, aliases)| {
            format!(r#"{{"name": "{name}", "schemaFile": "{schema}", "aliases": [{aliases}]}}"#)
        })
        .collect();
    for (_, schema, _) in connections {
        write_file(&root.join(schema), &dump("item"));
    }
    write_file(
        &root.join("openedge-project.json"),
        &format!(
            r#"{{"name": "p", "version": "1.0", "dbConnections": [{}]}}"#,
            entries.join(",")
        ),
    );
}

#[test]
fn two_schema_files_give_the_database_of_each_file_and_the_aliases() {
    let tmp = TempDir::new().unwrap();
    let root = tmp.path();
    project_with_connections(
        root,
        &[
            ("ledger", "db/Ledger.df", r#""app", "stock", "a.b""#),
            ("stock", "db/st.df", r#""APP""#),
            ("a/b", "db/bad.df", r#""lost""#),
        ],
    );

    let (stdout, stderr) = stdout_of_init(root);
    let config = WorkspaceConfig::from_toml(&stdout).unwrap();
    assert_eq!(
        config.workspace.preprocessor.databases,
        Some(vec!["ledger".to_string(), "stock".to_string()])
    );
    assert!(
        stdout.contains("[workspace.schema.database]\n\"db/st.df\" = \"stock\"\n\n"),
        "{stdout}"
    );
    assert!(
        stdout.contains("aliases = { app = \"ledger\" }\n"),
        "{stdout}"
    );
    assert!(
        stderr.contains("dbConnections[2].name \"a/b\" is not a logical database name"),
        "{stderr}"
    );
    for (idx, alias) in [(0, "stock"), (0, "a.b"), (1, "APP")] {
        let refused = format!("dbConnections[{idx}].aliases \"{alias}\" is not written");
        assert!(stderr.contains(&refused), "{stderr}");
    }
    // The compile still needs the startup program that makes the aliases.
    assert!(stderr.contains("CREATE ALIAS"), "{stderr}");

    write_file(&root.join("oxabl.toml"), &stdout);
    let (code, _, stderr) = run_text(oxabl(root).args(["check", "."]));
    assert_ne!(code, Some(2), "{stderr}");
    // `db/bad.df` is the file of the refused connection, so it has no database.
    let layout: Vec<&str> = (stderr.lines())
        .filter(|line| line.contains("SCHEMA004"))
        .collect();
    assert_eq!(layout.len(), 1, "{stderr}");
    assert!(
        layout[0].contains("[SCHEMA0040] `db/bad.df` maps to no database"),
        "{stderr}"
    );
}

#[test]
fn two_connections_of_one_schema_file_give_one_entry_with_both_names() {
    let tmp = TempDir::new().unwrap();
    let root = tmp.path();
    project_with_connections(
        root,
        &[("app", "db/app.df", ""), ("archive", "db/app.df", "")],
    );

    let (stdout, _) = stdout_of_init(root);
    assert!(
        stdout.contains("[workspace.schema.database]\n\"db/app.df\" = [\"app\", \"archive\"]\n"),
        "{stdout}"
    );
    assert_eq!(stdout.matches("\"db/app.df\"").count(), 2, "{stdout}");
    WorkspaceConfig::from_toml(&stdout).unwrap();
}

#[test]
fn one_schema_file_of_one_connection_gives_no_new_key() {
    let tmp = TempDir::new().unwrap();
    let root = tmp.path();
    project_with_connections(root, &[("sports", "db/other.df", r#""app""#)]);

    let (stdout, _) = stdout_of_init(root);
    assert!(!stdout.contains("aliases"), "{stdout}");
    assert!(!stdout.contains("[workspace.schema.database]"), "{stdout}");
    assert!(
        stdout.contains("databases = [\n    \"sports\",\n]"),
        "{stdout}"
    );

    // Without one name that is a logical name, `databases` is not set.
    project_with_connections(root, &[("a/b", "db/other.df", "")]);
    let (stdout, _) = stdout_of_init(root);
    assert!(!stdout.contains("databases ="), "{stdout}");
}
