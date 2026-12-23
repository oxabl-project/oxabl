//! End-to-end tests for the `oxabl format` subcommand (write / `--check` /
//! `--stdout`, `--style`, and `oxabl.toml [workspace.style]` discovery).
//!
//! `main.rs`'s helpers are private to the binary target, so these drive the
//! *built binary* via `CARGO_BIN_EXE_oxabl` over `tempfile` dirs. All fixtures
//! are synthetic ABL (CC-1).

use std::fs;
use std::path::Path;
use std::process::Command;

use tempfile::TempDir;

fn write(path: &Path, contents: &str) {
    if let Some(parent) = path.parent() {
        fs::create_dir_all(parent).unwrap();
    }
    fs::write(path, contents).unwrap();
}

fn oxabl() -> Command {
    Command::new(env!("CARGO_BIN_EXE_oxabl"))
}

/// A mis-indented but valid DO block; `default_base` fixes the indentation.
const MIS_INDENTED: &str = "DO:\nMESSAGE \"x\".\nEND.\n";
/// The `default_base` (4-space) formatting of [`MIS_INDENTED`].
const FORMATTED_4: &str = "DO:\n    MESSAGE \"x\".\nEND.\n";

#[test]
fn write_mode_reformats_then_is_idempotent() {
    let tmp = TempDir::new().unwrap();
    let file = tmp.path().join("a.p");
    write(&file, MIS_INDENTED);

    // First run rewrites the file, exit 0.
    let out = oxabl().arg("format").arg(&file).output().unwrap();
    assert!(out.status.success(), "expected exit 0 on write");
    assert_eq!(fs::read_to_string(&file).unwrap(), FORMATTED_4);

    // Second run is a no-op (idempotent), exit 0, file unchanged.
    let out2 = oxabl().arg("format").arg(&file).output().unwrap();
    assert!(out2.status.success());
    assert_eq!(fs::read_to_string(&file).unwrap(), FORMATTED_4);
}

/// The file is replaced through a temporary file, so another name for the old
/// inode keeps the old text: the write is not a truncate and a refill.
#[test]
fn write_mode_replaces_the_file_through_a_temporary_file() {
    let tmp = TempDir::new().unwrap();
    let file = tmp.path().join("a.p");
    write(&file, MIS_INDENTED);
    let other_name = tmp.path().join("link.p");
    fs::hard_link(&file, &other_name).unwrap();

    let out = oxabl().arg("format").arg(&file).output().unwrap();
    assert!(out.status.success(), "{out:?}");
    assert_eq!(fs::read_to_string(&file).unwrap(), FORMATTED_4);
    assert_eq!(fs::read_to_string(&other_name).unwrap(), MIS_INDENTED);
}

/// A read-only file is refused, as a write in place would refuse it.
#[cfg(unix)]
#[test]
fn write_mode_refuses_a_read_only_file() {
    use std::os::unix::fs::PermissionsExt;
    let tmp = TempDir::new().unwrap();
    let file = tmp.path().join("a.p");
    write(&file, MIS_INDENTED);
    fs::set_permissions(&file, fs::Permissions::from_mode(0o444)).unwrap();

    let out = oxabl().arg("format").arg(&file).output().unwrap();
    assert_eq!(out.status.code(), Some(1), "{out:?}");
    assert_eq!(fs::read_to_string(&file).unwrap(), MIS_INDENTED);
}

#[test]
fn check_nonconforming_exits_1_and_does_not_modify() {
    let tmp = TempDir::new().unwrap();
    let file = tmp.path().join("a.p");
    write(&file, MIS_INDENTED);

    let out = oxabl()
        .arg("format")
        .arg(&file)
        .arg("--check")
        .output()
        .unwrap();
    assert_eq!(
        out.status.code(),
        Some(1),
        "non-conforming --check → exit 1"
    );
    // File must not be touched, and nothing is printed to stdout.
    assert_eq!(fs::read_to_string(&file).unwrap(), MIS_INDENTED);
    assert!(out.stdout.is_empty(), "--check writes nothing to stdout");
}

#[test]
fn check_conforming_exits_0() {
    let tmp = TempDir::new().unwrap();
    let file = tmp.path().join("a.p");
    write(&file, FORMATTED_4);

    let out = oxabl()
        .arg("format")
        .arg(&file)
        .arg("--check")
        .output()
        .unwrap();
    assert!(out.status.success(), "conforming --check → exit 0");
    assert_eq!(fs::read_to_string(&file).unwrap(), FORMATTED_4);
    assert!(out.stdout.is_empty());
}

#[test]
fn stdout_prints_and_leaves_disk_unchanged() {
    let tmp = TempDir::new().unwrap();
    let file = tmp.path().join("a.p");
    write(&file, MIS_INDENTED);

    let out = oxabl()
        .arg("format")
        .arg(&file)
        .arg("--stdout")
        .output()
        .unwrap();
    assert!(out.status.success());
    assert_eq!(String::from_utf8_lossy(&out.stdout), FORMATTED_4);
    // Disk is untouched by --stdout.
    assert_eq!(fs::read_to_string(&file).unwrap(), MIS_INDENTED);
}

#[test]
fn directory_formats_every_abl_file_and_ignores_others() {
    let tmp = TempDir::new().unwrap();
    let root = tmp.path();
    write(&root.join("a.p"), MIS_INDENTED);
    write(&root.join("sub").join("b.cls"), MIS_INDENTED);
    // A non-ABL file must be left alone.
    let readme = root.join("README.md");
    write(&readme, MIS_INDENTED);

    let out = oxabl().arg("format").arg(root).output().unwrap();
    assert!(out.status.success());
    assert_eq!(fs::read_to_string(root.join("a.p")).unwrap(), FORMATTED_4);
    assert_eq!(
        fs::read_to_string(root.join("sub").join("b.cls")).unwrap(),
        FORMATTED_4
    );
    // README is not an ABL extension → untouched.
    assert_eq!(fs::read_to_string(&readme).unwrap(), MIS_INDENTED);
}

#[test]
fn parse_error_bails_unchanged_and_reports_write_mode() {
    let tmp = TempDir::new().unwrap();
    let file = tmp.path().join("bad.p");
    // An unterminated DO block (no matching END) in a text that has another END
    // → parse errors → bail.
    let bad = "DO:\nEND.\nDO:\n  MESSAGE \"hi\".\n";
    write(&file, bad);

    let out = oxabl().arg("format").arg(&file).output().unwrap();
    // A bail is not a failure in write mode (KTD5).
    assert!(
        out.status.success(),
        "bail is not a hard failure in write mode"
    );
    // File left byte-for-byte unchanged (R7.1b).
    assert_eq!(fs::read_to_string(&file).unwrap(), bad);
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(
        stderr.contains("parse errors"),
        "bail reason should be reported to stderr, got:\n{stderr}"
    );
}

/// `--stdout` emits the **original** bytes on both leave-it-alone arms, so a
/// caller piping through `oxabl format --stdout` never loses a file it could not
/// reformat. Only the reformatted arm carries new bytes.
#[test]
fn stdout_emits_original_bytes_on_unchanged_and_on_a_refusal() {
    let tmp = TempDir::new().unwrap();

    // Already conforming: the pipeline answers `Unchanged`, which carries no
    // bytes of its own.
    let good = tmp.path().join("good.p");
    write(&good, FORMATTED_4);
    let out = oxabl()
        .arg("format")
        .arg(&good)
        .arg("--stdout")
        .output()
        .unwrap();
    assert!(out.status.success());
    assert_eq!(String::from_utf8_lossy(&out.stdout), FORMATTED_4);

    // A refusal (unterminated DO → parse errors): still the original bytes, and
    // still exit 0 — declining is expected behavior, not a failure.
    let bad_source = "DO:\nEND.\nDO:\n  MESSAGE \"hi\".\n";
    let bad = tmp.path().join("bad.p");
    write(&bad, bad_source);
    let out = oxabl()
        .arg("format")
        .arg(&bad)
        .arg("--stdout")
        .output()
        .unwrap();
    assert!(out.status.success(), "a refusal is neutral: {out:?}");
    assert_eq!(String::from_utf8_lossy(&out.stdout), bad_source);
    assert!(
        String::from_utf8_lossy(&out.stderr).contains("parse errors"),
        "the reason still goes to stderr: {out:?}"
    );
    assert_eq!(fs::read_to_string(&bad).unwrap(), bad_source);
}

#[test]
fn batch_continues_past_a_bailing_file() {
    // KTD4 non-abort guarantee: a file that cannot be formatted (here a parse
    // error, sharing the format_one bail/continue path with the lexer-panic
    // guard) must not abort the walk — the valid files are still formatted.
    let tmp = TempDir::new().unwrap();
    let root = tmp.path();
    write(&root.join("a_good.p"), MIS_INDENTED);
    write(
        &root.join("b_bad.p"),
        "DO:\nEND.\nDO:\n  MESSAGE \"unterminated\".\n",
    );
    write(&root.join("c_good.p"), MIS_INDENTED);

    let out = oxabl().arg("format").arg(root).output().unwrap();
    assert!(out.status.success());
    // Both valid files formatted despite the bad file between/around them.
    assert_eq!(
        fs::read_to_string(root.join("a_good.p")).unwrap(),
        FORMATTED_4
    );
    assert_eq!(
        fs::read_to_string(root.join("c_good.p")).unwrap(),
        FORMATTED_4
    );
    // The bad file is untouched and reported.
    assert_eq!(
        fs::read_to_string(root.join("b_bad.p")).unwrap(),
        "DO:\nEND.\nDO:\n  MESSAGE \"unterminated\".\n"
    );
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(stderr.contains("b_bad.p"), "bailing file must be reported");
}

#[test]
fn check_treats_bail_as_no_change() {
    // A directory with one bailing file and one already-conforming file: --check
    // must exit 0 (the bail counts as "no change", the good file conforms).
    let tmp = TempDir::new().unwrap();
    let root = tmp.path();
    write(&root.join("good.p"), FORMATTED_4);
    write(&root.join("bad.p"), "DO:\nEND.\nDO:\n  MESSAGE \"x\".\n");

    let out = oxabl()
        .arg("format")
        .arg(root)
        .arg("--check")
        .output()
        .unwrap();
    assert!(
        out.status.success(),
        "bail counts as no-change under --check → exit 0"
    );
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(stderr.contains("bad.p"), "bail reason still reported");
}

#[test]
fn style_preset_reaches_engine() {
    // oestandards sets end_with_type: a bare END on a PROCEDURE becomes
    // `END PROCEDURE`, proving the preset reached the engine.
    let tmp = TempDir::new().unwrap();
    let file = tmp.path().join("p.p");
    write(&file, "PROCEDURE foo:\nMESSAGE \"x\".\nEND.\n");

    let out = oxabl()
        .arg("format")
        .arg(&file)
        .arg("--stdout")
        .arg("--style")
        .arg("oestandards")
        .output()
        .unwrap();
    assert!(out.status.success());
    assert!(
        String::from_utf8_lossy(&out.stdout).contains("END PROCEDURE."),
        "oestandards end_with_type should reach the engine"
    );
}

#[test]
fn style_file_path_loads() {
    let tmp = TempDir::new().unwrap();
    let root = tmp.path();
    // A file-based guide overriding indent_size to 2.
    let style = root.join("my-style.toml");
    write(&style, "indent_size = 2\n");
    let file = root.join("a.p");
    write(&file, MIS_INDENTED);

    let out = oxabl()
        .arg("format")
        .arg(&file)
        .arg("--stdout")
        .arg("--style")
        .arg(&style)
        .output()
        .unwrap();
    assert!(out.status.success());
    assert_eq!(
        String::from_utf8_lossy(&out.stdout),
        "DO:\n  MESSAGE \"x\".\nEND.\n"
    );
}

#[test]
fn bogus_style_is_usage_error_exit_2() {
    let tmp = TempDir::new().unwrap();
    let file = tmp.path().join("a.p");
    write(&file, MIS_INDENTED);

    let out = oxabl()
        .arg("format")
        .arg(&file)
        .arg("--style")
        .arg("definitely-not-a-preset")
        .output()
        .unwrap();
    assert_eq!(out.status.code(), Some(2), "unresolvable --style → exit 2");
    // The file is never touched when style resolution fails up front.
    assert_eq!(fs::read_to_string(&file).unwrap(), MIS_INDENTED);
}

#[test]
fn workspace_style_discovered_and_cli_overrides_it() {
    let tmp = TempDir::new().unwrap();
    let root = tmp.path();
    write(
        &root.join("oxabl.toml"),
        "[workspace]\nname = \"t\"\n[workspace.style]\nindent_size = 2\n",
    );
    let file = root.join("a.p");
    write(&file, MIS_INDENTED);

    // No --style: the discovered table applies (indent 2).
    let out = oxabl()
        .arg("format")
        .arg(&file)
        .arg("--stdout")
        .output()
        .unwrap();
    assert!(out.status.success());
    assert_eq!(
        String::from_utf8_lossy(&out.stdout),
        "DO:\n  MESSAGE \"x\".\nEND.\n",
        "oxabl.toml [workspace.style] indent_size=2 should apply"
    );

    // --style oestandards ignores the table (CLI wins wholesale, indent 4).
    let out2 = oxabl()
        .arg("format")
        .arg(&file)
        .arg("--stdout")
        .arg("--style")
        .arg("oestandards")
        .output()
        .unwrap();
    assert!(out2.status.success());
    assert_eq!(
        String::from_utf8_lossy(&out2.stdout),
        FORMATTED_4,
        "CLI --style must override the discovered [workspace.style] table"
    );
}

const BARE_END: &str = "PROCEDURE foo:\n    MESSAGE \"x\".\nEND.\n";
const TYPED_END: &str = "PROCEDURE foo:\n    MESSAGE \"x\".\nEND PROCEDURE.\n";

/// Format `BARE_END` in a project whose `[workspace.style]` is `table`, with
/// `extra` arguments; returns the output.
fn format_with_style_table(table: &str, extra: &[&str]) -> std::process::Output {
    let tmp = TempDir::new().unwrap();
    let root = tmp.path();
    write(
        &root.join("oxabl.toml"),
        &format!("[workspace]\nname = \"t\"\n[workspace.style]\n{table}"),
    );
    let file = root.join("a.p");
    write(&file, BARE_END);
    oxabl()
        .arg("format")
        .arg(&file)
        .arg("--stdout")
        .args(extra)
        .output()
        .unwrap()
}

#[test]
fn workspace_style_preset_seeds_the_table() {
    let out = format_with_style_table("preset = \"oestandards\"\n", &[]);
    assert!(out.status.success(), "{out:?}");
    assert_eq!(String::from_utf8_lossy(&out.stdout), TYPED_END);
}

#[test]
fn workspace_style_field_beats_its_preset() {
    let out = format_with_style_table("preset = \"oestandards\"\nend_with_type = false\n", &[]);
    assert!(out.status.success(), "{out:?}");
    assert_eq!(String::from_utf8_lossy(&out.stdout), BARE_END);
}

#[test]
fn workspace_style_without_preset_is_unchanged() {
    let out = format_with_style_table("indent_size = 4\n", &[]);
    assert!(out.status.success(), "{out:?}");
    assert_eq!(String::from_utf8_lossy(&out.stdout), BARE_END);
}

#[test]
fn workspace_style_unknown_preset_exits_2_and_names_the_valid_ones() {
    let out = format_with_style_table("preset = \"nope\"\n", &[]);
    assert_eq!(out.status.code(), Some(2), "{out:?}");
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(
        stderr.contains("oestandards") && stderr.contains("consultingwerk"),
        "{stderr}"
    );
}

/// An unknown key, a bad value and an unknown preset are reported at their own
/// line, with and without a preset (the table header is line 3).
#[test]
fn workspace_style_errors_point_at_their_own_line() {
    let cases = [
        ("indent_sise = 2\n", "line 4"),
        ("indent_size = \"x\"\n", "line 4"),
        ("preset = \"oestandards\"\nindent_sise = 2\n", "line 5"),
        ("preset = \"oestandards\"\nindent_size = \"x\"\n", "line 5"),
        ("indent_size = 2\npreset = \"nope\"\n", "line 5"),
    ];
    for (table, line) in cases {
        let out = format_with_style_table(table, &[]);
        assert_eq!(out.status.code(), Some(2), "{table}: {out:?}");
        let stderr = String::from_utf8_lossy(&out.stderr);
        assert!(
            stderr.contains(&format!("at {line}, column 1")),
            "{table}: expected {line} in {stderr}"
        );
    }
}

#[test]
fn style_flag_beats_the_preset_of_the_table() {
    // The table asks for oestandards; `--style` names a file with end_with_type off.
    let tmp = TempDir::new().unwrap();
    let style = tmp.path().join("s.toml");
    write(&style, "end_with_type = false\n");
    let out = format_with_style_table(
        "preset = \"oestandards\"\n",
        &["--style", style.to_str().unwrap()],
    );
    assert!(out.status.success(), "{out:?}");
    assert_eq!(String::from_utf8_lossy(&out.stdout), BARE_END);
}

/// A style file is a plain style guide: `preset` belongs to the table of
/// `oxabl.toml`, so the file is refused and the error names the key.
#[test]
fn style_file_takes_no_preset_key() {
    let tmp = TempDir::new().unwrap();
    let style = tmp.path().join("s.toml");
    write(&style, "preset = \"oestandards\"\n");
    let out = format_with_style_table("", &["--style", style.to_str().unwrap()]);
    assert_eq!(out.status.code(), Some(2), "{out:?}");
    assert!(String::from_utf8_lossy(&out.stderr).contains("preset"));
}

/// `format` reads no schema and reports no schema problem (D2).
///
/// The formatter takes a style and nothing else, so a `.df` it cannot use is a
/// fact it cannot act on: parsing every configured schema file per invocation
/// bought nothing but a `warning: schema:` line the caller can do nothing about,
/// on the command most likely to be run on save.
#[test]
fn format_does_no_schema_io_and_prints_no_schema_warning() {
    let tmp = TempDir::new().unwrap();
    let root = tmp.path();
    write(
        &root.join("oxabl.toml"),
        "[workspace]\nname = \"t\"\n[workspace.schema]\nfiles = [\"absent.df\"]\n\
         [workspace.style]\nindent_size = 2\n",
    );
    let file = root.join("a.p");
    write(&file, MIS_INDENTED);

    let out = oxabl()
        .arg("format")
        .arg(&file)
        .arg("--stdout")
        .output()
        .unwrap();
    let stderr = String::from_utf8_lossy(&out.stderr);

    assert!(
        !stderr.contains("schema"),
        "format must not report a schema problem it cannot act on, got:\n{stderr}"
    );
    // …and the style half of the same config still applies, so the schema-free
    // path is a narrower resolution rather than no resolution.
    assert_eq!(
        String::from_utf8_lossy(&out.stdout),
        "DO:\n  MESSAGE \"x\".\nEND.\n",
        "[workspace.style] must still be honored. stderr:\n{stderr}"
    );
}

/// `--style` short-circuits config discovery entirely (D2), so it works in a tree
/// whose `oxabl.toml` cannot be parsed: the flag names a whole guide, which
/// leaves nothing in the file for the run to need.
#[test]
fn style_flag_works_with_an_unparseable_config_present() {
    let tmp = TempDir::new().unwrap();
    let root = tmp.path();
    write(&root.join("oxabl.toml"), "this is not valid toml {{{");
    let file = root.join("a.p");
    write(&file, MIS_INDENTED);

    let out = oxabl()
        .arg("format")
        .arg(&file)
        .arg("--stdout")
        .arg("--style")
        .arg("oestandards")
        .output()
        .unwrap();
    let stderr = String::from_utf8_lossy(&out.stderr);

    assert!(out.status.success(), "stderr:\n{stderr}");
    assert_eq!(String::from_utf8_lossy(&out.stdout), FORMATTED_4);
    assert!(
        !stderr.contains("oxabl.toml"),
        "a config that is never read cannot be complained about, got:\n{stderr}"
    );
}

#[test]
fn check_and_stdout_conflict_is_usage_error() {
    let tmp = TempDir::new().unwrap();
    let file = tmp.path().join("a.p");
    write(&file, MIS_INDENTED);

    let out = oxabl()
        .arg("format")
        .arg(&file)
        .arg("--check")
        .arg("--stdout")
        .output()
        .unwrap();
    assert!(
        !out.status.success(),
        "--check and --stdout together must be a clap usage error"
    );
}

#[test]
fn stdout_on_directory_is_usage_error_exit_2() {
    let tmp = TempDir::new().unwrap();
    let root = tmp.path();
    write(&root.join("a.p"), MIS_INDENTED);

    let out = oxabl()
        .arg("format")
        .arg(root)
        .arg("--stdout")
        .output()
        .unwrap();
    assert_eq!(
        out.status.code(),
        Some(2),
        "--stdout on a directory → usage error exit 2"
    );
    // Nothing written; the file is untouched.
    assert_eq!(fs::read_to_string(root.join("a.p")).unwrap(), MIS_INDENTED);
}

#[test]
fn path_not_found_exits_2() {
    let tmp = TempDir::new().unwrap();
    let missing = tmp.path().join("nope.p");
    let out = oxabl().arg("format").arg(&missing).output().unwrap();
    assert_eq!(out.status.code(), Some(2));
}

#[test]
fn empty_directory_exits_2() {
    let tmp = TempDir::new().unwrap();
    let root = tmp.path();
    // A directory with no ABL files.
    write(&root.join("notes.txt"), "hello\n");
    let out = oxabl().arg("format").arg(root).output().unwrap();
    assert_eq!(out.status.code(), Some(2));
}

/// A tree with every kind of `format` row: files to rewrite, conforming
/// files, refusals and an unreadable file.
fn mixed_tree() -> TempDir {
    let tmp = TempDir::new().unwrap();
    let root = tmp.path();
    for i in 0..12 {
        let body = match i % 3 {
            0 => MIS_INDENTED,
            1 => FORMATTED_4,
            _ => "DO:\nEND.\nDO:\n  MESSAGE \"unterminated\".\n",
        };
        write(&root.join(format!("d{}/f{i:02}.p", i % 2)), body);
    }
    fs::write(root.join("latin1.p"), b"DISPLAY \"caf\xe9\".\n").unwrap();
    tmp
}

/// Every file under `root`, by relative path.
fn tree_contents(root: &Path) -> Vec<(String, Vec<u8>)> {
    let mut files = Vec::new();
    let mut dirs = vec![root.to_path_buf()];
    while let Some(dir) = dirs.pop() {
        for entry in fs::read_dir(dir).unwrap() {
            let path = entry.unwrap().path();
            if path.is_dir() {
                dirs.push(path);
            } else {
                let name = path.strip_prefix(root).unwrap().display().to_string();
                files.push((name, fs::read(&path).unwrap()));
            }
        }
    }
    files.sort();
    files
}

#[test]
fn a_directory_run_is_the_same_at_any_job_count() {
    for mode in [&["--check"][..], &[]] {
        let run = |jobs: &str| {
            let tmp = mixed_tree();
            let out = oxabl()
                .current_dir(tmp.path())
                .args(["format", ".", "-j", jobs])
                .args(mode)
                .output()
                .unwrap();
            // Each run has a tree of its own, which the error of the
            // unreadable file names.
            let tree = tmp.path().display().to_string();
            (
                out.status.code(),
                out.stdout,
                String::from_utf8_lossy(&out.stderr).replace(&tree, "TREE"),
                tree_contents(tmp.path()),
            )
        };
        let serial = run("1");
        assert_eq!(serial.0, Some(1), "the unreadable file fails the run");
        assert!(serial.2.contains("cannot read"));
        for jobs in ["2", "5", "64"] {
            assert_eq!(run(jobs), serial, "-j {jobs} {mode:?}");
        }
    }
}

#[test]
fn stdout_is_the_same_at_any_job_count() {
    let tmp = TempDir::new().unwrap();
    let file = tmp.path().join("a.p");
    write(&file, MIS_INDENTED);
    for jobs in ["1", "4"] {
        let out = oxabl()
            .args(["format", "--stdout", "-j", jobs])
            .arg(&file)
            .output()
            .unwrap();
        assert!(out.status.success());
        assert_eq!(String::from_utf8_lossy(&out.stdout), FORMATTED_4);
    }
}

#[test]
fn zero_jobs_is_a_usage_error() {
    let tmp = TempDir::new().unwrap();
    let file = tmp.path().join("a.p");
    write(&file, MIS_INDENTED);
    let out = oxabl()
        .args(["format", "-j", "0"])
        .arg(&file)
        .output()
        .unwrap();
    assert_eq!(out.status.code(), Some(2));
    assert_eq!(fs::read_to_string(&file).unwrap(), MIS_INDENTED);
}

/// Format `source` under `keyword_case = "Preserve"` with the expanding keyword
/// options on, twice, and return the first result after checking that the second
/// run changes nothing.
fn expand_under_preserve(source: &str) -> String {
    let tmp = TempDir::new().unwrap();
    write(
        &tmp.path().join("oxabl.toml"),
        "[workspace]\nname = \"t\"\n[workspace.style]\nkeyword_case = \"Preserve\"\n\
         keyword_abbreviation = \"AbbreviateNothing\"\nend_with_type = true\n",
    );
    let file = tmp.path().join("a.p");
    write(&file, source);
    let out = oxabl().arg("format").arg(&file).output().unwrap();
    assert!(out.status.success(), "{out:?}");
    let first = fs::read_to_string(&file).unwrap();
    let out = oxabl()
        .arg("format")
        .arg("--check")
        .arg(&file)
        .output()
        .unwrap();
    assert!(
        out.status.success(),
        "a second run changes nothing:\n{first}"
    );
    first
}

/// Under `Preserve`, a word the formatter expands or inserts takes the letter
/// case of the token it replaces or follows: a lowercase file stays lowercase,
/// an uppercase one stays uppercase, and a capitalised one is capitalised.
#[test]
fn preserve_keeps_the_case_of_expanded_and_inserted_words() {
    assert_eq!(
        expand_under_preserve("def var i as int no-undo.\nprocedure foo:\n    i = 1.\nend.\n"),
        "define variable i as integer no-undo.\nprocedure foo:\n    i = 1.\nend procedure.\n"
    );
    assert_eq!(
        expand_under_preserve("DEF VAR i AS INT NO-UNDO.\nPROCEDURE foo:\n    i = 1.\nEND.\n"),
        "DEFINE VARIABLE i AS INTEGER NO-UNDO.\nPROCEDURE foo:\n    i = 1.\nEND PROCEDURE.\n"
    );
    assert_eq!(
        expand_under_preserve("Def Var i As Int No-undo.\nProcedure foo:\n    i = 1.\nEnd.\n"),
        "Define Variable i As Integer No-undo.\nProcedure foo:\n    i = 1.\nEnd Procedure.\n"
    );
}

/// A file that mixes cases gets each word in the case of its own neighbour.
#[test]
fn preserve_follows_each_token_in_a_mixed_case_file() {
    assert_eq!(
        expand_under_preserve(
            "DEFINE VARIABLE i as int.\nprocedure foo:\nend.\nFUNCTION f RETURNS INT ():\n    RETURN 1.\nEND.\n"
        ),
        "DEFINE VARIABLE i as integer.\nprocedure foo:\nend procedure.\nFUNCTION f RETURNS INTEGER ():\n    RETURN 1.\nEND FUNCTION.\n"
    );
}

/// Programs whose `END` lives in an include or a macro: the text as written
/// ends inside a block, but the compiler sees the closed block. `format` must
/// not indent what follows, and `check` must not report drift for them.
const END_IN_INCLUDE: &[(&str, &str)] = &[
    (
        "do.p",
        "DEFINE VARIABLE x AS INTEGER NO-UNDO.\nDO:\n  x = 1.\n{endblk.i}\nx = 2.\nMESSAGE x.\n",
    ),
    (
        "proc.p",
        "DEFINE VARIABLE x AS INTEGER NO-UNDO.\nPROCEDURE p:\n  x = 1.\n{procend.i}\n\nPROCEDURE q:\n  x = 2.\n{procend.i}\n",
    ),
    (
        "macro.p",
        "{defs.i}\nDEFINE VARIABLE x AS INTEGER NO-UNDO.\nDO:\n  x = 1.\n{&close-it}\nx = 2.\nMESSAGE x.\n",
    ),
];

#[test]
fn a_block_closed_by_an_include_or_a_macro_is_left_alone() {
    let tmp = TempDir::new().unwrap();
    write(&tmp.path().join("endblk.i"), "END.\n");
    write(&tmp.path().join("procend.i"), "END PROCEDURE.\n");
    write(&tmp.path().join("defs.i"), "&SCOPED-DEFINE close-it END.\n");
    for (name, text) in END_IN_INCLUDE {
        write(&tmp.path().join(name), text);
    }

    for (name, text) in END_IN_INCLUDE {
        let file = tmp.path().join(name);
        let out = oxabl()
            .args(["format", "--stdout"])
            .arg(&file)
            .output()
            .unwrap();
        assert!(out.status.success(), "{name}: {out:?}");
        assert_eq!(String::from_utf8_lossy(&out.stdout), *text, "{name}");

        let out = oxabl()
            .args(["format", "--check"])
            .arg(&file)
            .output()
            .unwrap();
        assert!(
            out.status.success(),
            "{name}: format --check found drift: {out:?}"
        );

        let out = oxabl().arg("format").arg(&file).output().unwrap();
        assert!(out.status.success(), "{name}: {out:?}");
        assert_eq!(fs::read_to_string(&file).unwrap(), *text, "{name}");

        let out = oxabl()
            .current_dir(tmp.path())
            .args(["check", "-I", ".", name])
            .output()
            .unwrap();
        let stdout = String::from_utf8_lossy(&out.stdout);
        assert!(
            !stdout.contains("would be reformatted"),
            "{name}: check reports drift:\n{stdout}"
        );
    }
}
