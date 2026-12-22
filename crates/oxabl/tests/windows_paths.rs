//! `oxabl check` and `oxabl format --check` with the paths of Windows: a drive
//! letter, backslashes, forward slashes, a space, and names whose case differs
//! from the file's. `oxabl build` starts on Windows and says what it needs. The tests
//! of `oxabl lsp` open one root under several spellings (a drive letter in either
//! case, a percent-coded colon, a share) and check that they reach one daemon and
//! that each client gets its own spelling back.
//! The tests run on Windows only, in the `windows-binary` job.

#![cfg(windows)]

mod common;
#[path = "lsp/session.rs"]
mod session;

use std::fs;
use std::path::{Path, PathBuf};
use std::process::Command;

use serde_json::{Value, json};
use tempfile::TempDir;

/// A variable declared and never referenced: one LINT0002 at 1:17.
const UNUSED: &str = "DEFINE VARIABLE v-total AS INTEGER NO-UNDO.\n";
const CLEAN: &str = "MESSAGE \"hi\".\n";
const MIS_INDENTED: &str = "DO:\nMESSAGE \"x\".\nEND.\n";

struct Run {
    code: Option<i32>,
    stdout: String,
    stderr: String,
}

fn oxabl(args: &[&std::ffi::OsStr]) -> Run {
    let output = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .args(args)
        .env("OXABL_NO_SELF_UPDATE", "1")
        .output()
        .unwrap();
    Run {
        code: output.status.code(),
        stdout: String::from_utf8_lossy(&output.stdout).into_owned(),
        stderr: String::from_utf8_lossy(&output.stderr).into_owned(),
    }
}

fn run(command: &str, rest: &[&Path]) -> Run {
    let mut args: Vec<&std::ffi::OsStr> = vec![command.as_ref()];
    args.extend(rest.iter().map(|p| p.as_os_str()));
    oxabl(&args)
}

/// A folder with a space in its name, holding `files`.
fn project(files: &[(&str, &str)]) -> TempDir {
    let dir = TempDir::new().unwrap();
    let root = dir.path().join("a project");
    fs::create_dir_all(&root).unwrap();
    for (name, text) in files {
        fs::write(root.join(name), text).unwrap();
    }
    dir
}

#[test]
fn a_path_with_a_drive_letter_and_backslashes_is_checked() {
    let dir = project(&[("unused.p", UNUSED)]);
    let file = dir.path().join("a project").join("unused.p");
    let text = file.display().to_string();
    assert!(text.contains(":\\") && text.contains('\\'), "{text}");

    let result = run("check", &[&file]);

    assert_eq!(result.code, Some(1), "{}{}", result.stdout, result.stderr);
    assert!(result.stdout.contains("LINT0002"), "{}", result.stdout);
    assert!(result.stdout.contains("unused.p:1:17"), "{}", result.stdout);
}

#[test]
fn forward_slashes_and_mixed_separators_reach_the_same_file() {
    let dir = project(&[("unused.p", UNUSED)]);
    let file = dir.path().join("a project").join("unused.p");
    let slashes = file.display().to_string().replace('\\', "/");
    let mixed = {
        let text = file.display().to_string();
        let last = text.rfind('\\').unwrap();
        format!("{}/{}", &text[..last], &text[last + 1..])
    };

    for spelling in [slashes, mixed] {
        let result = run("check", &[Path::new(&spelling)]);

        assert_eq!(
            result.code,
            Some(1),
            "{spelling}: {}{}",
            result.stdout,
            result.stderr
        );
        assert!(
            result.stdout.contains("unused.p:1:17"),
            "{spelling}: {}",
            result.stdout
        );
    }
}

#[test]
fn a_folder_is_walked_through_its_drive_letter_path() {
    let dir = project(&[("a.p", CLEAN), ("b.p", CLEAN)]);
    let root = dir.path().join("a project");

    let result = run("check", &[&root]);

    assert_eq!(result.code, Some(0), "{}{}", result.stdout, result.stderr);
    assert!(
        result.stdout.contains("checked 2 files"),
        "{}",
        result.stdout
    );
}

#[test]
fn a_name_in_another_case_reaches_the_file() {
    let dir = project(&[("Unused.p", UNUSED)]);
    let file = dir.path().join("a project").join("UNUSED.P");

    let result = run("check", &[&file]);

    assert_eq!(result.code, Some(1), "{}{}", result.stdout, result.stderr);
    assert!(result.stdout.contains("LINT0002"), "{}", result.stdout);
}

#[test]
fn an_include_is_found_when_its_name_has_another_case() {
    let config = "[workspace]\nname = \"t\"\n[workspace.sources]\ninclude_paths = [\".\"]\n";
    let dir = project(&[
        ("main.p", "{Inc.I}\n"),
        ("inc.i", CLEAN),
        ("oxabl.toml", config),
    ]);
    let root = dir.path().join("a project");

    let result = run("check", &[&root.join("main.p")]);

    assert_eq!(result.code, Some(0), "{}{}", result.stdout, result.stderr);
    assert!(!result.stdout.contains("PREPROC"), "{}", result.stdout);
    assert!(!result.stderr.contains("PREPROC"), "{}", result.stderr);
}

#[test]
fn format_check_reads_a_windows_path_and_reports_drift_by_exit_code() {
    let dir = project(&[("clean.p", CLEAN), ("messy.p", MIS_INDENTED)]);
    let root = dir.path().join("a project");

    let clean = run("format", &[Path::new("--check"), &root.join("clean.p")]);
    let messy = run("format", &[Path::new("--check"), &root.join("messy.p")]);

    assert_eq!(clean.code, Some(0), "{}{}", clean.stdout, clean.stderr);
    assert_eq!(messy.code, Some(1), "{}{}", messy.stdout, messy.stderr);
    assert_eq!(
        fs::read_to_string(root.join("messy.p")).unwrap(),
        MIS_INDENTED
    );
}

#[test]
fn explain_reads_a_windows_path() {
    let dir = project(&[("find.p", "FIND FIRST customer NO-LOCK NO-ERROR.\n")]);
    let file = dir.path().join("a project").join("find.p");

    let result = run("explain", &[&file]);

    assert_eq!(result.code, Some(0), "{}{}", result.stdout, result.stderr);
    assert!(
        result.stdout.contains("read ?:customer no-lock"),
        "{}",
        result.stdout
    );
}

#[test]
fn build_runs_on_windows_and_asks_for_its_worker_command() {
    // `build` exits with 2, the code of its start errors, and says what the project lacks.
    // It does not send the person to another system: it runs here.
    let dir = project(&[("oxabl.toml", "[workspace]\nname = \"t\"\n")]);
    let root = dir.path().join("a project");

    let result = oxabl(&["build".as_ref(), "--root".as_ref(), root.as_os_str()]);

    assert_eq!(result.code, Some(2), "{}", result.stderr);
    assert!(
        result.stderr.contains("worker command"),
        "{}",
        result.stderr
    );
    assert!(!result.stderr.contains("WSL"), "{}", result.stderr);
    assert!(
        !result.stderr.contains("not available on Windows"),
        "{}",
        result.stderr
    );
}

/// The paths and names that the daemon, the language server and the registry
/// build from a workspace root. Each one reads the root the same way on every
/// system, so the cases of the text are pure functions, and the cases of the
/// disk run here on a real drive.
mod root_names {
    use oxabl_daemon_protocol::{flatten_root_windows, pipe_name_for};
    use oxabl_lsp::uri::{format_file_uri_windows, parse_file_uri_windows};

    use super::*;

    #[test]
    fn a_canonical_path_has_no_verbatim_prefix() {
        let dir = project(&[("unused.p", UNUSED)]);
        let file = dir.path().join("a project").join("unused.p");

        let canonical = oxabl_common::canonical_path(&file).unwrap();
        let text = canonical.to_str().unwrap();

        assert!(!text.starts_with(r"\\?\"), "{text}");
        assert!(
            text.as_bytes()[1] == b':' || text.starts_with(r"\\"),
            "{text}"
        );
        assert_eq!(
            oxabl_common::strip_verbatim_prefix(&fs::canonicalize(&file).unwrap()),
            canonical
        );
    }

    #[test]
    fn dot_segments_and_forward_slashes_reach_one_canonical_path() {
        let dir = project(&[("unused.p", UNUSED)]);
        let root = dir.path().join("a project");
        let direct = oxabl_common::canonical_path(root.join("unused.p")).unwrap();
        let dotted = format!("{}/./../a project/unused.p", root.display()).replace('\\', "/");

        assert_eq!(
            oxabl_common::canonical_path(Path::new(&dotted)).unwrap(),
            direct
        );
        let upper = root.display().to_string().to_ascii_uppercase();
        let shouted = Path::new(&upper).join("UNUSED.P");
        assert_eq!(oxabl_common::canonical_path(&shouted).unwrap(), direct);
    }

    #[test]
    fn a_canonical_path_goes_through_a_uri_and_back() {
        let dir = project(&[("unused.p", UNUSED)]);
        let file = dir.path().join("a project").join("unused.p");
        let canonical = oxabl_common::canonical_path(&file).unwrap();
        let text = canonical.to_str().unwrap();

        let uri = format_file_uri_windows(text).unwrap();

        assert!(uri.starts_with("file:///"), "{uri}");
        assert!(uri.contains("a%20project/unused.p"), "{uri}");
        assert!(!uri.contains("%5C") && !uri.contains("%3F"), "{uri}");
        assert_eq!(parse_file_uri_windows(&uri).as_deref(), Some(text));
    }

    #[test]
    fn the_uris_of_a_drive_and_of_a_share_read_and_write_back() {
        let drive = "file:///c%3A/work/foo%20bar.p";
        assert_eq!(
            parse_file_uri_windows(drive).as_deref(),
            Some(r"C:\work\foo bar.p")
        );
        assert_eq!(
            parse_file_uri_windows("file:///C:/work/a.p").as_deref(),
            Some(r"C:\work\a.p")
        );
        assert_eq!(
            format_file_uri_windows(r"C:\work\foo bar.p").as_deref(),
            Some(drive)
        );

        let share = "file://fileserver/erp/src/a.p";
        assert_eq!(
            parse_file_uri_windows(share).as_deref(),
            Some(r"\\fileserver\erp\src\a.p")
        );
        assert_eq!(
            format_file_uri_windows(r"\\fileserver\erp\src\a.p").as_deref(),
            Some(share)
        );
    }

    #[test]
    fn a_verbatim_path_never_leaks_its_prefix_into_a_uri() {
        assert_eq!(
            format_file_uri_windows(r"\\?\C:\work\a.p").as_deref(),
            Some("file:///c%3A/work/a.p")
        );
        assert_eq!(
            format_file_uri_windows(r"\\?\UNC\fileserver\erp\a.p").as_deref(),
            Some("file://fileserver/erp/a.p")
        );
    }

    #[test]
    fn one_root_has_one_registration_stem_and_one_pipe_name() {
        let spellings = [
            r"C:\Work\App",
            r"c:\work\app",
            r"C:/Work/App/",
            r"\\?\C:\Work\App",
        ];
        let stem = flatten_root_windows(spellings[0]);
        let dir = Path::new(r"C:\Users\x\AppData\Local\oxabl\daemon");
        let pipe = pipe_name_for("S-1-5-21-1-2-3-1001", dir, Path::new(spellings[0]));

        for spelling in spellings {
            assert_eq!(flatten_root_windows(spelling), stem, "{spelling}");
            assert_eq!(
                pipe_name_for("S-1-5-21-1-2-3-1001", dir, Path::new(spelling)),
                pipe,
                "{spelling}"
            );
        }
        assert_eq!(stem.len(), 16);
        assert!(stem.bytes().all(|byte| byte.is_ascii_hexdigit()), "{stem}");
        assert!(pipe.starts_with(r"\\.\pipe\oxabl-"), "{pipe}");
        assert!(pipe.len() < 256, "{pipe}");
        for illegal in [':', '?', '%', '/'] {
            assert!(!stem.contains(illegal), "{stem}");
        }
        assert_ne!(
            pipe,
            pipe_name_for("S-1-5-21-1-2-3-1002", dir, Path::new(spellings[0]))
        );
    }
}

/// `oxabl lsp` with the roots of Windows: one daemon for the spellings of one root, a share, and
/// include paths with backslashes.
mod lsp {
    use super::session::{Launch, Session, file_uri};
    use super::*;

    const CONFIG: &str = "[workspace]\nname = \"win\"\n\
        [workspace.sources]\ninclude_paths = [\".\"]\n";

    /// Declares `gcShared`, which the program uses.
    const DEFS: &str = "DEFINE VARIABLE gcShared AS CHARACTER NO-UNDO.\n";

    fn program(reference: &str) -> String {
        format!(
            "{{{reference}}}\nDEFINE VARIABLE iCount AS INTEGER NO-UNDO.\n\
             iCount = 1.\ngcShared = \"x\".\n"
        )
    }

    fn canonical(path: &Path) -> PathBuf {
        oxabl_common::canonical_path(path).unwrap()
    }

    /// A workspace in a folder with a space in its name. The root is the canonical path, the
    /// form with the long names and the drive letter as the system gives it.
    fn workspace(reference: &str) -> (TempDir, PathBuf) {
        let dir = project(&[
            ("oxabl.toml", CONFIG),
            ("main.p", &program(reference)),
            ("defs.i", DEFS),
        ]);
        let root = canonical(&dir.path().join("a project"));
        fs::create_dir_all(root.join("sub")).unwrap();
        fs::write(root.join("sub").join("defs.i"), DEFS).unwrap();
        (dir, root)
    }

    /// The registrations a daemon wrote under `runtime`: one file for each daemon.
    fn registrations(runtime: &Path) -> usize {
        fs::read_dir(runtime.join("oxabl").join("daemon"))
            .map(|entries| {
                entries
                    .flatten()
                    .filter(|entry| entry.path().extension().is_some_and(|ext| ext == "json"))
                    .count()
            })
            .unwrap_or(0)
    }

    /// The spelling of a root as VS Code sends it: a lower case drive letter and a percent
    /// coded colon.
    fn vscode_uri(root: &Path) -> String {
        let text = root.display().to_string().replace('\\', "/");
        let (drive, rest) = text.split_at(1);
        format!("file:///{}%3A{}", drive.to_ascii_lowercase(), &rest[1..]).replace(' ', "%20")
    }

    /// The names of the document symbols of `main.p`, asked for under the spelling `root`.
    fn symbols(session: &mut Session, root: &Path, reference: &str) -> String {
        let main = root.join("main.p");
        session.open(&main, &program(reference));
        let answer = session.request(
            "textDocument/documentSymbol",
            json!({"textDocument": {"uri": file_uri(&main)}}),
        );
        answer["result"].to_string()
    }

    /// The `uri` of each place that `textDocument/definition` gives for `gcShared`.
    fn definition_uris(session: &mut Session, root: &Path, reference: &str) -> Vec<String> {
        let main = root.join("main.p");
        let text = program(reference);
        let line = text
            .lines()
            .position(|l| l.starts_with("gcShared"))
            .unwrap();
        session.open(&main, &text);
        let answer = session.request(
            "textDocument/definition",
            json!({
                "textDocument": {"uri": file_uri(&main)},
                "position": {"line": line, "character": 2}
            }),
        );
        let found = match &answer["result"] {
            Value::Array(places) => places.clone(),
            Value::Null => Vec::new(),
            place => vec![place.clone()],
        };
        found
            .iter()
            .filter_map(|place| place["uri"].as_str().map(str::to_owned))
            .collect()
    }

    #[test]
    fn a_drive_root_in_two_cases_and_a_percent_coded_uri_reach_one_daemon() {
        let (_dir, root) = workspace("defs.i");
        let lower = PathBuf::from(root.display().to_string().to_ascii_lowercase());
        assert_ne!(root, lower, "the two spellings differ");
        let runtime = TempDir::new().unwrap();
        let runtime_path = canonical(runtime.path());
        let launch = || Launch {
            runtime: Some(&runtime_path),
            ..Launch::default()
        };

        let (mut first, _) =
            Session::launch_with(&root, json!({}), launch(), |_| {}).await_initialize();
        let (mut second, _) =
            Session::launch_with(&lower, json!({}), launch(), |_| {}).await_initialize();
        let coded = json!({"rootUri": vscode_uri(&root)});
        let (mut third, _) =
            Session::launch_with(&root, coded, launch(), |_| {}).await_initialize();

        let pid = first
            .daemon_pid()
            .expect("a daemon serves the first client");
        assert_eq!(second.daemon_pid(), Some(pid), "the lower case spelling");
        assert_eq!(third.daemon_pid(), Some(pid), "the percent coded spelling");
        assert_eq!(
            registrations(&runtime_path),
            1,
            "one registration for one root"
        );
        // Each client is served in the spelling of its own root.
        for (session, spelling) in [(&mut first, &root), (&mut second, &lower)] {
            let names = symbols(session, spelling, "defs.i");
            assert!(names.contains("iCount"), "{}: {names}", spelling.display());
        }
        let found = definition_uris(&mut second, &lower, "defs.i");
        assert_eq!(
            found,
            [file_uri(&lower.join("defs.i"))],
            "the answer to the lower case client is in its spelling"
        );
        let found = definition_uris(&mut first, &root, "defs.i");
        assert_eq!(found, [file_uri(&root.join("defs.i"))]);
        drop(third.request("shutdown", Value::Null));
    }

    #[test]
    fn two_roots_that_differ_have_two_daemons() {
        // The control of the test above: one daemon for two spellings is no accident of a
        // daemon that serves every root.
        let (_one, first_root) = workspace("defs.i");
        let (_two, second_root) = workspace("defs.i");
        let runtime = TempDir::new().unwrap();
        let runtime_path = canonical(runtime.path());
        let launch = || Launch {
            runtime: Some(&runtime_path),
            ..Launch::default()
        };

        let (first, _) =
            Session::launch_with(&first_root, json!({}), launch(), |_| {}).await_initialize();
        let (second, _) =
            Session::launch_with(&second_root, json!({}), launch(), |_| {}).await_initialize();

        assert_ne!(first.daemon_pid(), second.daemon_pid());
        assert_eq!(registrations(&runtime_path), 2);
    }

    /// The administrative share of the drive of `root`, as `\\localhost\C$\...`, when the runner
    /// can reach it.
    fn share_of(root: &Path) -> Option<PathBuf> {
        let text = root.display().to_string();
        let (drive, rest) = text.split_once(":\\")?;
        if drive.len() != 1 {
            return None;
        }
        let share = PathBuf::from(format!(r"\\localhost\{drive}$\{rest}"));
        fs::metadata(share.join("main.p")).ok().map(|_| share)
    }

    #[test]
    fn a_share_root_is_served_and_answers_in_the_spelling_of_the_client() {
        let (_dir, root) = workspace("defs.i");
        let Some(share) = share_of(&root) else {
            eprintln!("skipped: the administrative share of the drive is not reachable here");
            return;
        };
        let mut session = Session::start(&share);

        let names = symbols(&mut session, &share, "defs.i");
        let found = definition_uris(&mut session, &share, "defs.i");

        assert!(names.contains("iCount"), "{names}");
        assert_eq!(
            found.len(),
            1,
            "the include that the program uses is found through the share: {found:?}"
        );
        let uri = found[0].to_ascii_lowercase();
        assert!(
            uri.starts_with("file://localhost/") && uri.ends_with("/defs.i"),
            "the answer names the share the client used: {uri}"
        );
        assert!(
            !uri.contains("%5c") && !uri.contains("%3f"),
            "no backslash and no verbatim prefix in a URI: {uri}"
        );
    }

    #[test]
    fn an_include_with_a_backslash_is_found_and_placed_in_the_include() {
        for reference in [r"sub\defs.i", "sub/defs.i", r"SUB\DEFS.I"] {
            let (_dir, root) = workspace(reference);
            let mut session = Session::start(&root);

            let found = definition_uris(&mut session, &root, reference);

            assert_eq!(found.len(), 1, "{reference}: {found:?}");
            assert_eq!(
                found[0].to_ascii_lowercase(),
                file_uri(&root.join("sub").join("defs.i")).to_ascii_lowercase(),
                "{reference}: the declaration is in the include, in the root's spelling"
            );
        }
    }
}

/// The answer of `oxabl check --json` for a CRLF, Windows-1252 source with an include on a path
/// with backslashes is the answer for the same workspace with slashes. The cases and their
/// expected values, which Linux checks too, are in `check_parity_cli.rs`; this one pins the
/// backslash spelling of the project file.
#[test]
fn a_backslash_include_path_in_the_project_file_gives_the_answer_of_the_slash_path() {
    let source = |config: &str, reference: &str| {
        let dir = TempDir::new().unwrap();
        let root = dir.path();
        fs::create_dir_all(root.join("inc").join("sub")).unwrap();
        fs::write(root.join("oxabl.toml"), config).unwrap();
        fs::write(
            root.join("main.p"),
            format!(
                "/* café */\r\n{{{reference}}}\r\nDEFINE VARIABLE v-main AS INTEGER NO-UNDO.\r\n\
                 MESSAGE v-inc.\r\n"
            ),
        )
        .unwrap();
        fs::write(
            root.join("inc").join("sub").join("defs.i"),
            "DEFINE VARIABLE v-inc AS CHARACTER NO-UNDO.\r\n",
        )
        .unwrap();
        let output = Command::new(env!("CARGO_BIN_EXE_oxabl"))
            .args(["check", "--json", "main.p"])
            .current_dir(root)
            .env("OXABL_NO_SELF_UPDATE", "1")
            .output()
            .unwrap();
        let json: Value = serde_json::from_slice(&output.stdout).unwrap_or_else(|error| {
            panic!(
                "no JSON ({error}): {}{}",
                String::from_utf8_lossy(&output.stdout),
                String::from_utf8_lossy(&output.stderr)
            )
        });
        (dir, output.status.code(), json)
    };
    let head = "[workspace]\nname = \"t\"\n[workspace.sources]\n";
    let (_a, slashes_code, slashes) =
        source(&format!("{head}include_paths = [\"inc/sub\"]\n"), "defs.i");
    let (_b, backslash_code, backslash) = source(
        &format!("{head}include_paths = [\"inc\\\\sub\"]\n"),
        "defs.i",
    );
    // The two spellings of one reference have the same length, so the offsets of the
    // findings after it are the same bytes of the same text.
    let (_c, reference_code, by_reference) =
        source(&format!("{head}include_paths = [\"inc\"]\n"), r"sub\defs.i");
    let (_d, slash_reference_code, by_slash_reference) =
        source(&format!("{head}include_paths = [\"inc\"]\n"), "sub/defs.i");

    assert_eq!(slashes_code, Some(1), "{slashes}");
    assert_eq!(slashes["preproc"], json!([]), "{slashes}");
    assert_eq!(backslash_code, slashes_code, "{backslash}");
    assert_eq!(backslash, slashes, "a backslash include path");
    assert_eq!(slash_reference_code, Some(1), "{by_slash_reference}");
    assert_eq!(
        by_slash_reference["preproc"],
        json!([]),
        "{by_slash_reference}"
    );
    assert_eq!(reference_code, slash_reference_code, "{by_reference}");
    assert_eq!(
        by_reference, by_slash_reference,
        "a backslash include reference"
    );
}
