//! `oxabl build --view` and `oxabl build --check-syntax`: one file compiled on
//! the fake AVM to show a listing, a debug list, an XREF, the preprocessed text
//! or the messages of the compiler.

use crate::common;
#[cfg(unix)]
use crate::common::wait::until;

use std::fs;
use std::io::Write;
use std::process::Stdio;
use std::time::{Duration, SystemTime};

use common::built::{Built, Run};
use serde_json::Value;

const MAIN: &str = "DEFINE VARIABLE x AS INTEGER NO-UNDO.\n{inc.i}\nx = 1.\n";
const INCLUDE: &str = "DEFINE VARIABLE y AS INTEGER NO-UNDO.\n";

fn workspace() -> Built {
    let workspace = Built::new();
    workspace.write("src/a.p", MAIN);
    workspace.write("src/inc.i", INCLUDE);
    workspace
}

fn json(run: &Run) -> Value {
    serde_json::from_str(&run.stdout).unwrap_or_else(|e| panic!("{e}: {}", run.stdout))
}

/// The bytes and the modification time of `relative`.
fn stamp(workspace: &Built, relative: &str) -> (Vec<u8>, SystemTime) {
    let path = workspace.path(relative);
    let bytes = fs::read(&path).unwrap_or_else(|e| panic!("{relative}: {e}"));
    let modified = fs::metadata(&path)
        .unwrap_or_else(|e| panic!("{relative}: {e}"))
        .modified()
        .unwrap();
    (bytes, modified)
}

/// Sets the modification time of `relative` to a fixed past time, so that a
/// rewrite is visible even on a file system with coarse timestamps.
fn age(workspace: &Built, relative: &str) {
    let time = SystemTime::UNIX_EPOCH + Duration::from_secs(1_700_000_000);
    fs::File::options()
        .write(true)
        .open(workspace.path(relative))
        .unwrap()
        .set_modified(time)
        .unwrap();
}

/// Runs the command with `text` on standard input.
fn with_stdin(workspace: &Built, args: &[&str], text: &str) -> Run {
    with_stdin_bytes(workspace, args, text.as_bytes())
}

/// Runs the command with `bytes` on standard input.
fn with_stdin_bytes(workspace: &Built, args: &[&str], bytes: &[u8]) -> Run {
    let mut child = workspace
        .command(args)
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .expect("oxabl starts");
    child.stdin.take().unwrap().write_all(bytes).unwrap();
    let output = child.wait_with_output().unwrap();
    Run {
        code: output.status.code().unwrap_or(-1),
        stdout: String::from_utf8_lossy(&output.stdout).into_owned(),
        stderr: String::from_utf8_lossy(&output.stderr).into_owned(),
    }
}

#[test]
fn the_listing_is_the_numbered_source_and_nothing_is_built() {
    let workspace = workspace();

    let run = workspace.build_with(&["--view", "listing", "src/a.p"]);

    run.succeeded();
    assert!(run.stdout.contains("PROGRESS(R) Page 1"), "{}", run.stdout);
    assert!(
        run.stdout
            .contains("      1     DEFINE VARIABLE x AS INTEGER NO-UNDO."),
        "{}",
        run.stdout
    );
    assert!(
        !workspace.exists("build/r"),
        "a view makes no r-code and no output directory"
    );
    assert_eq!(workspace.compiled(), ["view listing a.p"]);
}

#[test]
fn the_debug_list_and_the_preprocessed_text_hold_the_include() {
    let workspace = workspace();

    let debug = workspace.build_with(&["--view", "debug-list", "src/a.p"]);
    let preprocessed = workspace.build_with(&["--view", "preprocess", "src/a.p"]);

    debug.succeeded();
    preprocessed.succeeded();
    assert!(
        debug.stdout.contains("DEFINE VARIABLE y AS INTEGER"),
        "{}",
        debug.stdout
    );
    assert_eq!(
        preprocessed.stdout,
        "DEFINE VARIABLE x AS INTEGER NO-UNDO.\nDEFINE VARIABLE y AS INTEGER NO-UNDO.\n \nx = 1.\n"
    );
    assert!(!preprocessed.stdout.contains("{inc.i}"));
}

#[test]
fn an_xref_line_names_the_source_line_it_is_about() {
    let workspace = workspace();

    let run = workspace.build_with(&["--view", "xref", "--json", "src/a.p"]);

    run.succeeded();
    let view = json(&run);
    let text = view["output"].as_str().unwrap();
    assert!(text.contains(" INCLUDE inc.i"), "{text}");
    let at = text
        .lines()
        .position(|line| line.contains(" INCLUDE "))
        .unwrap();
    let link = view["links"]
        .as_array()
        .unwrap()
        .iter()
        .find(|link| link["output_line"] == at)
        .unwrap_or_else(|| panic!("no link for line {at} in {view}"));
    assert_eq!(link["file"], "src/a.p");
    assert_eq!(link["line"], 2, "the include is on line 2 of the source");
}

#[test]
fn an_xml_xref_line_names_the_source_line_it_is_about() {
    let workspace = workspace();

    let run = workspace.build_with(&["--view", "xref-xml", "--json", "src/a.p"]);

    run.succeeded();
    let view = json(&run);
    let text = view["output"].as_str().unwrap();
    assert!(text.starts_with("<?xml"), "{text}");
    let at = text
        .lines()
        .position(|line| line.contains("Reference-type=\"INCLUDE\""))
        .unwrap();
    let link = view["links"]
        .as_array()
        .unwrap()
        .iter()
        .find(|link| link["output_line"] == at)
        .unwrap_or_else(|| panic!("no link for line {at} in {view}"));
    assert_eq!(link["file"], "src/a.p");
    assert_eq!(link["line"], 2);
}

#[test]
fn check_syntax_names_the_include_file_for_a_message_in_it() {
    let workspace = workspace();
    workspace.write(
        "src/inc.i",
        "/* FAKE-FAIL */\nDEFINE VARIABLE y AS INTEGER.\n",
    );

    let run = workspace.build_with(&["--check-syntax", "--json", "src/a.p"]);

    assert_eq!(run.code, 1, "{}{}", run.stdout, run.stderr);
    let view = json(&run);
    assert_eq!(view["ok"], false);
    let messages = view["messages"].as_array().unwrap();
    assert_eq!(messages.len(), 1, "{view}");
    assert_eq!(messages[0]["file"], "src/inc.i");
    assert_eq!(messages[0]["line"], 1);
    assert_eq!(messages[0]["number"], 1234);
    assert_eq!(messages[0]["severity"], "error");
    assert_eq!(view["output"], Value::Null);
    assert!(!workspace.exists("build/r"), "check syntax makes no r-code");
}

#[test]
fn check_syntax_refuses_a_class_whose_written_name_is_not_its_compile_name_with_error_12629() {
    let workspace = workspace();
    workspace.write("src/api/Handler.cls", "CLASS Handler:\nEND CLASS.\n");

    let run = workspace.build_with(&["--check-syntax", "--json", "src/api/Handler.cls"]);

    assert_eq!(run.code, 1, "{}{}", run.stdout, run.stderr);
    let view = json(&run);
    assert_eq!(view["ok"], false, "{view}");
    assert_eq!(view["messages"][0]["number"], 12629, "{view}");
    assert_eq!(view["messages"][0]["file"], "src/api/Handler.cls", "{view}");
}

#[test]
fn check_syntax_accepts_a_class_whose_written_name_is_its_compile_name() {
    let workspace = workspace();
    workspace.write("src/pkg/Foo.cls", "CLASS pkg.Foo:\nEND CLASS.\n");

    let run = workspace.build_with(&["--check-syntax", "--json", "src/pkg/Foo.cls"]);

    run.succeeded();
    assert_eq!(json(&run)["ok"], true);
}

#[test]
fn check_syntax_prints_a_message_as_the_build_report_does() {
    let workspace = workspace();
    workspace.write("src/a.p", "/* FAKE-WARN */\nMESSAGE \"w\".\n");

    let run = workspace.build_with(&["--check-syntax", "src/a.p"]);

    run.succeeded();
    assert!(
        run.stderr.contains("warning 2345 src/a.p:1:1: FAKE-WARN"),
        "{}",
        run.stderr
    );
    assert!(
        run.stdout.contains("src/a.p: 0 errors, 1 warnings"),
        "{}",
        run.stdout
    );
}

#[test]
fn check_syntax_with_rcode_beside_the_source_is_a_full_compile() {
    let workspace = workspace();
    workspace.beside_source();
    workspace.build().succeeded();
    assert!(
        workspace.exists("src/a.r"),
        "the build wrote the r-code beside the source"
    );
    age(&workspace, "src/a.r");
    let before = stamp(&workspace, "src/a.r");
    workspace.clear_log();

    let run = workspace.build_with(&["--check-syntax", "--json", "src/a.p"]);

    run.succeeded();
    let view = json(&run);
    assert_eq!(view["ok"], true, "{view}");
    assert_eq!(view["messages"], serde_json::json!([]), "{view}");
    assert_eq!(view["output"], Value::Null, "{view}");
    assert_eq!(
        stamp(&workspace, "src/a.r"),
        before,
        "the r-code beside the source is not touched"
    );
    assert_eq!(
        workspace.compiled(),
        ["view listing a.p"],
        "check syntax compiles with LISTING, which has no error 468"
    );
}

#[test]
fn check_syntax_with_rcode_beside_the_source_reports_the_real_error() {
    let workspace = workspace();
    workspace.beside_source();
    workspace.build().succeeded();
    age(&workspace, "src/a.r");
    let before = stamp(&workspace, "src/a.r");
    workspace.write("src/a.p", "/* FAKE-FAIL */\nMESSAGE \"broken\".\n");
    workspace.clear_log();

    let run = workspace.build_with(&["--check-syntax", "--json", "src/a.p"]);

    assert_eq!(run.code, 1, "{}{}", run.stdout, run.stderr);
    let view = json(&run);
    assert_eq!(view["ok"], false, "{view}");
    let messages = view["messages"].as_array().unwrap();
    assert_eq!(messages.len(), 1, "{view}");
    assert_eq!(messages[0]["number"], 1234, "{view}");
    assert_eq!(messages[0]["file"], "src/a.p", "{view}");
    assert_eq!(
        stamp(&workspace, "src/a.r"),
        before,
        "the r-code beside the source is not touched"
    );
}

/// `[build].output` keeps the r-code in `build/r`, but a stray r-code beside
/// the source makes a bare compile abort with 468 too. The check must work in
/// this mode and leave that file alone.
#[test]
fn check_syntax_with_rcode_beside_the_source_in_output_mode() {
    let workspace = workspace();
    workspace.build().succeeded();
    fs::copy(workspace.path("build/r/a.r"), workspace.path("src/a.r")).unwrap();
    age(&workspace, "src/a.r");
    let before = stamp(&workspace, "src/a.r");
    workspace.clear_log();

    let run = workspace.build_with(&["--check-syntax", "--json", "src/a.p"]);

    run.succeeded();
    let view = json(&run);
    assert_eq!(view["ok"], true, "{view}");
    assert_eq!(view["messages"], serde_json::json!([]), "{view}");
    assert_eq!(
        stamp(&workspace, "src/a.r"),
        before,
        "the r-code beside the source is not touched"
    );
    assert_eq!(workspace.compiled(), ["view listing a.p"]);
}

#[test]
fn an_unsaved_buffer_is_compiled_and_its_messages_name_the_file() {
    let workspace = workspace();
    let buffer = "DEFINE VARIABLE x AS INTEGER NO-UNDO.\n/* FAKE-FAIL */\n{inc.i}\n";

    let run = with_stdin(
        &workspace,
        &["--check-syntax", "--stdin", "--json", "src/a.p"],
        buffer,
    );

    assert_eq!(run.code, 1, "{}{}", run.stdout, run.stderr);
    let view = json(&run);
    let messages = view["messages"].as_array().unwrap();
    assert_eq!(messages.len(), 1, "{view}");
    assert_eq!(
        messages[0]["file"], "src/a.p",
        "the shadow copy of the buffer is the file"
    );
    assert_eq!(messages[0]["line"], 2);
    assert_eq!(
        workspace.read("src/a.p"),
        MAIN,
        "the file on disk is not touched"
    );
    assert!(
        !workspace.exists(".oxabl/build/view")
            || workspace
                .path(".oxabl/build/view")
                .read_dir()
                .unwrap()
                .next()
                .is_none(),
        "the copy of the buffer is removed"
    );
}

#[test]
fn an_unsaved_buffer_shows_in_the_view() {
    let workspace = workspace();

    let run = with_stdin(
        &workspace,
        &["--view", "listing", "--stdin", "src/a.p"],
        "MESSAGE \"from the buffer\".\n",
    );

    run.succeeded();
    assert!(run.stdout.contains("from the buffer"), "{}", run.stdout);
    assert!(!run.stdout.contains("DEFINE VARIABLE"), "{}", run.stdout);
}

#[test]
fn the_view_of_a_buffer_names_the_file_and_not_the_copy_of_the_buffer() {
    let workspace = workspace();

    let listing = with_stdin(
        &workspace,
        &["--view", "listing", "--stdin", "src/a.p"],
        MAIN,
    );
    let xref = with_stdin(&workspace, &["--view", "xref", "--stdin", "src/a.p"], MAIN);

    for run in [&listing, &xref] {
        run.succeeded();
        assert!(run.stdout.contains("src/a.p"), "{}", run.stdout);
        assert!(!run.stdout.contains("shadow"), "{}", run.stdout);
        assert!(!run.stdout.contains(".oxabl"), "{}", run.stdout);
    }
}

#[test]
fn a_file_below_a_root_relative_entry_compiles_by_its_compile_name() {
    let workspace = Built::with("root_relative_include_paths = [\".\"]", "");
    workspace.write("src/sub/b.p", "MESSAGE \"b\".\n");

    let run = workspace.build_with(&["--view", "listing", "src/sub/b.p"]);

    run.succeeded();
    assert_eq!(workspace.compiled(), ["view listing b.p"]);
}

#[test]
fn a_file_that_no_propath_entry_holds_compiles_by_its_path_with_a_note() {
    let workspace = workspace();
    workspace.write("other/c.p", "MESSAGE \"c\".\n");

    let run = workspace.build_with(&["--view", "listing", "other/c.p"]);

    run.succeeded();
    assert!(run.stderr.contains("not-on-propath"), "{}", run.stderr);
    assert_eq!(workspace.compiled(), ["view listing other/c.p"]);
}

#[test]
fn a_file_outside_the_root_is_a_usage_error() {
    let workspace = workspace();
    // A real file in a directory of its own, so that the path is outside the root on every
    // system and the check is the one for a file that exists.
    let elsewhere = tempfile::tempdir().expect("a directory outside the root");
    let outside = elsewhere.path().join("outside.p");
    std::fs::write(&outside, "MESSAGE \"outside\".\n").expect("a file outside the root");

    let run = workspace.build_with(&["--check-syntax", &outside.to_string_lossy()]);

    assert_eq!(run.code, 2, "{}", run.stderr);
    assert!(
        run.stderr.contains("not below the workspace root"),
        "{}",
        run.stderr
    );
}

#[test]
fn a_view_does_not_combine_with_a_plan_and_needs_a_file() {
    let workspace = workspace();

    let plan = workspace.build_with(&["--view", "listing", "--plan", "src/a.p"]);
    let no_file = workspace.build_with(&["--view", "listing"]);
    let unknown = workspace.build_with(&["--view", "xyz", "src/a.p"]);
    let file_only = workspace.build_with(&["src/a.p"]);

    for run in [&plan, &no_file, &unknown, &file_only] {
        assert_eq!(run.code, 2, "{}", run.stderr);
    }
}

#[test]
fn a_missing_file_is_a_usage_error_and_a_missing_worker_command_too() {
    let workspace = workspace();
    let missing = workspace.build_with(&["--check-syntax", "src/none.p"]);
    assert_eq!(missing.code, 2, "{}", missing.stderr);

    workspace.write(
        "oxabl.toml",
        "[workspace]\nname = \"t\"\n[workspace.sources]\ndirectories = [\"src\"]\n",
    );
    let command = workspace.build_with(&["--check-syntax", "src/a.p"]);
    assert_eq!(command.code, 2, "{}", command.stderr);
    assert!(
        command.stderr.contains("worker command"),
        "{}",
        command.stderr
    );
}

/// Each link of the unit and each name in the XML must be the file as the
/// workspace names it: no padding, no copy of the buffer.
#[test]
fn an_xml_xref_of_a_buffer_names_the_file_exactly() {
    let workspace = workspace();

    let run = with_stdin(
        &workspace,
        &["--view", "xref-xml", "--stdin", "--json", "src/a.p"],
        MAIN,
    );

    run.succeeded();
    let view = json(&run);
    let text = view["output"].as_str().unwrap();
    assert!(text.contains("File-name=\"src/a.p\""), "{text}");
    assert!(!text.contains("shadow"), "{text}");
    let links = view["links"].as_array().unwrap();
    assert!(!links.is_empty(), "{view}");
    for link in links {
        assert!(
            link["file"] == "src/a.p" || link["file"] == "src/inc.i",
            "{link}"
        );
    }
    assert!(links.iter().any(|link| link["file"] == "src/a.p"), "{view}");
}

#[test]
fn a_text_xref_of_a_buffer_names_the_file_exactly() {
    let workspace = workspace();

    let run = with_stdin(
        &workspace,
        &["--view", "xref", "--stdin", "--json", "src/a.p"],
        MAIN,
    );

    run.succeeded();
    let view = json(&run);
    for line in view["output"].as_str().unwrap().lines() {
        assert!(!line.contains("src/a.p  "), "no padding in {line:?}");
        assert!(!line.contains("shadow"), "{line:?}");
    }
    for link in view["links"].as_array().unwrap() {
        assert!(
            link["file"] == "src/a.p" || link["file"] == "src/inc.i",
            "{link}"
        );
    }
}

#[test]
fn the_text_of_a_message_names_the_file_exactly() {
    let workspace = workspace();
    let buffer = "/* FAKE-FAIL-NAMED */\n";

    let run = with_stdin(
        &workspace,
        &["--check-syntax", "--stdin", "--json", "src/a.p"],
        buffer,
    );

    assert_eq!(run.code, 1, "{}{}", run.stdout, run.stderr);
    let view = json(&run);
    assert_eq!(view["messages"][0]["file"], "src/a.p");
    assert_eq!(
        view["messages"][0]["text"], "\"src/a.p\" was not found.",
        "the name in the text of a message is exact: {view}"
    );
}

#[test]
fn only_the_header_of_a_listing_pads_the_name() {
    let workspace = workspace();

    let run = with_stdin(
        &workspace,
        &["--view", "listing", "--stdin", "src/a.p"],
        MAIN,
    );

    run.succeeded();
    let header = run.stdout.lines().next().unwrap();
    assert!(
        header.starts_with("src/a.p ") && header.contains("PROGRESS(R) Page 1"),
        "{header:?}"
    );
    let width = header.find(char::is_numeric).unwrap();
    assert_eq!(
        width, 38,
        "the date stays in its column when the name is shorter than the copy: {header:?}"
    );
}

#[test]
fn the_bytes_of_standard_input_reach_the_compiler_unchanged() {
    let workspace = workspace();
    workspace.set_environment(&serde_json::json!({"env": {"cpstream": "ISO8859-1"}}));

    let run = with_stdin_bytes(
        &workspace,
        &["--view", "preprocess", "--stdin", "src/a.p"],
        b"MESSAGE \"caf\xe9\".\n",
    );

    run.succeeded();
    assert_eq!(run.stdout, "MESSAGE \"caf\u{e9}\".\n", "{}", run.stderr);
}

/// Each view is a build of its own for a wrapper: `{build}` differs between
/// two views, and each one has its own log directory.
#[test]
fn each_view_has_its_own_build_id_and_log_directory() {
    let workspace = workspace();
    // The fake appends the `{build}` id that it gets to this file, one line for each worker.
    let ids_file = workspace.path("builds.txt");
    workspace.worker_env("FAKE_AVM_BUILD_ID_LOG", &ids_file.to_string_lossy());
    let config = workspace.read("oxabl.toml");
    let command = config
        .lines()
        .find(|line| line.starts_with("command = ["))
        .unwrap();
    let fake = common::fake_avm().to_string_lossy().into_owned();
    let wrapper = format!(
        "command = [{fake:?}, \"{{program}}\", \"--env\", \"{{root}}/env.json\", \"--build-id\", \"{{build}}\"]"
    );
    workspace.write("oxabl.toml", &config.replace(command, &wrapper));

    for _ in 0..2 {
        workspace
            .build_with(&["--view", "listing", "src/a.p"])
            .succeeded();
    }

    let builds = workspace.read("builds.txt");
    let ids: Vec<&str> = builds.lines().collect();
    assert_eq!(ids.len(), 2, "{builds}");
    assert_ne!(ids[0], ids[1], "two views, one id: {builds}");
    for id in &ids {
        assert_ne!(*id, "view");
        let log = workspace.path(&format!(".oxabl/build/logs/view/{id}/worker-1.log"));
        assert!(log.is_file(), "{} is the log of {id}", log.display());
    }
}

/// Waits until `met` answers, for at most 30 s.
#[cfg(unix)]
/// The workers of the killed view are not stopped here before the last view,
/// so the test also shows that no worker holds the logs.
#[cfg(unix)]
#[test]
fn a_running_view_keeps_its_log_directory_until_its_process_is_gone() {
    let workspace = workspace();
    workspace.write("src/hang.p", "/* FAKE-HANG */\nMESSAGE \"h\".\n");
    let mut hung = workspace.spawn(&["--view", "listing", "src/hang.p"]);
    until("the view compiles", || !workspace.compiled().is_empty());
    let views = workspace.path(".oxabl/build/logs/view");
    let ids: Vec<_> = fs::read_dir(&views)
        .unwrap()
        .map(|entry| entry.unwrap().path())
        .collect();
    assert_eq!(ids.len(), 1, "{ids:?}");
    let workers: Vec<u32> = workspace.log_lines().iter().map(|line| line.0).collect();
    let newer_views = || {
        for _ in 0..11 {
            workspace
                .build_with(&["--view", "listing", "src/a.p"])
                .succeeded();
        }
    };

    newer_views();
    let kept = ids[0].join("worker-1.log").is_file();
    hung.kill().unwrap();
    hung.wait().unwrap();
    newer_views();
    let removed = !ids[0].exists();
    for pid in workers {
        let _ = std::process::Command::new("kill")
            .args(["-KILL", &pid.to_string()])
            .output();
    }

    assert!(kept, "newer views removed the logs of a running view");
    assert!(removed, "the logs of a killed view stayed");
}

/// A workspace with a second one in `app`, which alone finds `inc.i`.
fn nested_workspace() -> Built {
    let workspace = Built::new();
    let config = fs::read_to_string(workspace.path("oxabl.toml")).unwrap();
    workspace.write("app/oxabl.toml", &config);
    workspace.write("app/env.json", "{}");
    workspace.write("app/src/a.p", MAIN);
    workspace.write("app/src/inc.i", INCLUDE);
    workspace
}

#[test]
fn a_view_takes_the_oxabl_toml_nearest_to_its_file() {
    let workspace = nested_workspace();

    let run = workspace.build_with(&["--check-syntax", "app/src/a.p"]);
    run.succeeded();
    assert!(run.stdout.contains("0 errors"), "{}", run.stdout);
    let run = workspace.build_with(&["--view", "preprocess", "app/src/a.p"]);
    run.succeeded();
    assert!(run.stdout.contains("DEFINE VARIABLE y"), "{}", run.stdout);

    // `--root` has priority: the include path of the outer workspace has no
    // `inc.i`.
    let run = workspace.build_with(&["--check-syntax", "--root", ".", "app/src/a.p"]);
    assert_eq!(run.code, 1, "{}{}", run.stdout, run.stderr);
}

#[test]
fn print_config_of_a_path_shows_what_check_reads() {
    let workspace = nested_workspace();
    let nested = format!(
        "# oxabl.toml: {}",
        workspace.path("app").join("oxabl.toml").display()
    );

    for path in ["app/src/a.p", "app", "app/src/missing.p"] {
        let run = workspace.build_with(&["--print-config", path]);
        run.succeeded();
        assert!(run.stdout.contains(&nested), "{path}: {}", run.stdout);
    }
    let run = workspace.build_with(&["--print-config"]);
    run.succeeded();
    assert!(!run.stdout.contains(&nested), "{}", run.stdout);

    // `check` reads no overlay, so neither does the answer about a path.
    let mut command = workspace.command(&["--print-config", "app/src/a.p"]);
    command.env("OXABL_BUILD_OVERLAY", "no-such-overlay.toml");
    let output = command.output().unwrap();
    assert!(output.status.success(), "{output:?}");
    let run = workspace.build_with(&["--print-config", "--config-overlay", "o.toml", "app"]);
    assert_eq!(run.code, 2, "{}", run.stderr);
    assert!(run.stderr.contains("read no overlay"), "{}", run.stderr);
}

#[test]
fn print_config_of_a_path_with_no_oxabl_toml_above_it_is_a_usage_error() {
    let workspace = workspace();
    let outside = tempfile::TempDir::new().unwrap();
    let file = outside.path().join("a.p");
    fs::write(&file, "MESSAGE 1.\n").unwrap();

    let run = workspace.build_with(&["--print-config", file.to_str().unwrap()]);

    assert_eq!(run.code, 2, "{}", run.stderr);
    assert!(run.stderr.contains("use the defaults"), "{}", run.stderr);
}
