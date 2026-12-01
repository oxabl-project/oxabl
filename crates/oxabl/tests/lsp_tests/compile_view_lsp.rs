//! `oxabl/compileView` and `oxabl/checkSyntax` through the real `oxabl lsp`,
//! with the fake AVM as the worker: the views of an unsaved buffer, the
//! messages of the compiler placed in the file they are in, and an error
//! response when no compile could run.
//!
//! All fixtures are synthetic ABL.

use crate::common;
use crate::session;

use std::path::{Path, PathBuf};

use serde_json::{Value, json};
use session::{Session, file_uri};

const MAIN: &str = "DEFINE VARIABLE x AS INTEGER NO-UNDO.\n{inc.i}\nx = 1.\n";
const INCLUDE: &str = "DEFINE VARIABLE y AS INTEGER NO-UNDO.\n";

fn config(command: bool, log: &Path) -> String {
    let fake = common::fake_avm().to_string_lossy().into_owned();
    let workers = match command {
        true => format!(
            "[build.workers]\ncommand = [{fake:?}, \"{{program}}\", \"--env\", \"{{root}}/env.json\"]\ncount = 1\nenv = {{ FAKE_AVM_XREF_LOG = {:?} }}\n",
            log.to_string_lossy()
        ),
        false => String::new(),
    };
    format!(
        "[workspace]\nname = \"t\"\n[workspace.preprocessor]\nproversion = \"12.8\"\n[workspace.sources]\ndirectories = [\"src\"]\ninclude_paths = [\"src\"]\n[build]\noutput = \"build/r\"\n{workers}"
    )
}

fn tree(command: bool) -> tempfile::TempDir {
    let dir = tempfile::tempdir().unwrap();
    let files = [
        ("oxabl.toml", config(command, &dir.path().join("views.log"))),
        ("env.json", "{}".to_string()),
        ("src/a.p", MAIN.to_string()),
        ("src/inc.i", INCLUDE.to_string()),
    ];
    for (name, text) in files {
        let path = dir.path().join(name);
        std::fs::create_dir_all(path.parent().unwrap()).unwrap();
        std::fs::write(path, text).unwrap();
    }
    dir
}

fn canonical(path: &Path) -> PathBuf {
    oxabl_common::canonical_path(path).unwrap()
}

#[track_caller]
fn view(session: &mut Session, path: &Path, kind: &str) -> Value {
    let answer = session.request(
        "oxabl/compileView",
        json!({"textDocument": {"uri": file_uri(path)}, "view": kind}),
    );
    assert!(answer.get("error").is_none(), "{answer}");
    answer["result"].clone()
}

#[track_caller]
fn check(session: &mut Session, path: &Path) -> Value {
    let answer = session.request(
        "oxabl/checkSyntax",
        json!({"textDocument": {"uri": file_uri(path)}}),
    );
    assert!(answer.get("error").is_none(), "{answer}");
    answer["result"].clone()
}

#[test]
fn the_listing_is_the_text_of_the_open_buffer_and_not_the_file() {
    let dir = tree(true);
    let mut session = Session::start(dir.path());
    let a = canonical(&dir.path().join("src/a.p"));
    session.open(&a, "MESSAGE \"unsaved\".\n");

    let answer = view(&mut session, &a, "listing");

    assert_eq!(answer["view"], "listing");
    assert_eq!(answer["unit"], "src/a.p");
    assert_eq!(answer["ok"], true, "{answer}");
    let text = answer["text"].as_str().unwrap();
    assert!(text.contains("MESSAGE \"unsaved\"."), "{text}");
    assert!(!text.contains("DEFINE VARIABLE"), "{text}");
    assert!(
        text.starts_with("src/a.p "),
        "the header names the file, not the copy of the buffer: {text}"
    );
    assert_eq!(std::fs::read_to_string(&a).unwrap(), MAIN);
}

#[test]
fn a_file_that_is_not_open_is_compiled_from_disk() {
    let dir = tree(true);
    let mut session = Session::start(dir.path());
    let a = canonical(&dir.path().join("src/a.p"));

    let answer = view(&mut session, &a, "preprocess");

    assert_eq!(
        answer["text"],
        "DEFINE VARIABLE x AS INTEGER NO-UNDO.\nDEFINE VARIABLE y AS INTEGER NO-UNDO.\n \nx = 1.\n"
    );
}

#[test]
fn a_message_in_an_include_is_placed_in_the_include_file() {
    let dir = tree(true);
    std::fs::write(
        dir.path().join("src/inc.i"),
        "/* FAKE-FAIL */\nDEFINE VARIABLE y AS INTEGER.\n",
    )
    .unwrap();
    let mut session = Session::start(dir.path());
    let a = canonical(&dir.path().join("src/a.p"));
    let inc = canonical(&dir.path().join("src/inc.i"));
    session.open(&a, MAIN);

    let answer = check(&mut session, &a);

    assert_eq!(answer["ok"], false, "{answer}");
    assert_eq!(answer["text"], Value::Null);
    let messages = answer["messages"].as_array().unwrap();
    assert_eq!(messages.len(), 1, "{answer}");
    assert_eq!(messages[0]["uri"], json!(file_uri(&inc)));
    assert_eq!(messages[0]["file"], "src/inc.i");
    assert_eq!(messages[0]["severity"], "error");
    assert_eq!(messages[0]["number"], 1234);
    assert_eq!(
        messages[0]["range"]["start"],
        json!({"line": 0, "character": 0})
    );
}

#[test]
fn a_message_in_an_unsaved_buffer_is_placed_in_the_file_of_the_buffer() {
    let dir = tree(true);
    let mut session = Session::start(dir.path());
    let a = canonical(&dir.path().join("src/a.p"));
    session.open(&a, "MESSAGE \"x\".\n/* FAKE-FAIL */\n");

    let answer = check(&mut session, &a);

    let messages = answer["messages"].as_array().unwrap();
    assert_eq!(messages.len(), 1, "{answer}");
    assert_eq!(messages[0]["uri"], json!(file_uri(&a)));
    assert_eq!(messages[0]["range"]["start"]["line"], 1);
}

#[test]
fn an_xref_line_links_to_the_source_line_it_is_about() {
    let dir = tree(true);
    let mut session = Session::start(dir.path());
    let a = canonical(&dir.path().join("src/a.p"));

    let answer = view(&mut session, &a, "xref");

    let text = answer["text"].as_str().unwrap();
    let at = text
        .lines()
        .position(|line| line.contains(" INCLUDE "))
        .unwrap();
    let links = answer["links"].as_array().unwrap();
    let link = links
        .iter()
        .find(|link| link["outputLine"] == at)
        .unwrap_or_else(|| panic!("no link for line {at}: {answer}"));
    assert_eq!(link["uri"], json!(file_uri(&a)));
    assert_eq!(link["line"], 1, "the include is on line 2: 0-based 1");
}

#[test]
fn a_request_that_cannot_run_is_an_error_and_never_an_empty_answer() {
    let dir = tree(false);
    let mut session = Session::start(dir.path());
    let a = canonical(&dir.path().join("src/a.p"));

    let answer = session.request(
        "oxabl/checkSyntax",
        json!({"textDocument": {"uri": file_uri(&a)}}),
    );

    assert!(answer.get("result").is_none(), "{answer}");
    let message = answer["error"]["message"].as_str().unwrap();
    assert!(message.contains("worker command"), "{message}");
}

#[test]
fn an_unknown_view_is_an_invalid_request() {
    let dir = tree(true);
    let mut session = Session::start(dir.path());
    let a = canonical(&dir.path().join("src/a.p"));

    let unknown = session.request(
        "oxabl/compileView",
        json!({"textDocument": {"uri": file_uri(&a)}, "view": "other"}),
    );
    let none = session.request(
        "oxabl/compileView",
        json!({"textDocument": {"uri": file_uri(&a)}}),
    );

    for answer in [unknown, none] {
        assert_eq!(answer["error"]["code"], -32602, "{answer}");
    }
}

#[test]
fn an_xml_xref_of_an_open_buffer_names_the_file_exactly() {
    let dir = tree(true);
    let mut session = Session::start(dir.path());
    let a = canonical(&dir.path().join("src/a.p"));
    session.open(&a, &format!("/* unsaved */\n{MAIN}"));

    let answer = view(&mut session, &a, "xref-xml");

    let text = answer["text"].as_str().unwrap();
    assert!(text.contains("File-name=\"src/a.p\""), "{text}");
    let links = answer["links"].as_array().unwrap();
    assert!(!links.is_empty(), "{answer}");
    for link in links {
        let file = link["file"].as_str().unwrap();
        assert!(file == "src/a.p" || file == "src/inc.i", "{link}");
        let uri = link["uri"].as_str().unwrap();
        assert!(!uri.contains("%20"), "a padded name is no file: {link}");
    }
    let own = links.iter().find(|link| link["file"] == "src/a.p").unwrap();
    assert_eq!(own["uri"], json!(file_uri(&a)), "{own}");
}

#[test]
fn a_message_of_an_open_buffer_that_quotes_the_file_names_it_exactly() {
    let dir = tree(true);
    let mut session = Session::start(dir.path());
    let a = canonical(&dir.path().join("src/a.p"));
    session.open(&a, "/* FAKE-FAIL-NAMED */\n");

    let answer = check(&mut session, &a);

    assert_eq!(
        answer["messages"][0]["message"], "\"src/a.p\" was not found.",
        "{answer}"
    );
}

#[cfg(unix)]
#[test]
fn a_workspace_reached_through_a_symlink_answers_for_its_files() {
    let dir = tree(true);
    let outer = tempfile::tempdir().unwrap();
    let link = outer.path().join("link");
    std::os::unix::fs::symlink(dir.path(), &link).unwrap();
    let mut session = Session::start(&link);
    let through_link = link.join("src/a.p");
    session.open(&through_link, &format!("/* unsaved */\n{MAIN}"));

    let answer = check(&mut session, &through_link);
    let listing = view(&mut session, &through_link, "listing");

    assert_eq!(answer["unit"], "src/a.p", "{answer}");
    assert_eq!(answer["ok"], true, "{answer}");
    assert!(
        listing["text"].as_str().unwrap().contains("/* unsaved */"),
        "{listing}"
    );
}

/// The first PROPATH entry of each view the fake worker made.
fn first_entries(dir: &Path) -> Vec<String> {
    std::fs::read_to_string(dir.join("views.log"))
        .unwrap_or_default()
        .lines()
        .filter_map(|line| line.split_whitespace().nth(4).map(str::to_string))
        .collect()
}

fn stream(dir: &Path, name: &str) {
    std::fs::write(
        dir.join("env.json"),
        json!({"env": {"cpstream": name}}).to_string(),
    )
    .unwrap();
}

#[test]
fn the_text_of_a_buffer_goes_to_the_compiler_in_the_stream_code_page() {
    let dir = tree(true);
    stream(dir.path(), "ISO8859-1");
    let mut session = Session::start(dir.path());
    let a = canonical(&dir.path().join("src/a.p"));
    session.open(&a, "MESSAGE \"caf\u{e9}\".\n");

    let answer = view(&mut session, &a, "preprocess");

    assert_eq!(answer["text"], "MESSAGE \"caf\u{e9}\".\n", "{answer}");
    assert_eq!(answer["notes"], json!([]), "{answer}");
}

#[test]
fn a_character_that_the_stream_code_page_cannot_hold_is_a_note_and_a_question_mark() {
    let dir = tree(true);
    stream(dir.path(), "ISO8859-1");
    let mut session = Session::start(dir.path());
    let a = canonical(&dir.path().join("src/a.p"));
    session.open(&a, "MESSAGE \"a\u{263a}\".\n");

    let answer = view(&mut session, &a, "preprocess");

    assert_eq!(answer["text"], "MESSAGE \"a?\".\n", "{answer}");
    let note = answer["notes"][0].as_str().unwrap();
    assert!(note.contains("ISO8859-1"), "{note}");
}

#[test]
fn a_buffer_that_equals_the_file_is_compiled_from_the_file() {
    let dir = tree(true);
    std::fs::write(dir.path().join("src/a.p"), "MESSAGE \"caf\u{e9}\".\n").unwrap();
    stream(dir.path(), "NOPE-9");
    let mut session = Session::start(dir.path());
    let a = canonical(&dir.path().join("src/a.p"));
    session.open(&a, "MESSAGE \"caf\u{e9}\".\n");

    let same = view(&mut session, &a, "preprocess");
    session.open(&a, "MESSAGE \"cafe\u{e9}\".\n");
    let other = view(&mut session, &a, "preprocess");

    let entries = first_entries(dir.path());
    assert_eq!(entries.len(), 2, "{entries:?}");
    assert!(
        !entries[0].contains("shadow"),
        "the file is compiled: {entries:?}"
    );
    assert_eq!(same["notes"], json!([]), "{same}");
    assert!(entries[1].contains("shadow"), "{entries:?}");
    assert!(
        other["notes"][0].as_str().unwrap().contains("NOPE-9"),
        "a code page that oxabl does not know is said: {other}"
    );
}

/// The pids of the workers that began a view, from the log of the fake.
fn worker_pids(dir: &Path) -> Vec<u32> {
    std::fs::read_to_string(dir.join("views.log"))
        .unwrap_or_default()
        .lines()
        .filter_map(|line| line.split_whitespace().next()?.parse().ok())
        .collect()
}

fn wait_until(what: &str, mut done: impl FnMut() -> bool) {
    let deadline = std::time::Instant::now() + std::time::Duration::from_secs(20);
    while !done() {
        assert!(std::time::Instant::now() < deadline, "no {what} in 20 s");
        std::thread::sleep(std::time::Duration::from_millis(20));
    }
}

fn send_view(session: &mut Session, path: &Path) -> u64 {
    let id = session.next_request_id();
    session.send(json!({
        "jsonrpc": "2.0", "id": id, "method": "oxabl/compileView",
        "params": {"textDocument": {"uri": file_uri(path)}, "view": "listing"}
    }));
    id
}

#[test]
fn a_third_compile_of_a_workspace_is_refused_and_a_cancel_stops_the_others() {
    let dir = tree(true);
    let mut session = Session::start(dir.path());
    let a = canonical(&dir.path().join("src/a.p"));
    session.open(&a, "/* FAKE-HANG */\n");

    let first = send_view(&mut session, &a);
    let second = send_view(&mut session, &a);
    wait_until("two workers at work", || worker_pids(dir.path()).len() == 2);
    let third = send_view(&mut session, &a);

    let refused = session.wait_for(|m| m["id"] == json!(third));
    let message = refused["error"]["message"].as_str().unwrap();
    assert!(message.contains("running already"), "{refused}");
    for id in [first, second] {
        session.send(json!({
            "jsonrpc": "2.0", "method": "$/cancelRequest", "params": {"id": id}
        }));
        let cancelled = session.wait_for(|m| m["id"] == json!(id));
        assert_eq!(cancelled["error"]["code"], -32800, "{cancelled}");
    }
    for pid in worker_pids(dir.path()) {
        wait_until("a stopped worker", || !session::is_running(pid));
    }

    session.open(&a, "MESSAGE \"again\".\n");
    let again = view(&mut session, &a, "listing");
    assert_eq!(again["ok"], true, "the places are free again: {again}");
}

#[test]
fn a_client_that_leaves_stops_its_compile_and_the_worker() {
    let dir = tree(true);
    let mut session = Session::start(dir.path());
    let a = canonical(&dir.path().join("src/a.p"));
    session.open(&a, "/* FAKE-HANG */\n");
    let daemon = session.daemon_pid();
    send_view(&mut session, &a);
    wait_until("a worker at work", || worker_pids(dir.path()).len() == 1);

    session.end_client();

    let pid = worker_pids(dir.path())[0];
    wait_until("a stopped worker", || !session::is_running(pid));
    session::stop_processes(&daemon.into_iter().collect::<Vec<_>>());
}

#[cfg(unix)]
#[test]
fn a_file_that_is_a_link_keeps_its_place_in_the_workspace() {
    let dir = tree(true);
    let outside = tempfile::tempdir().unwrap();
    std::fs::write(outside.path().join("shared.p"), MAIN).unwrap();
    let src = dir.path().join("src");
    std::os::unix::fs::symlink(outside.path().join("shared.p"), src.join("out.p")).unwrap();
    std::os::unix::fs::symlink(src.join("a.p"), src.join("in.p")).unwrap();
    let mut session = Session::start(dir.path());

    for name in ["out.p", "in.p"] {
        let path = canonical(&src).join(name);
        session.open(&path, "/* unsaved */\n");
        let answer = view(&mut session, &path, "listing");
        assert_eq!(answer["unit"], format!("src/{name}"), "{answer}");
        assert!(
            answer["text"].as_str().unwrap().contains("/* unsaved */"),
            "{answer}"
        );
    }
}

#[test]
fn a_panic_in_a_compile_is_an_answer_and_frees_the_place() {
    let dir = tree(true);
    let mut session = Session::start(dir.path());
    let a = canonical(&dir.path().join("src/a.p"));
    session.open(&a, "/* OXABL-TEST-PANIC:lsp.compile-view */\n");

    for _ in 0..3 {
        let answer = session.request(
            "oxabl/checkSyntax",
            json!({"textDocument": {"uri": file_uri(&a)}}),
        );
        let message = answer["error"]["message"].as_str().unwrap_or_default();
        assert!(message.contains("the compile failed"), "{answer}");
    }
}

#[test]
fn the_next_request_on_an_answer_is_never_refused_for_the_place_of_that_answer() {
    let dir = tree(true);
    let mut session = Session::start(dir.path());
    let a = canonical(&dir.path().join("src/a.p"));
    session.open(&a, "/* FAKE-HANG */\n");
    let hung = send_view(&mut session, &a);
    wait_until("a worker at work", || worker_pids(dir.path()).len() == 1);
    let slow = canonical(&dir.path().join("src/inc.i"));
    session.open(
        &slow,
        "/* OXABL-TEST-HOLD:lsp.compile-view-answered@1500 */\n",
    );
    std::fs::write(dir.path().join("src/b.p"), "MESSAGE \"quick\".\n").unwrap();
    let quick = canonical(&dir.path().join("src/b.p"));

    // The answer of `slow` is sent; its thread then waits, as if it were late.
    for path in [&slow, &quick] {
        let answer = session.request(
            "oxabl/checkSyntax",
            json!({"textDocument": {"uri": file_uri(path)}}),
        );
        assert!(answer.get("error").is_none(), "{answer}");
    }

    // The hung compile ends with the test, so that no worker is left running.
    session.send(json!({
        "jsonrpc": "2.0", "method": "$/cancelRequest", "params": {"id": hung}
    }));
    session.wait_for(|m| m["id"] == json!(hung));
    for pid in worker_pids(dir.path()) {
        wait_until("a stopped worker", || !session::is_running(pid));
    }
}

#[track_caller]
fn compile_command(session: &mut Session) -> Value {
    let answer = session.request("oxabl/compileCommand", json!({}));
    assert!(answer.get("error").is_none(), "{answer}");
    answer["result"]["command"].clone()
}

#[track_caller]
fn compile_env(session: &mut Session) -> Value {
    let answer = session.request("oxabl/compileCommand", json!({}));
    assert!(answer.get("error").is_none(), "{answer}");
    answer["result"]["env"].clone()
}

#[test]
fn the_compile_command_is_the_one_the_next_compile_runs() {
    let dir = tree(true);
    let mut session = Session::start(dir.path());
    let fake = common::fake_avm().to_string_lossy().into_owned();

    let command = compile_command(&mut session);

    assert_eq!(command[0], json!(fake));
    assert_eq!(command.as_array().unwrap().len(), 4, "{command}");
}

#[test]
fn the_compile_command_has_no_parts_when_none_is_configured() {
    let dir = tree(false);
    let mut session = Session::start(dir.path());

    assert_eq!(compile_command(&mut session), json!([]));
}

#[test]
fn the_compile_command_is_the_one_of_the_overlay_that_the_server_runs_with() {
    let dir = tree(true);
    let overlay = dir.path().join("ci.toml");
    std::fs::write(
        &overlay,
        "[build.workers]\ncommand = [\"/opt/other/_progres\", \"-b\"]\ncount = 1\n",
    )
    .unwrap();
    let env = [("OXABL_BUILD_OVERLAY", overlay.to_str().unwrap())];
    let (mut session, _) = Session::launch_with(
        dir.path(),
        json!({"capabilities": {}}),
        session::Launch {
            env: &env,
            ..session::Launch::default()
        },
        |_| {},
    )
    .await_initialize();

    assert_eq!(
        compile_command(&mut session),
        json!(["/opt/other/_progres", "-b"]),
        "the command that the confirmation names is the one of the overlay, as the compile reads it"
    );
}

#[test]
fn the_compile_command_answer_lists_the_environment_that_the_compile_runs_with() {
    let dir = tree(true);
    let mut session = Session::start(dir.path());
    let configured = compile_env(&mut session);
    assert!(
        configured["FAKE_AVM_XREF_LOG"].is_string(),
        "the variable of oxabl.toml is listed: {configured}"
    );
    assert_eq!(configured.as_object().unwrap().len(), 1, "{configured}");

    let overlay = dir.path().join("ci.toml");
    std::fs::write(
        &overlay,
        "[build.workers]\ncommand = [\"/opt/other/_progres\"]\ncount = 1\n\
         [build.workers.env]\nLD_PRELOAD = \"/tmp/x.so\"\nPROPATH = \"a,b\"\n",
    )
    .unwrap();
    let env = [("OXABL_BUILD_OVERLAY", overlay.to_str().unwrap())];
    let (mut session, _) = Session::launch_with(
        dir.path(),
        json!({"capabilities": {}}),
        session::Launch {
            env: &env,
            ..session::Launch::default()
        },
        |_| {},
    )
    .await_initialize();

    let merged = compile_env(&mut session);
    assert_eq!(merged["LD_PRELOAD"], "/tmp/x.so", "{merged}");
    assert_eq!(merged["PROPATH"], "a,b", "{merged}");
    assert!(
        merged["FAKE_AVM_XREF_LOG"].is_string(),
        "the overlay merges over oxabl.toml: {merged}"
    );
}
