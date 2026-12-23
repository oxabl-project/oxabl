//! `textDocument/rename` of a program through the real `oxabl lsp`
//! (`docs/design/rename.md`, "Programs"): every place that runs or names it, the
//! file, and each reason that refuses.

use std::collections::BTreeMap;
use std::path::PathBuf;

use crate::rename_class_lsp::{Workspace, apply, ask, byte_at, position};
use crate::rename_lsp::{rename_with_messages, run_time_warning};
use crate::session;

use serde_json::json;
use session::file_uri;

const CONFIG: &str = "[workspace]\nname = \"rename\"\n\
    [workspace.sources]\ninclude_paths = [\".\"]\n";

const WORKER: &str = "DEFINE INPUT PARAMETER iCount AS INTEGER NO-UNDO.\n\
    PROCEDURE inner:\n\
    END PROCEDURE.\n\
    MESSAGE iCount.\n";

/// Every form that runs or includes `lib/worker.p`.
const MAIN: &str = "DEFINE VARIABLE h AS HANDLE NO-UNDO.\n\
    RUN lib/worker.p (1).\n\
    RUN lib\\Worker.P (2).\n\
    run LIB/worker.p PERSISTENT SET h (3).\n\
    RUN inner IN h.\n\
    RUN \"lib/worker.p\" (4).\n\
    ON CHOOSE ANYWHERE PERSISTENT RUN lib/worker.p (5).\n\
    CREATE BUTTON h TRIGGERS: ON CHOOSE PERSISTENT RUN lib/worker.p (6). END TRIGGERS.\n\
    RUN lib/worker.p ON SERVER h (7).\n\
    RUN lib/worker (8).\n\
    RUN ./lib/worker.p (9).\n\
    PROCEDURE again:\n\
    \x20   {lib/worker.p}\n\
    END PROCEDURE.\n\
    /* lib/worker.p is the worker */\n\
    DEFINE TEMP-TABLE worker NO-UNDO FIELD nm AS CHARACTER.\n\
    FOR EACH worker:\n\
    \x20   MESSAGE worker.nm \"worker done\".\n\
    END.\n";

/// `MAIN` with the program renamed to `helper`: the comment, the table and the
/// message stay.
fn renamed_main() -> String {
    MAIN.replace("lib/worker.p (", "lib/helper.p (")
        .replace("lib/worker.p ON", "lib/helper.p ON")
        .replace("lib\\Worker.P", "lib\\helper.P")
        .replace("LIB/worker.p", "LIB/helper.p")
        .replace("\"lib/worker.p\"", "\"lib/helper.p\"")
        .replace("lib/worker (8)", "lib/helper (8)")
        .replace("{lib/worker.p}", "{lib/helper.p}")
}

#[test]
fn a_program_is_renamed_with_its_file_and_each_place_that_names_it() {
    let ws = Workspace::new(CONFIG, &[("lib/worker.p", WORKER), ("main.p", MAIN)]);
    let mut session = ws.session();
    for needle in ["worker.p (1)", "Worker.P", "worker (8)"] {
        let applied = apply(&ask(&ws, &mut session, "main.p", needle, "helper"));
        assert_eq!(
            applied.texts.get(&ws.path("main.p")),
            Some(&renamed_main()),
            "{needle}: {applied:?}"
        );
        assert_eq!(applied.texts.len(), 1, "{applied:?}");
        assert_eq!(
            applied.moves,
            vec![(ws.path("lib/worker.p"), ws.path("lib/helper.p"))]
        );
    }
}

#[test]
fn prepare_rename_of_a_run_gives_the_range_of_the_name_without_path_and_extension() {
    let ws = Workspace::new(CONFIG, &[("lib/worker.p", WORKER), ("main.p", MAIN)]);
    let mut session = ws.session();
    let file = ws.path("main.p");
    session.open(&file, MAIN);
    let answer = session.request(
        "textDocument/prepareRename",
        json!({"textDocument": {"uri": file_uri(&file)}, "position": position(MAIN, "worker.p (1)")}),
    );
    assert_eq!(answer["result"]["placeholder"], "worker", "{answer}");
    let range = &answer["result"]["range"];
    assert_eq!(
        &MAIN[byte_at(MAIN, &range["start"])..byte_at(MAIN, &range["end"])],
        "worker"
    );
}

#[test]
fn a_program_of_the_same_name_in_another_directory_stays() {
    let user = "RUN ap/report.p.\nRUN ar/report.p.\nMESSAGE \"ar/report.p\".\n";
    let ws = Workspace::new(
        CONFIG,
        &[
            ("ap/report.p", "MESSAGE 1.\n"),
            ("ar/report.p", "MESSAGE 2.\n"),
            ("u.p", user),
        ],
    );
    let mut session = ws.session();
    let applied = apply(&ask(&ws, &mut session, "u.p", "report.p", "summary"));
    assert_eq!(
        applied.texts.get(&ws.path("u.p")),
        Some(&user.replacen("ap/report.p", "ap/summary.p", 1)),
        "{applied:?}"
    );
    assert_eq!(
        applied.moves,
        vec![(ws.path("ap/report.p"), ws.path("ap/summary.p"))]
    );
}

#[test]
fn a_program_that_runs_itself_is_renamed_in_its_own_file() {
    let program = "DEFINE INPUT PARAMETER i AS INTEGER NO-UNDO.\n\
        IF i > 0 THEN RUN lib/worker.p (i - 1).\n\
        IF i < 0 THEN RUN \"lib\\worker.p\" (i + 1).\n";
    let ws = Workspace::new(
        CONFIG,
        &[
            ("lib/worker.p", program),
            ("u.p", "RUN lib/worker.p (1).\n"),
        ],
    );
    let mut session = ws.session();
    let applied = apply(&ask(&ws, &mut session, "u.p", "worker", "helper"));
    assert_eq!(
        applied.texts.get(&ws.path("lib/worker.p")),
        Some(
            &program
                .replace("lib/worker.p", "lib/helper.p")
                .replace("lib\\worker.p", "lib\\helper.p")
        ),
        "{applied:?}"
    );
}

#[test]
fn a_window_program_at_the_root_is_renamed() {
    // A table of the name and a division are not the program.
    let user = "RUN panel.w.\n\
        DEFINE VARIABLE total AS DECIMAL NO-UNDO.\n\
        DEFINE VARIABLE panel AS DECIMAL NO-UNDO.\n\
        total = total / panel.\n\
        total = total/panel.\n";
    let ws = Workspace::new(CONFIG, &[("panel.w", "MESSAGE 1.\n"), ("u.p", user)]);
    let mut session = ws.session();
    let applied = apply(&ask(&ws, &mut session, "u.p", "panel.w", "board"));
    assert_eq!(
        applied.texts.get(&ws.path("u.p")),
        Some(&user.replacen("panel.w", "board.w", 1)),
        "{applied:?}"
    );
    assert_eq!(
        applied.moves,
        vec![(ws.path("panel.w"), ws.path("board.w"))]
    );
}

#[test]
fn a_path_in_the_configuration_is_renamed() {
    let config =
        format!("{CONFIG}[workspace.unused]\nentry_files = [\"lib/worker.p\", \"other/*.p\"]\n");
    let ws = Workspace::new(
        &config,
        &[("lib/worker.p", WORKER), ("u.p", "RUN lib/worker.p (1).\n")],
    );
    let mut session = ws.session();
    let applied = apply(&ask(&ws, &mut session, "u.p", "worker", "helper"));
    assert_eq!(
        applied.texts.get(&ws.path("oxabl.toml")),
        Some(&config.replace("lib/worker.p", "lib/helper.p")),
        "{applied:?}"
    );
}

/// The message of the refused rename of `lib/worker.p` to `helper` in a
/// workspace of `files`, beside the worker and one `RUN` of it.
#[track_caller]
fn refusal(config: &str, files: &[(&str, &str)]) -> String {
    let mut all = vec![("lib/worker.p", WORKER), ("u.p", "RUN lib/worker.p (1).\n")];
    all.extend_from_slice(files);
    let ws = Workspace::new(config, &all);
    let mut session = ws.session();
    let answer = ask(&ws, &mut session, "u.p", "worker", "helper");
    answer["error"]["message"]
        .as_str()
        .unwrap_or_else(|| panic!("not refused: {answer}"))
        .to_string()
}

#[track_caller]
fn refused_for(config: &str, files: &[(&str, &str)], parts: &[&str]) {
    let message = refusal(config, files).replace('\\', "/");
    for part in parts {
        assert!(message.contains(part), "`{part}` is not in: {message}");
    }
}

/// The warning and the new texts of the rename of `lib/worker.p` to `helper` in
/// a workspace of `files`, beside the worker and one `RUN` of it.
#[track_caller]
fn warned(files: &[(&str, &str)]) -> (String, BTreeMap<PathBuf, String>) {
    let user = "RUN lib/worker.p (1).\n";
    let mut all = vec![("lib/worker.p", WORKER), ("u.p", user)];
    all.extend_from_slice(files);
    let ws = Workspace::new(CONFIG, &all);
    let mut session = ws.session();
    let file = ws.path("u.p");
    session.open(&file, user);
    let (answer, _, shown) = rename_with_messages(&mut session, &file, user, "worker", 0, "helper");
    let applied = apply(&answer);
    let warning = run_time_warning(&shown).unwrap_or_else(|| panic!("no warning: {shown:?}"));
    (warning.clone(), applied.texts)
}

#[test]
fn a_string_that_can_mean_the_program_is_warned_of() {
    for text in [
        "MESSAGE \"lib/worker.p\".\n",
        "MESSAGE \"see worker.p now\".\n",
        "DEFINE VARIABLE c AS CHARACTER NO-UNDO.\nc = c + \"/worker.p\".\n",
        "MESSAGE \"worker\".\n",
        "MESSAGE \"other,lib/worker\".\n",
        "MESSAGE \"lib\\worker.r\".\n",
        "IF PROGRAM-NAME(1) MATCHES \"*worker*\" THEN MESSAGE 1.\n",
        "MESSAGE \"/worker\".\n",
    ] {
        let (warning, texts) = warned(&[("x.p", text)]);
        let place = format!("x.p:{}: a string holds `", text.lines().count());
        assert!(warning.contains(&place), "{text}: {warning}");
        assert!(
            warning.contains("which can mean `lib/worker.p`"),
            "{text}: {warning}"
        );
        assert_eq!(texts.len(), 1, "only the RUN of u.p: {texts:?}");
    }
}

#[test]
fn a_string_that_would_run_the_renamed_program_is_warned_of() {
    let (warning, _) = warned(&[("x.p", "MESSAGE \"lib/helper.p\".\n")]);
    assert!(
        warning.contains("x.p:1: a string holds `lib/helper.p`, which would run"),
        "{warning}"
    );
}

#[test]
fn a_run_value_of_the_exact_path_is_edited_and_one_in_a_handle_is_warned_of() {
    let x = "RUN VALUE(\"lib/worker.p\") (1).\n\
        RUN VALUE(\"lib\\worker.p\") (1).\n\
        RUN VALUE(\"lib/worker.p\") IN THIS-PROCEDURE.\n";
    let (warning, texts) = warned(&[("x.p", x)]);
    let edited = "RUN VALUE(\"lib/helper.p\") (1).\n\
        RUN VALUE(\"lib\\helper.p\") (1).\n\
        RUN VALUE(\"lib/worker.p\") IN THIS-PROCEDURE.\n";
    let found = texts.iter().find(|(path, _)| path.ends_with("x.p"));
    assert_eq!(found.map(|(_, text)| text.as_str()), Some(edited));
    assert!(
        warning.contains("1 string(s)") && warning.contains("x.p:3"),
        "{warning}"
    );
}

#[test]
fn a_string_in_a_preprocessor_definition_still_refuses_the_rename() {
    refused_for(
        CONFIG,
        &[("x.p", "&SCOPED-DEFINE prog \"worker\"\nMESSAGE {&prog}.\n")],
        &["x.p:1", "which can mean `lib/worker.p`"],
    );
}

#[test]
fn a_computed_run_value_is_warned_of_at_its_place() {
    let x = "DEFINE VARIABLE c AS CHARACTER NO-UNDO.\nRUN VALUE(c).\n";
    let user = "RUN lib/worker.p (1).\n";
    let ws = Workspace::new(
        CONFIG,
        &[("lib/worker.p", WORKER), ("u.p", user), ("x.p", x)],
    );
    let mut session = ws.session();
    let file = ws.path("u.p");
    session.open(&file, user);
    let (answer, _, shown) = rename_with_messages(&mut session, &file, user, "worker", 0, "helper");
    let applied = apply(&answer);
    assert_eq!(
        applied.moves,
        vec![(ws.path("lib/worker.p"), ws.path("lib/helper.p"))]
    );
    let warning = run_time_warning(&shown).expect("a warning");
    assert!(
        warning.contains("1 call(s)") && warning.contains("x.p:2"),
        "{warning}"
    );
}

#[test]
fn a_schema_trigger_that_runs_the_program_is_refused() {
    let config = format!("{CONFIG}[workspace.schema]\nfiles = [\"db/shop.df\"]\n");
    let schema = "ADD TABLE \"item\"\n\
        \x20 TABLE-TRIGGER \"WRITE\" NO-OVERRIDE PROCEDURE \"lib/worker.p\" CRC \"?\"\n\
        \n\
        ADD FIELD \"nm\" OF \"item\" AS character\n\
        \x20 ORDER 10\n\n";
    refused_for(
        &config,
        &[("db/shop.df", schema)],
        &["shop.df:2", "which can mean `lib/worker.p`"],
    );
}

#[test]
fn a_place_that_the_rename_does_not_edit_is_refused() {
    for (text, place) in [
        ("&IF FALSE &THEN\nRUN lib/worker.p (1).\n&ENDIF\n", "x.p:2"),
        ("&SCOPED-DEFINE prog lib/worker.p\n", "x.p:1"),
        ("COMPILE lib/worker.p.\n", "x.p:1"),
        (
            "&SCOPED-DEFINE dir lib\nRUN {&dir}/worker.p (1).\n",
            "x.p:2",
        ),
    ] {
        refused_for(CONFIG, &[("x.p", text)], &[place]);
    }
}

#[test]
fn a_configuration_pattern_that_names_the_program_is_refused() {
    let config = format!("{CONFIG}[workspace.unused]\nentry_files = [\"lib/worker*\"]\n");
    refused_for(
        &config,
        &[],
        &["oxabl.toml:", "which can mean `lib/worker.p`"],
    );
}

#[test]
fn a_second_program_on_the_propath_is_refused() {
    let config = "[workspace]\nname = \"rename\"\n\
        [workspace.sources]\ninclude_paths = [\".\", \"more\"]\n";
    refused_for(
        config,
        &[("more/lib/worker.p", "MESSAGE 1.\n")],
        &["a rename needs one program", "more/lib/worker.p"],
    );
    refused_for(
        config,
        &[("more/lib/worker.r", "x")],
        &["is also at", "more/lib/worker.r"],
    );
    refused_for(
        config,
        &[("more/lib/helper.p", "MESSAGE 1.\n")],
        &[
            "more/lib/helper.p",
            "the new name would be that of two programs",
        ],
    );
}

#[test]
fn a_new_file_that_exists_is_refused() {
    refused_for(
        CONFIG,
        &[("lib/helper.p", "MESSAGE 1.\n")],
        &["lib/helper.p exists"],
    );
}

#[test]
fn a_window_with_a_control_file_is_refused() {
    let user = "RUN panel.w.\n";
    let ws = Workspace::new(
        CONFIG,
        &[
            ("panel.w", "MESSAGE 1.\n"),
            ("panel.wrx", "x"),
            ("u.p", user),
        ],
    );
    let mut session = ws.session();
    let answer = ask(&ws, &mut session, "u.p", "panel.w", "board");
    let message = answer["error"]["message"].as_str().unwrap_or_default();
    assert!(message.contains("panel.wrx"), "{answer}");
}

#[test]
fn a_place_that_writes_the_new_name_already_is_refused() {
    refused_for(
        CONFIG,
        &[("x.p", "RUN lib/helper.p.\n")],
        &["x.p:1", "would run the renamed program"],
    );
}

#[test]
fn a_bare_run_that_a_routine_of_the_new_name_would_take_is_refused() {
    let ws = Workspace::new(
        CONFIG,
        &[
            ("worker.p", "MESSAGE 1.\n"),
            ("u.p", "RUN worker.\nRUN worker.p.\n"),
            ("x.p", "PROCEDURE helper:\nEND PROCEDURE.\n"),
        ],
    );
    let mut session = ws.session();
    let answer = ask(&ws, &mut session, "u.p", "worker.p", "helper");
    let message = answer["error"]["message"].as_str().unwrap_or_default();
    assert!(message.contains("declares a routine `helper`"), "{answer}");
}
