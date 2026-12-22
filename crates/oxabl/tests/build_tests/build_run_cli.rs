//! `oxabl run`: the command of an OpenEdge session built from `[build.workers]`
//! and `[run]`, printed as JSON for an editor and started for a terminal. The
//! runtime is the fake AVM, which takes the PROPATH from its `PROPATH`
//! variable as the real one does.

use crate::common;

use std::fs;
#[cfg(unix)]
use std::os::unix::fs::PermissionsExt;
use std::path::{Path, PathBuf};
use std::process::Command;

use common::{Workspace, fake_avm, run, stderr, stdout};
use serde_json::Value;

/// The separator of the entries of a PROPATH on this system.
const PATH_SEPARATOR: &str = if cfg!(windows) { "," } else { ":" };

/// The character client of a session that the project does not name a command for.
const CLIENT: &str = if cfg!(windows) {
    "_progres.exe"
} else {
    "_progres"
};

/// `parts`, written with `/`, below `base` as this system writes a path that the tool built: one
/// separator, the system's own.
fn below(base: impl AsRef<Path>, parts: &str) -> String {
    let path: PathBuf = parts
        .split('/')
        .fold(base.as_ref().to_path_buf(), |path, part| path.join(part));
    path.to_string_lossy().into_owned()
}

/// A workspace whose worker command is the fake AVM in the form of a worker
/// (`{program}` and an `--env` file), with `config` after it.
fn project(config: &str) -> Workspace {
    let workspace = Workspace::bare();
    let fake = fake_avm().to_string_lossy().into_owned();
    workspace.write(
        "oxabl.toml",
        &format!(
            "[workspace]\nname = \"run\"\n\n[workspace.sources]\ndirectories = [\"src\"]\ninclude_paths = [\"src\"]\n\n[build]\noutput = \"build/r\"\n\n[build.workers]\ncommand = [{fake:?}, \"{{program}}\", \"--env\", \"{{root}}/env.json\"]\nenv = {{ TERM = \"dumb\" }}\n\n{config}\n"
        ),
    );
    workspace.write("env.json", "{}");
    workspace.write("src/a.p", "/* FAKE-SAY hello */\n");
    workspace.write("src/pkg/Foo.cls", "CLASS pkg.Foo:\nEND CLASS.\n");
    workspace
}

/// `oxabl run` with the environment of a machine that has no OpenEdge.
fn oxabl(workspace: &Workspace, args: &[&str]) -> Command {
    let mut command = Command::new(env!("CARGO_BIN_EXE_oxabl"));
    command
        .current_dir(workspace.root())
        .env_remove("DLC")
        .env_remove("PROPATH")
        .env_remove("OXABL_BUILD_OVERLAY")
        .arg("run")
        .args(args);
    command
}

fn printed(workspace: &Workspace, args: &[&str]) -> Value {
    let mut command = oxabl(workspace, &["--print-command", "--json"]);
    command.args(args);
    let output = run(command);
    assert!(output.status.success(), "stderr: {}", stderr(&output));
    serde_json::from_str(&stdout(&output)).expect("one JSON document")
}

fn words(value: &Value) -> Vec<&str> {
    value
        .as_array()
        .expect("an array")
        .iter()
        .map(|word| word.as_str().expect("a string"))
        .collect()
}

#[test]
fn the_session_command_is_the_worker_command_with_the_program_in_place_of_the_worker() {
    let workspace = project("");
    let launch = printed(&workspace, &["src/a.p"]);
    let root = workspace.root().to_string_lossy().into_owned();
    let command = words(&launch["command"]);
    assert_eq!(command[0], fake_avm().to_string_lossy());
    assert_eq!(
        command[1..],
        ["--env", &format!("{root}/env.json"), "-b", "-p", "a.p"]
    );
    assert_eq!(launch["mode"], "batch");
    assert_eq!(launch["program"], "a.p");
    assert_eq!(launch["cwd"], root.as_str());
    assert_eq!(launch["env"]["TERM"], "dumb");
}

#[test]
fn the_runtime_path_is_the_output_the_sources_and_the_environment() {
    let workspace = project("");
    let root = workspace.root().to_string_lossy().into_owned();
    let mut command = oxabl(&workspace, &["--print-command", "--json", "src/a.p"]);
    let installed = ["/opt/dlc/OpenEdge.Core.pl", "/opt/dlc/tty"];
    command.env("PROPATH", installed.join(PATH_SEPARATOR));
    let launch: Value = serde_json::from_str(&stdout(&run(command))).unwrap();
    let expected = [
        below(&root, "build/r"),
        below(&root, "src"),
        installed[0].to_string(),
        installed[1].to_string(),
    ];
    assert_eq!(words(&launch["propath"]), expected);
    assert_eq!(launch["env"]["PROPATH"], expected.join(PATH_SEPARATOR));
}

#[test]
fn a_program_is_named_by_its_path_below_the_first_directory_that_holds_it() {
    let workspace = project("");
    workspace.write("src/ar/post.p", "/* FAKE-SAY posted */\n");
    // A file is named below its directory, as this system writes it; a name that no directory
    // holds stays as it was typed.
    let by_file = printed(&workspace, &["src/ar/post.p"]);
    assert_eq!(by_file["program"], below("", "ar/post.p").as_str());
    let by_name = printed(&workspace, &["ar/post.p"]);
    assert_eq!(by_name["program"], "ar/post.p");
    workspace.write("elsewhere/x.p", "");
    let outside = printed(&workspace, &["elsewhere/x.p"]);
    assert_eq!(
        outside["program"].as_str(),
        Some(below(workspace.root(), "elsewhere/x.p").as_str())
    );
}

#[test]
fn run_settings_choose_the_startup_procedure_the_mode_and_the_parameters() {
    let workspace = project(
        "[run]\nstartup = \"a.p\"\nmode = \"character\"\nparameters = [\"-param\", \"demo\"]\n",
    );
    let launch = printed(&workspace, &[]);
    let command = words(&launch["command"]);
    assert_eq!(launch["mode"], "character");
    assert!(!command.contains(&"-b"), "{command:?}");
    assert_eq!(
        command[command.len() - 4..],
        ["-p", "a.p", "-param", "demo"]
    );
    let batch = printed(&workspace, &["--mode", "batch"]);
    assert!(words(&batch["command"]).contains(&"-b"));
}

#[test]
fn a_run_command_of_its_own_replaces_the_derived_one() {
    // The program of the command is a file that exists on every system, so the command needs no
    // container tool on the machine that runs the test.
    let client = fake_avm().to_string_lossy().into_owned();
    let workspace = project(&format!(
        "[run]\ncommand = [{client:?}, \"exec\", \"-it\", \"-e\", \"PROPATH={{propath}}\", \"-w\", \"{{root}}\", \"dev\", \"_progres\", \"-p\", \"{{program}}\"]\n"
    ));
    let root = workspace.root().to_string_lossy().into_owned();
    let launch = printed(&workspace, &["a.p"]);
    let propath = format!(
        "{}{PATH_SEPARATOR}{}",
        below(&root, "build/r"),
        below(&root, "src")
    );
    assert_eq!(
        words(&launch["command"]),
        [
            client.as_str(),
            "exec",
            "-it",
            "-e",
            &format!("PROPATH={propath}"),
            "-w",
            &root,
            "dev",
            "_progres",
            "-p",
            "a.p"
        ]
    );
}

#[test]
fn the_worker_root_replaces_the_host_root_in_the_session() {
    let workspace = project("");
    let config = fs::read_to_string(workspace.path("oxabl.toml")).unwrap();
    workspace.write(
        "oxabl.toml",
        &config.replace("env = {", "root = \"/work\"\nenv = {"),
    );
    let launch = printed(&workspace, &["a.p"]);
    assert_eq!(words(&launch["propath"]), ["/work/build/r", "/work/src"]);
    assert!(words(&launch["command"]).contains(&"/work/env.json"));
}

#[test]
fn an_overlay_sets_the_run_table_and_an_unknown_run_key_is_refused() {
    let workspace = project("");
    workspace.write("overlay.toml", "[run]\nstartup = \"a.p\"\n");
    let launch = printed(&workspace, &["--config-overlay", "overlay.toml"]);
    assert_eq!(launch["program"], "a.p");
    workspace.write(
        "oxabl.toml",
        &format!(
            "{}\n[run]\nstarup = \"a.p\"\n",
            fs::read_to_string(workspace.path("oxabl.toml")).unwrap()
        ),
    );
    let output = run(oxabl(&workspace, &["--print-command", "a.p"]));
    assert_eq!(output.status.code(), Some(2));
    assert!(stderr(&output).contains("starup"), "{}", stderr(&output));
}

#[test]
fn the_session_runs_the_program_and_ends_with_its_exit_code() {
    let workspace = project("");
    let output = run(oxabl(&workspace, &["src/a.p"]));
    assert_eq!(output.status.code(), Some(0), "{}", stderr(&output));
    assert!(
        stdout(&output).contains("SAYS hello"),
        "{}",
        stdout(&output)
    );
    let missing = run(oxabl(&workspace, &["nowhere.p"]));
    assert_eq!(missing.status.code(), Some(1));
    assert!(stderr(&missing).contains("\"nowhere.p\" was not found"));
}

#[test]
fn a_run_without_a_program_or_with_a_class_says_what_is_wrong() {
    let workspace = project("");
    let none = run(oxabl(&workspace, &["--print-command"]));
    assert_eq!(none.status.code(), Some(2));
    assert!(stderr(&none).contains("[run].startup"), "{}", stderr(&none));
    let class = run(oxabl(&workspace, &["--print-command", "src/pkg/Foo.cls"]));
    assert_eq!(class.status.code(), Some(2));
    assert!(stderr(&class).contains("class"), "{}", stderr(&class));
}

#[cfg(windows)]
#[test]
fn the_graphical_client_and_the_appbuilder_start_on_windows() {
    let workspace = project("");
    let gui = printed(&workspace, &["--mode", "gui", "a.p"]);
    assert_eq!(gui["mode"], "gui");
    assert_eq!(gui["program"], "a.p");
    let builder = printed(&workspace, &["--tool", "appbuilder"]);
    assert_eq!(builder["mode"], "gui");
    assert_eq!(builder["tool"], "appbuilder");
    assert_eq!(builder["program"], "_ab.p");
    let config = fs::read_to_string(workspace.path("oxabl.toml")).unwrap();
    workspace.write("oxabl.toml", &format!("{config}\n[run]\nmode = \"gui\"\n"));
    let configured = printed(&workspace, &["a.p"]);
    assert_eq!(configured["mode"], "gui");
}

#[cfg(not(windows))]
#[test]
fn the_graphical_client_and_the_appbuilder_need_windows() {
    let workspace = project("");
    let gui = run(oxabl(
        &workspace,
        &["--mode", "gui", "--print-command", "a.p"],
    ));
    assert_eq!(gui.status.code(), Some(2));
    assert!(stderr(&gui).contains("needs Windows"), "{}", stderr(&gui));
    assert!(stderr(&gui).contains("batch"), "{}", stderr(&gui));
    let builder = run(oxabl(
        &workspace,
        &["--tool", "appbuilder", "--print-command"],
    ));
    assert_eq!(builder.status.code(), Some(2));
    assert!(
        stderr(&builder).contains("AppBuilder requires Windows"),
        "{}",
        stderr(&builder)
    );
    let config = fs::read_to_string(workspace.path("oxabl.toml")).unwrap();
    workspace.write("oxabl.toml", &format!("{config}\n[run]\nmode = \"gui\"\n"));
    let configured = run(oxabl(&workspace, &["--print-command", "a.p"]));
    assert_eq!(configured.status.code(), Some(2));
    assert!(
        stderr(&configured).contains("needs Windows"),
        "{}",
        stderr(&configured)
    );
}

#[test]
fn a_tool_or_mode_that_does_not_exist_is_a_usage_error() {
    let workspace = project("");
    for args in [["--mode", "web"], ["--tool", "nothing"]] {
        let output = run(oxabl(&workspace, &[args[0], args[1], "--print-command"]));
        assert_eq!(output.status.code(), Some(2), "{args:?}");
    }
}

#[test]
fn the_character_tools_start_with_the_project_settings() {
    let workspace = project("[run]\nparameters = [\"-param\", \"demo\"]\n");
    for (tool, program) in [("dictionary", "_dict.p"), ("editor", "_edit.p")] {
        let launch = printed(&workspace, &["--tool", tool]);
        let command = words(&launch["command"]);
        // On Windows the tools of the dictionary and the editor are the graphical ones.
        assert_eq!(
            launch["mode"],
            if cfg!(windows) { "gui" } else { "character" }
        );
        assert_eq!(launch["tool"], tool);
        assert!(!command.contains(&"-b"), "{command:?}");
        assert_eq!(
            command[command.len() - 4..],
            ["-p", program, "-param", "demo"]
        );
        let propath = launch["env"]["PROPATH"].as_str().unwrap();
        let src = format!("{}src", std::path::MAIN_SEPARATOR);
        assert!(propath.contains(&src), "{propath}");
    }
}

#[cfg(unix)]
/// A fake installation: `bin/_progres` and `bin/proenv`.
fn installation(workspace: &Workspace) -> String {
    for script in ["bin/_progres", "bin/proenv"] {
        let path = workspace.write(&format!("dlc/{script}"), "#!/bin/sh\nexit 0\n");
        fs::set_permissions(&path, fs::Permissions::from_mode(0o755)).unwrap();
    }
    workspace.path("dlc").to_string_lossy().into_owned()
}

#[cfg(unix)]
#[test]
fn proenv_is_the_script_of_the_installation() {
    let workspace = project("");
    let dlc = installation(&workspace);
    let mut command = oxabl(
        &workspace,
        &["--tool", "proenv", "--print-command", "--json"],
    );
    command.env("DLC", &dlc);
    let launch: Value = serde_json::from_str(&stdout(&run(command))).unwrap();
    assert_eq!(words(&launch["command"]), [format!("{dlc}/bin/proenv")]);
    assert_eq!(launch["env"]["DLC"], dlc.as_str());
}

#[cfg(unix)]
#[test]
fn a_project_with_no_worker_command_uses_the_client_of_the_installation() {
    let workspace = Workspace::bare();
    workspace.write(
        "oxabl.toml",
        "[workspace]\nname = \"bare\"\n\n[run]\nstartup = \"a.p\"\n",
    );
    let dlc = installation(&workspace);
    let mut command = oxabl(&workspace, &["--print-command", "--json"]);
    command.env("DLC", &dlc);
    let launch: Value = serde_json::from_str(&stdout(&run(command))).unwrap();
    assert_eq!(
        words(&launch["command"]),
        [
            format!("{dlc}/bin/_progres"),
            "-b".to_string(),
            "-p".to_string(),
            "a.p".to_string()
        ]
    );
}

/// The one message that a missing installation gives: one line, naming the
/// program and the two ways to fix it, with exit code 3.
fn assert_one_message(output: &std::process::Output, program: &str) {
    assert_eq!(output.status.code(), Some(3), "{}", stderr(output));
    let text = stderr(output);
    assert_eq!(text.lines().count(), 1, "{text}");
    assert!(text.contains("OpenEdge was not found"), "{text}");
    assert!(text.contains(&format!("`{program}`")), "{text}");
    assert!(text.contains("DLC"), "{text}");
}

#[test]
fn a_missing_installation_gives_one_clear_message() {
    let workspace = Workspace::bare();
    workspace.write(
        "oxabl.toml",
        "[workspace]\nname = \"bare\"\n\n[run]\nstartup = \"a.p\"\n",
    );
    let mut empty_path = oxabl(&workspace, &[]);
    empty_path.env("PATH", workspace.root());
    assert_one_message(&run(empty_path), CLIENT);

    let mut printing = oxabl(&workspace, &["--print-command"]);
    printing.env("PATH", workspace.root());
    assert_one_message(&run(printing), CLIENT);

    let configured = project("");
    let config = fs::read_to_string(configured.path("oxabl.toml")).unwrap();
    let fake = fake_avm().to_string_lossy().into_owned();
    // The path is written as a TOML string, with its backslashes doubled on Windows.
    configured.write(
        "oxabl.toml",
        &config.replace(&format!("{fake:?}"), "\"gone-client\""),
    );
    assert_one_message(
        &run(oxabl(&configured, &["--print-command", "a.p"])),
        "gone-client",
    );

    let mut proenv = oxabl(&workspace, &["--tool", "proenv"]);
    proenv.env("PATH", workspace.root());
    let output = run(proenv);
    assert_eq!(output.status.code(), Some(3));
    assert!(
        stderr(&output).contains("DLC is not set"),
        "{}",
        stderr(&output)
    );
}

#[test]
fn the_installation_directory_is_named_when_it_lacks_the_client() {
    let workspace = Workspace::bare();
    workspace.write(
        "oxabl.toml",
        "[workspace]\nname = \"bare\"\n\n[run]\nstartup = \"a.p\"\n",
    );
    let mut command = oxabl(&workspace, &["--print-command"]);
    command
        .env("PATH", workspace.root())
        .env("DLC", workspace.path("nowhere"));
    let output = run(command);
    assert_eq!(output.status.code(), Some(3));
    let bin = below("", "nowhere/bin");
    assert!(stderr(&output).contains(&bin), "{}", stderr(&output));
    assert!(stderr(&output).contains(CLIENT), "{}", stderr(&output));
}

#[cfg(unix)]
/// A project whose worker command is `command` (a TOML array), with `extra`
/// after it.
fn with_command(command: &str, extra: &str) -> Workspace {
    let workspace = Workspace::bare();
    workspace.write(
        "oxabl.toml",
        &format!(
            "[workspace]\nname = \"bare\"\n\n[workspace.sources]\ndirectories = [\"src\"]\n\n[build.workers]\ncommand = {command}\n\n{extra}\n"
        ),
    );
    workspace.write("src/a.p", "");
    workspace
}

#[cfg(unix)]
#[test]
fn a_bare_name_that_only_the_installation_holds_is_started_by_its_path() {
    let workspace = with_command(
        "[\"_progres\", \"-b\", \"-p\", \"{program}\"]",
        "[run]\nstartup = \"a.p\"\n",
    );
    let dlc = installation(&workspace);
    let mut started = oxabl(&workspace, &[]);
    started.env("DLC", &dlc).env("PATH", workspace.root());
    let output = run(started);
    assert_eq!(output.status.code(), Some(0), "{}", stderr(&output));

    let mut printing = oxabl(&workspace, &["--print-command", "--json"]);
    printing.env("DLC", &dlc).env("PATH", workspace.root());
    let launch: Value = serde_json::from_str(&stdout(&run(printing))).unwrap();
    assert_eq!(words(&launch["command"])[0], format!("{dlc}/bin/_progres"));
}

/// Sets the modification time of `path` to `seconds` before now.
fn age(path: &std::path::Path, seconds: u64) {
    let file = fs::File::options().write(true).open(path).unwrap();
    let then = std::time::SystemTime::now() - std::time::Duration::from_secs(seconds);
    file.set_modified(then).unwrap();
}

#[test]
fn old_r_code_that_the_runtime_would_run_is_a_warning() {
    let workspace = project("");
    let rcode = workspace.write("build/r/a.r", "r-code");
    age(&rcode, 100);
    let launch = printed(&workspace, &["src/a.p"]);
    let warnings = launch["warnings"].as_array().unwrap();
    assert_eq!(warnings.len(), 1, "{warnings:?}");
    let text = warnings[0].as_str().unwrap();
    let (old_rcode, source) = (below("", "build/r/a.r"), below("", "src/a.p"));
    assert!(
        text.contains(&format!("{old_rcode} is older than")),
        "{text}"
    );
    assert!(text.contains(&source), "{text}");
    let mut command = oxabl(&workspace, &["--print-command", "src/a.p"]);
    command.env("TERM", "dumb");
    let output = run(command);
    assert!(
        stderr(&output).contains(&format!("warning: {old_rcode} is older")),
        "{}",
        stderr(&output)
    );

    age(&workspace.path("src/a.p"), 200);
    let fresh = printed(&workspace, &["src/a.p"]);
    assert_eq!(fresh["warnings"], serde_json::json!([]));
    let other = printed(&workspace, &["src/pkg/none.p"]);
    assert_eq!(other["warnings"], serde_json::json!([]));
}

#[test]
fn a_source_that_comes_first_on_the_path_is_not_old_r_code() {
    let workspace = project("");
    let rcode = workspace.write("lib/a.r", "r-code");
    age(&rcode, 100);
    let config = fs::read_to_string(workspace.path("oxabl.toml")).unwrap();
    workspace.write(
        "oxabl.toml",
        &config.replace(
            "include_paths = [\"src\"]",
            "include_paths = [\"src\", \"lib\"]",
        ),
    );
    let launch = printed(&workspace, &["src/a.p"]);
    assert_eq!(launch["warnings"], serde_json::json!([]));
}

#[cfg(unix)]
#[test]
fn a_program_that_no_path_entry_holds_is_named_for_the_session_root_too() {
    let workspace = with_command(
        "[\"_progres\", \"-p\", \"{program}\"]",
        "[run]\nstartup = \"src/a.p\"\n",
    );
    let config = fs::read_to_string(workspace.path("oxabl.toml")).unwrap();
    workspace.write(
        "oxabl.toml",
        &config.replace("[build.workers]\n", "[build.workers]\nroot = \"/work\"\n"),
    );
    let dlc = installation(&workspace);
    let mut command = oxabl(&workspace, &["--print-command", "--json"]);
    command.env("DLC", &dlc).env("PATH", workspace.root());
    let launch: Value = serde_json::from_str(&stdout(&run(command))).unwrap();
    assert_eq!(launch["program"], "/work/src/a.p");
    assert_eq!(words(&launch["command"]).last(), Some(&"/work/src/a.p"));
    assert_eq!(launch["propath"], serde_json::json!([]));
    assert!(launch["env"].get("PROPATH").is_none(), "{}", launch["env"]);
}

#[cfg(unix)]
#[test]
fn only_the_word_that_the_command_put_there_is_the_program() {
    let fake = fake_avm().to_string_lossy().into_owned();
    let cases: [(&str, &str, &[u64]); 7] = [
        ("[\"fake\", \"-p\", \"{program}\"]", "", &[3]),
        (
            "[\"fake\"]",
            "command = [\"fake\", \"-p\", \"{program}\", \"-x\"]",
            &[2],
        ),
        (
            "[\"fake\"]",
            "command = [\"fake\", \"{program}\", \"-x\"]",
            &[],
        ),
        (
            "[\"fake\"]",
            "command = [\"sh\", \"-e\", \"{program}\"]",
            &[],
        ),
        (
            "[\"fake\"]",
            "command = [\"sh\", \"-c\", \"exec \\\"$0\\\"\", \"{program}\"]",
            &[],
        ),
        ("[\"fake\"]", "command = [\"{program}\", \"-x\"]", &[]),
        (
            "[\"fake\"]",
            "command = [\"bash\", \"-lc\", \"fake -p {program}\"]",
            &[],
        ),
    ];
    for (command, run_table, expected) in cases {
        let workspace = with_command(
            &command.replace("fake", &fake),
            &format!(
                "[run]\nstartup = \"a.p\"\n{}\n",
                run_table.replace("fake", &fake)
            ),
        );
        // The program of the third case is the file name itself.
        fs::set_permissions(workspace.path("src/a.p"), fs::Permissions::from_mode(0o755)).unwrap();
        let mut printing = oxabl(&workspace, &["--print-command", "--json"]);
        let system = std::env::var("PATH").unwrap_or_default();
        printing.env(
            "PATH",
            format!("{}:{system}", workspace.path("src").display()),
        );
        let output = run(printing);
        assert!(output.status.success(), "stderr: {}", stderr(&output));
        let launch: Value = serde_json::from_str(&stdout(&output)).unwrap();
        let at: Vec<u64> = launch["program_at"]
            .as_array()
            .unwrap()
            .iter()
            .map(|index| index.as_u64().unwrap())
            .collect();
        assert_eq!(at, expected, "{command} {run_table}");
    }
}

#[cfg(unix)]
#[test]
fn the_parameter_files_are_reported_as_paths_on_this_host() {
    let workspace = with_command(
        "[\"_progres\", \"-pf\", \"/work/b.pf\", \"-p\", \"{program}\"]",
        "[run]\nstartup = \"a.p\"\nparameters = [\"-pf\", \"extra.pf\"]\n",
    );
    let config = fs::read_to_string(workspace.path("oxabl.toml")).unwrap();
    workspace.write(
        "oxabl.toml",
        &config.replace("[build.workers]\n", "[build.workers]\nroot = \"/work\"\n"),
    );
    let dlc = installation(&workspace);
    let mut command = oxabl(&workspace, &["--print-command", "--json"]);
    command.env("DLC", &dlc).env("PATH", workspace.root());
    let launch: Value = serde_json::from_str(&stdout(&run(command))).unwrap();
    let root = workspace.root().to_string_lossy().into_owned();
    assert_eq!(
        words(&launch["parameter_files"]),
        [format!("{root}/b.pf"), format!("{root}/extra.pf")]
    );
}

#[test]
fn the_worker_root_is_reported_only_when_the_project_sets_one() {
    let workspace = project("");
    let worker_root = || {
        let output = run(oxabl(&workspace, &["--print-command", "--json", "src/a.p"]));
        assert!(output.status.success(), "stderr: {}", stderr(&output));
        let launch: Value = serde_json::from_str(&stdout(&output)).unwrap();
        launch["worker_root"].clone()
    };
    assert_eq!(worker_root(), Value::Null);
    let config = fs::read_to_string(workspace.path("oxabl.toml")).unwrap();
    workspace.write(
        "oxabl.toml",
        &config.replace("[build.workers]\n", "[build.workers]\nroot = \"/work\"\n"),
    );
    assert_eq!(worker_root(), Value::from("/work"));
}

#[test]
fn control_and_direction_characters_are_written_out_in_the_printed_command() {
    let workspace = project("");
    let config = fs::read_to_string(workspace.path("oxabl.toml")).unwrap();
    workspace.write(
        "oxabl.toml",
        &config.replace(
            "env = { TERM = \"dumb\" }",
            "env = { TERM = \"dumb\", NOTE = \"a\\nb\\u001b[2Jc\\u202ed\" }",
        ),
    );
    let output = run(oxabl(&workspace, &["--print-command", "src/a.p"]));
    let text = stdout(&output);
    if cfg!(windows) {
        // `cmd.exe` has no `$'...'`: each variable is a `set` line, and a hidden character is
        // written as `<U+XXXX>`, so the value stays on one line.
        assert!(
            text.contains("set \"NOTE=a<U+000A>b<U+001B>[2Jc<U+202E>d\"\n"),
            "{text:?}"
        );
    } else {
        assert_eq!(text.lines().count(), 1, "{text:?}");
        assert!(text.contains("NOTE=$'a\\nb\\x1b[2Jc\\u202ed'"), "{text:?}");
    }
    assert!(!text.contains('\u{202e}') && !text.contains('\u{1b}'));
}

#[derive(serde::Deserialize)]
struct HiddenCase {
    code: String,
    hidden: bool,
    escaped: Option<String>,
}

#[derive(serde::Deserialize)]
struct HiddenTable {
    cases: Vec<HiddenCase>,
}

/// `clients/vscode/test/hidden-characters.json` is read by the extension's
/// vitest too: the dialog and the printed command write out the same
/// characters in the same way.
#[test]
fn the_printed_command_agrees_with_the_shared_table_of_hidden_characters() {
    let path = std::path::PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .join("../../clients/vscode/test/hidden-characters.json");
    let text = fs::read_to_string(&path).unwrap_or_else(|e| panic!("{}: {e}", path.display()));
    let table: HiddenTable = serde_json::from_str(&text).expect("the table is JSON");
    assert!(table.cases.len() > 40, "the table lost its cases");
    let mut env = String::new();
    for (index, case) in table.cases.iter().enumerate() {
        let code = u32::from_str_radix(&case.code, 16).unwrap();
        env.push_str(&format!(", C{index} = \"x\\U{code:08X}x\""));
    }
    let workspace = project("");
    let config = fs::read_to_string(workspace.path("oxabl.toml")).unwrap();
    workspace.write(
        "oxabl.toml",
        &config.replace(
            "env = { TERM = \"dumb\" }",
            &format!("env = {{ TERM = \"dumb\"{env} }}"),
        ),
    );
    let output = run(oxabl(&workspace, &["--print-command", "src/a.p"]));
    assert!(output.status.success(), "stderr: {}", stderr(&output));
    let text = stdout(&output);
    for (index, case) in table.cases.iter().enumerate() {
        let code = u32::from_str_radix(&case.code, 16).unwrap();
        let c = char::from_u32(code).unwrap();
        // A Unix line holds the variables in front of the command; a `cmd.exe` text has a `set`
        // line for each variable, and writes a hidden character as `<U+XXXX>`.
        let (hidden, plain, quoted) = if cfg!(windows) {
            (
                format!("set \"C{index}=x<U+{code:04X}>x\"\n"),
                format!("set C{index}=x{c}x\n"),
                format!("set \"C{index}=x{c}x\"\n"),
            )
        } else {
            let escaped = case.escaped.as_deref().unwrap_or_default();
            (
                format!("C{index}=$'x{escaped}x' "),
                format!("C{index}=x{c}x "),
                format!("C{index}='x{c}x' "),
            )
        };
        if case.hidden {
            assert!(text.contains(&hidden), "U+{}: {text:?}", case.code);
        } else {
            assert!(
                text.contains(&plain) || text.contains(&quoted),
                "U+{}: {text:?}",
                case.code
            );
        }
    }
}

#[test]
fn a_placeholder_that_run_command_does_not_have_is_refused_when_the_configuration_loads() {
    let workspace = project("[run]\ncommand = [\"x\", \"{nope}\"]\n");
    let output = run(oxabl(&workspace, &["--print-command", "a.p"]));
    assert_eq!(output.status.code(), Some(2));
    assert!(stderr(&output).contains("nope"), "{}", stderr(&output));
    let mut build = Command::new(env!("CARGO_BIN_EXE_oxabl"));
    build
        .current_dir(workspace.root())
        .args(["build", "--plan"]);
    let output = run(build);
    assert_eq!(output.status.code(), Some(2));
    assert!(stderr(&output).contains("nope"), "{}", stderr(&output));
}
