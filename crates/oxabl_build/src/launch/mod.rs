//! `oxabl run`: the command that starts an OpenEdge session for a person.
//!
//! The session reuses `[build.workers]`: its command (with the databases that
//! its `.pf` connects), its environment and its root. `[run]` adds what
//! differs: the kind of session, the startup procedure and extra parameters,
//! or a whole command of its own. The result is a [`Launch`]: an argument
//! list, the environment to add, the working directory. Nothing here starts a
//! process, so an editor can show the command and start it in its own terminal.

mod derive;
mod ini;
mod install;
mod platform;
mod propath;
mod tools;
#[cfg(windows)]
mod wait;

use std::collections::BTreeMap;
use std::path::{Path, PathBuf};

use oxabl_workspace::RunMode;

pub use platform::Platform;
pub use tools::Tool;
#[cfg(windows)]
pub use wait::run_in_job;

use crate::config::BuildWorkspace;
use crate::error::BuildError;
use crate::worker::command::expand_values;

/// The placeholders of `[run].command`.
pub const RUN_PLACEHOLDERS: [&str; 3] = ["root", "propath", "program"];

/// What the process that runs `oxabl run` knows about OpenEdge.
#[derive(Debug, Clone, Default)]
pub struct Environment {
    /// The installation directory (`DLC`).
    pub dlc: Option<PathBuf>,
    /// The directories of `PATH`.
    pub path: Vec<PathBuf>,
    /// The entries of the `PROPATH` variable, which hold the installation's
    /// own libraries.
    pub propath: Vec<String>,
    /// The directory that a relative program name is relative to.
    pub cwd: PathBuf,
    /// The system that the session runs on. It sets the separator of the
    /// PROPATH, the client programs and the tools. Only a test sets it to
    /// anything but the system of this process.
    pub platform: Platform,
}

impl Environment {
    pub fn from_process() -> Self {
        let variable = |name: &str| std::env::var_os(name).filter(|value| !value.is_empty());
        Environment {
            dlc: variable("DLC").map(PathBuf::from),
            path: variable("PATH")
                .map(|value| std::env::split_paths(&value).collect())
                .unwrap_or_default(),
            propath: variable("PROPATH")
                .map(|value| match Platform::HOST {
                    Platform::Windows => Platform::Windows.split_propath(&value.to_string_lossy()),
                    Platform::Unix => std::env::split_paths(&value)
                        .map(|entry| entry.to_string_lossy().into_owned())
                        .collect(),
                })
                .unwrap_or_default(),
            cwd: std::env::current_dir().unwrap_or_default(),
            platform: Platform::HOST,
        }
    }
}

/// What to start.
#[derive(Debug, Clone, Copy)]
pub enum Target<'a> {
    /// A program, as the person typed it: a file below the workspace, or a
    /// name on the PROPATH. `None` starts `[run].startup`.
    Program(Option<&'a str>),
    /// One of the OpenEdge tools.
    Tool(Tool),
}

#[derive(Debug, Clone, Copy)]
pub struct Request<'a> {
    pub target: Target<'a>,
    /// Overrides `[run].mode` for a program.
    pub mode: Option<RunMode>,
    pub environment: &'a Environment,
}

/// The command of a session, ready to start.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Launch {
    /// The program and its arguments, with no placeholder left.
    pub command: Vec<String>,
    /// The variables to add to the environment of the process:
    /// `[build.workers].env` and the `PROPATH`.
    pub env: BTreeMap<String, String>,
    /// The directory to start in: the workspace root.
    pub cwd: PathBuf,
    pub mode: RunMode,
    /// The procedure that the session starts, as the runtime finds it.
    pub program: Option<String>,
    pub tool: Option<Tool>,
    /// The runtime PROPATH, in search order, as the session sees it.
    pub propath: Vec<String>,
    /// The places in `command` where the program name is, as this command
    /// put it there. A name anywhere else is part of the command.
    pub program_at: Vec<usize>,
    /// The files that `-pf` names in `command`, as paths on this host. The
    /// session reads them, so what they hold is part of what runs.
    pub parameter_files: Vec<PathBuf>,
    /// What a person should know before the session starts.
    pub warnings: Vec<String>,
}

/// The command of the session that `request` asks for, in `workspace`.
///
/// On Windows a command that starts an OpenEdge client gets `-basekey INI
/// -ininame <file>`: the client reads its PROPATH from the registry and
/// ignores the `PROPATH` variable, unless it is told to read an ini file. The
/// file is below `<state>/run`, named by the hash of its text, so a second
/// call with the same PROPATH writes nothing. It is the one thing that this
/// function writes.
pub fn resolve(workspace: &BuildWorkspace, request: &Request<'_>) -> Result<Launch, BuildError> {
    let settings = &workspace.settings;
    let workers = &workspace.config.build.workers;
    let worker_root = workers.root.as_deref().unwrap_or("");
    let platform = request.environment.platform;
    let mut env = workers.env.clone();
    if let Target::Tool(tool) = request.target
        && let Some(launch) = tools::standalone(tool, request, workspace, &env)?
    {
        return Ok(launch);
    }
    let (startup, mode) = startup_and_mode(workspace, request)?;
    check_mode(mode, platform)?;
    let located = propath::locate(startup.as_deref(), &settings.root, &request.environment.cwd);
    if located.as_deref().is_some_and(is_class) {
        return Err(BuildError::Usage(
            "a class cannot be started with `-p`; run a procedure".to_string(),
        ));
    }
    let base = located
        .as_deref()
        .and_then(Path::parent)
        .unwrap_or(&settings.root);
    let tail = env_propath(&env, request);
    let search = propath::Search::new(workspace, request, base, &tail);
    let host_name = startup
        .as_deref()
        .map(|text| search.name(text, located.as_deref()));
    let program = host_name
        .as_deref()
        .map(|name| search.for_session(name, worker_root));
    let entries = search.entries(worker_root);
    let propath_text = join_propath(&entries, platform)?;
    let ini = ini::planned(&settings.state_dir, &entries, platform);
    let derived = Derived {
        program: program.as_deref(),
        mode,
        propath: &propath_text,
        ini: ini.as_ref().map(ini::Ini::path_text),
    };
    let (mut command, program_at) = command(workspace, request, &derived)?;
    if entries.is_empty() {
        env.remove("PROPATH");
    } else {
        env.insert("PROPATH".to_string(), propath_text);
    }
    install::check(&mut command, &env, request.environment, &settings.root)?;
    if let Some(ini) = ini.filter(|ini| command.iter().any(|word| word == ini.path_text())) {
        ini.write()?;
    }
    let warnings = stale_warning(
        &search,
        host_name.as_deref(),
        located.as_deref(),
        &settings.root,
    );
    let parameter_files = parameter_files(&command, &settings.root, worker_root);

    Ok(Launch {
        command,
        env,
        cwd: settings.root.clone(),
        mode,
        program,
        tool: tool_of(request),
        propath: entries,
        program_at,
        parameter_files,
        warnings,
    })
}

/// The graphical client needs Windows.
fn check_mode(mode: RunMode, platform: Platform) -> Result<(), BuildError> {
    match mode == RunMode::Gui && !platform.is_windows() {
        true => Err(BuildError::Usage(
            "the graphical client (mode gui) needs Windows; use mode batch or character"
                .to_string(),
        )),
        false => Ok(()),
    }
}

/// The warning that the session would run r-code older than its source, as a
/// list of none or one.
fn stale_warning(
    search: &propath::Search,
    name: Option<&str>,
    source: Option<&Path>,
    root: &Path,
) -> Vec<String> {
    name.and_then(|name| search.stale_rcode(name, source))
        .map(|stale| stale.warning(root))
        .into_iter()
        .collect()
}

/// What the command of a session is made from, besides the workspace and the
/// request.
struct Derived<'a> {
    program: Option<&'a str>,
    mode: RunMode,
    /// The PROPATH as the text of the `{propath}` placeholder.
    propath: &'a str,
    /// The ini file that gives a Windows client its PROPATH, if one is made.
    ini: Option<&'a str>,
}

/// The entries as the text of a PROPATH. The Windows AVM splits it at each
/// comma, so an entry that has one cannot be passed. The generated `.ini`
/// file holds one entry per line, so an entry with a line break or a NUL
/// cannot be passed either.
fn join_propath(entries: &[String], platform: Platform) -> Result<String, BuildError> {
    if platform.is_windows() {
        if let Some(entry) = entries.iter().find(|entry| entry.contains(',')) {
            return Err(BuildError::Usage(format!(
                "the PROPATH entry `{entry}` has a comma, and the OpenEdge PROPATH on Windows is comma-separated"
            )));
        }
        if let Some(entry) = entries
            .iter()
            .find(|entry| entry.contains(['\r', '\n', '\0']))
        {
            let shown = entry.escape_default();
            return Err(BuildError::Usage(format!(
                "the PROPATH entry `{shown}` has a carriage return, a line feed or a NUL character, which the generated ini file cannot hold"
            )));
        }
    }
    Ok(entries.join(platform.separator()))
}

/// The files that `-pf` names, on this host: a path below the worker root is
/// below the host root, a relative one is read from the root.
fn parameter_files(command: &[String], root: &Path, worker_root: &str) -> Vec<PathBuf> {
    command
        .windows(2)
        .filter(|pair| pair[0] == "-pf")
        .map(|pair| {
            let named = Path::new(&pair[1]);
            match (worker_root, named.strip_prefix(worker_root)) {
                ("", _) | (_, Err(_)) => root.join(named),
                (_, Ok(rest)) => root.join(rest),
            }
        })
        .collect()
}

fn tool_of(request: &Request<'_>) -> Option<Tool> {
    match request.target {
        Target::Tool(tool) => Some(tool),
        Target::Program(_) => None,
    }
}

fn is_class(file: &Path) -> bool {
    file.extension()
        .is_some_and(|extension| extension.eq_ignore_ascii_case("cls"))
}

/// The entries of an explicit `PROPATH` in `[build.workers].env`, else those
/// of the process: the tail of the runtime PROPATH.
fn env_propath(env: &BTreeMap<String, String>, request: &Request<'_>) -> Vec<String> {
    match env.get("PROPATH") {
        Some(text) => request.environment.platform.split_propath(text),
        None => request.environment.propath.clone(),
    }
}

/// The startup procedure and the mode of a program, or of a tool that is a
/// procedure.
fn startup_and_mode(
    workspace: &BuildWorkspace,
    request: &Request<'_>,
) -> Result<(Option<String>, RunMode), BuildError> {
    let run = &workspace.config.run;
    match request.target {
        Target::Tool(tool) => {
            let (program, mode) = tools::program(tool, request.environment.platform)?;
            Ok((Some(program.to_string()), mode))
        }
        Target::Program(named) => {
            let startup = named.map(str::to_string).or_else(|| run.startup.clone());
            match startup {
                Some(startup) if !startup.is_empty() => {
                    Ok((Some(startup), request.mode.unwrap_or(run.mode)))
                }
                _ => Err(BuildError::Usage(
                    "no program to run: name one, or set [run].startup".to_string(),
                )),
            }
        }
    }
}

/// The argument list, and where the program name is in it: `[run].command`
/// with its placeholders, or the worker command made into a session. In
/// `[run].command` the name is hidden only where a word is exactly
/// `{program}` and the word before it is exactly `-p`: anywhere else the
/// word may be a file that a shell or an `env` runs, so it stays in the key.
fn command(
    workspace: &BuildWorkspace,
    request: &Request<'_>,
    derived: &Derived<'_>,
) -> Result<(Vec<String>, Vec<usize>), BuildError> {
    let Derived {
        program,
        mode,
        propath,
        ini,
    } = *derived;
    let run = &workspace.config.run;
    let workers = &workspace.config.build.workers;
    let root = workers
        .root
        .clone()
        .unwrap_or_else(|| workspace.settings.root.to_string_lossy().into_owned());
    if !run.command.is_empty() {
        let values = [
            ("root", root),
            ("propath", propath.to_string()),
            ("program", program.unwrap_or_default().to_string()),
        ];
        let words = expand_values(&run.command, &values)
            .map_err(|error| BuildError::Usage(format!("[run].command: {error}")))?;
        let at = (1..run.command.len())
            .filter(|&index| run.command[index] == "{program}" && run.command[index - 1] == "-p")
            .collect();
        return Ok((words, at));
    }
    let base = match workers.command.is_empty() {
        true => vec![install::default_program(request.environment, mode)],
        false => workers.command.clone(),
    };
    let session = derive::Session {
        root: &root,
        mode,
        program,
        parameters: &run.parameters,
        platform: request.environment.platform,
        ini,
    };
    session
        .command_from(&base)
        .map_err(|error| BuildError::Usage(format!("[build.workers].command: {error}")))
}

#[cfg(test)]
mod tests {
    use std::fs;

    use super::*;

    /// A workspace with `src/a.p`, and a fake installation with the named
    /// files in `dlc/bin`.
    struct Fixture {
        dir: tempfile::TempDir,
        workspace: BuildWorkspace,
    }

    fn fixture(config: &str, bin: &[&str]) -> Fixture {
        fixture_with("\"src\"", config, bin)
    }

    /// `include_paths` is the text inside the brackets.
    fn fixture_with(include_paths: &str, config: &str, bin: &[&str]) -> Fixture {
        let dir = tempfile::tempdir().unwrap();
        let root = dir.path().join("w");
        fs::create_dir_all(root.join("src")).unwrap();
        fs::write(root.join("src/a.p"), "MESSAGE 1.\n").unwrap();
        fs::write(
            root.join("oxabl.toml"),
            format!(
                "[workspace]\nname = \"w\"\n\n[workspace.sources]\ndirectories = [\"src\"]\ninclude_paths = [{include_paths}]\n\n[build]\noutput = \"build/r\"\n\n{config}\n"
            ),
        )
        .unwrap();
        fs::create_dir_all(dir.path().join("dlc/bin")).unwrap();
        for name in bin {
            fs::write(dir.path().join("dlc/bin").join(name), "").unwrap();
        }
        let workspace = BuildWorkspace::open_with(Some(&root), None, None).unwrap();
        Fixture { dir, workspace }
    }

    impl Fixture {
        fn environment(&self, platform: Platform) -> Environment {
            Environment {
                dlc: Some(self.dir.path().join("dlc")),
                path: Vec::new(),
                propath: Vec::new(),
                cwd: self.workspace.settings.root.clone(),
                platform,
            }
        }

        fn launch(
            &self,
            platform: Platform,
            target: Target<'_>,
            mode: Option<RunMode>,
        ) -> Result<Launch, BuildError> {
            let environment = self.environment(platform);
            resolve(
                &self.workspace,
                &Request {
                    target,
                    mode,
                    environment: &environment,
                },
            )
        }

        fn bin(&self, name: &str) -> String {
            self.dir
                .path()
                .join("dlc")
                .join("bin")
                .join(name)
                .to_string_lossy()
                .into_owned()
        }
    }

    const WORKER: &str =
        "[build.workers]\ncommand = [\"_progres.exe\", \"-b\", \"-q\", \"-p\", \"{program}\"]\n";

    fn program<'a>() -> Target<'a> {
        Target::Program(Some("src/a.p"))
    }

    #[test]
    fn a_windows_batch_session_reads_its_propath_from_a_generated_ini_file() {
        let fixture = fixture(WORKER, &["_progres.exe"]);
        let launch = fixture.launch(Platform::Windows, program(), None).unwrap();
        let command = &launch.command;
        assert_eq!(command[0], fixture.bin("_progres.exe"));
        assert_eq!(command[1..4], ["-basekey", "INI", "-ininame"]);
        assert_eq!(command[5..], ["-b", "-q", "-p", "a.p"]);
        assert_eq!(launch.program_at, [command.len() - 1]);
        let file = &command[4];
        assert!(file.ends_with(".ini"), "{file}");
        let propath = launch.env["PROPATH"].clone();
        assert_eq!(propath, launch.propath.join(","));
        assert!(propath.contains(','), "{propath}");
        assert_eq!(
            fs::read_to_string(file).unwrap(),
            format!("[Startup]\r\nPROPATH={propath}\r\n[WinChar Startup]\r\nPROPATH={propath}\r\n")
        );
    }

    #[test]
    fn a_second_call_with_the_same_propath_names_and_keeps_the_same_file() {
        let fixture = fixture(WORKER, &["_progres.exe"]);
        let first = fixture.launch(Platform::Windows, program(), None).unwrap();
        let second = fixture.launch(Platform::Windows, program(), None).unwrap();
        assert_eq!(first.command[4], second.command[4]);
        let run = fixture.workspace.settings.state_dir.join("run");
        assert_eq!(fs::read_dir(run).unwrap().count(), 1);
    }

    #[test]
    fn a_unix_session_gets_a_colon_propath_and_no_ini_file() {
        let fixture = fixture_unix();
        let launch = fixture.launch(Platform::Unix, program(), None).unwrap();
        assert!(!launch.command.iter().any(|word| word == "-ininame"));
        assert!(launch.env["PROPATH"].contains(':'));
        assert!(!launch.env["PROPATH"].contains(','));
        assert!(!fixture.workspace.settings.state_dir.join("run").exists());
    }

    #[cfg(unix)]
    fn fixture_unix() -> Fixture {
        use std::os::unix::fs::PermissionsExt;
        let fixture = fixture(
            "[build.workers]\ncommand = [\"_progres\", \"-b\", \"-p\", \"{program}\"]\n",
            &["_progres"],
        );
        let path = fixture.dir.path().join("dlc/bin/_progres");
        fs::set_permissions(path, fs::Permissions::from_mode(0o755)).unwrap();
        fixture
    }

    #[cfg(not(unix))]
    fn fixture_unix() -> Fixture {
        fixture(
            "[build.workers]\ncommand = [\"_progres\", \"-b\", \"-p\", \"{program}\"]\n",
            &["_progres"],
        )
    }

    #[test]
    fn the_graphical_client_is_prowin_and_takes_no_batch_flag() {
        let fixture = fixture(WORKER, &["_progres.exe", "prowin.exe"]);
        let launch = fixture
            .launch(Platform::Windows, program(), Some(RunMode::Gui))
            .unwrap();
        assert_eq!(launch.mode, RunMode::Gui);
        assert_eq!(launch.command[0], fixture.bin("prowin.exe"));
        assert!(!launch.command.iter().any(|word| word == "-b"));
        assert!(launch.command.iter().any(|word| word == "-ininame"));
    }

    #[test]
    fn with_no_command_the_graphical_client_falls_back_to_the_32_bit_one() {
        let only32 = fixture("", &["prowin32.exe", "_progres.exe"]);
        let gui = only32
            .launch(Platform::Windows, program(), Some(RunMode::Gui))
            .unwrap();
        assert_eq!(gui.command[0], only32.bin("prowin32.exe"));
        let batch = only32.launch(Platform::Windows, program(), None).unwrap();
        assert_eq!(batch.command[0], only32.bin("_progres.exe"));
        let both = fixture("", &["prowin32.exe", "prowin.exe"]);
        let gui = both
            .launch(Platform::Windows, program(), Some(RunMode::Gui))
            .unwrap();
        assert_eq!(gui.command[0], both.bin("prowin.exe"));
    }

    #[test]
    fn a_graphical_session_on_unix_is_refused_with_the_reason() {
        let fixture = fixture_unix();
        let refused = fixture
            .launch(Platform::Unix, program(), Some(RunMode::Gui))
            .unwrap_err();
        assert!(matches!(refused, BuildError::Usage(_)), "{refused}");
        assert!(refused.to_string().contains("needs Windows"), "{refused}");
    }

    #[test]
    fn the_configured_mode_gui_is_refused_on_unix_too() {
        let fixture = fixture(
            "[build.workers]\ncommand = [\"_progres\", \"-p\", \"{program}\"]\n\n[run]\nmode = \"gui\"\n",
            &[],
        );
        let refused = fixture.launch(Platform::Unix, program(), None).unwrap_err();
        assert!(refused.to_string().contains("gui"), "{refused}");
    }

    #[test]
    fn the_windows_tools_are_graphical_and_the_appbuilder_runs_there() {
        let fixture = fixture(WORKER, &["_progres.exe", "prowin.exe"]);
        for (tool, procedure) in [
            (Tool::Dictionary, "_dict.p"),
            (Tool::Editor, "_edit.p"),
            (Tool::AppBuilder, "_ab.p"),
        ] {
            let launch = fixture
                .launch(Platform::Windows, Target::Tool(tool), None)
                .unwrap();
            assert_eq!(launch.mode, RunMode::Gui, "{tool:?}");
            assert_eq!(launch.tool, Some(tool));
            assert_eq!(launch.command[0], fixture.bin("prowin.exe"), "{tool:?}");
            assert!(
                launch
                    .command
                    .windows(2)
                    .any(|pair| pair == ["-p", procedure])
            );
            assert!(!launch.command.iter().any(|word| word == "-b"));
        }
    }

    #[test]
    fn the_appbuilder_is_refused_on_unix_before_anything_is_looked_for() {
        let fixture = fixture("", &[]);
        let refused = fixture
            .launch(Platform::Unix, Target::Tool(Tool::AppBuilder), None)
            .unwrap_err();
        assert!(matches!(refused, BuildError::Usage(_)));
        assert!(refused.to_string().contains("AppBuilder requires Windows"));
    }

    #[test]
    fn proenv_on_windows_is_the_batch_file_in_a_cmd_that_stays_open() {
        let fixture = fixture("", &["proenv.bat"]);
        let launch = fixture
            .launch(Platform::Windows, Target::Tool(Tool::Proenv), None)
            .unwrap();
        assert_eq!(
            launch.command,
            [
                "cmd.exe".to_string(),
                "/k".to_string(),
                fixture.bin("proenv.bat")
            ]
        );
        assert_eq!(
            launch.env["DLC"],
            fixture.dir.path().join("dlc").to_string_lossy()
        );
    }

    #[test]
    fn proenv_without_its_batch_file_says_that_openedge_was_not_found() {
        let fixture = fixture("", &[]);
        let missing = fixture
            .launch(Platform::Windows, Target::Tool(Tool::Proenv), None)
            .unwrap_err();
        assert!(
            missing.to_string().contains("OpenEdge was not found"),
            "{missing}"
        );
        assert!(missing.to_string().contains("proenv.bat"), "{missing}");
    }

    #[test]
    fn a_command_with_its_own_ini_file_or_an_own_command_gets_none() {
        let own_ini = fixture(
            "[build.workers]\ncommand = [\"_progres.exe\", \"-basekey\", \"INI\", \"-ininame\", \"mine.ini\", \"-p\", \"{program}\"]\n",
            &["_progres.exe"],
        );
        let launch = own_ini.launch(Platform::Windows, program(), None).unwrap();
        assert_eq!(
            launch.command.iter().filter(|w| *w == "-ininame").count(),
            1
        );
        assert!(launch.command.contains(&"mine.ini".to_string()));
        assert!(!own_ini.workspace.settings.state_dir.join("run").exists());

        let own_command = fixture(
            "[run]\ncommand = [\"_progres.exe\", \"-p\", \"{program}\", \"-pf\", \"x.pf\"]\n",
            &["_progres.exe"],
        );
        let launch = own_command
            .launch(Platform::Windows, program(), None)
            .unwrap();
        assert_eq!(launch.command[1..], ["-p", "a.p", "-pf", "x.pf"]);
        assert!(
            !own_command
                .workspace
                .settings
                .state_dir
                .join("run")
                .exists()
        );
    }

    #[test]
    fn the_propath_placeholder_is_comma_separated_on_windows() {
        let fixture = fixture(
            "[run]\ncommand = [\"_progres.exe\", \"-p\", \"{program}\", \"-param\", \"{propath}\"]\n",
            &["_progres.exe"],
        );
        let launch = fixture.launch(Platform::Windows, program(), None).unwrap();
        assert_eq!(launch.command.last().unwrap(), &launch.propath.join(","));
        assert!(launch.propath.len() >= 2);
    }

    #[test]
    fn a_propath_entry_with_a_comma_is_refused_on_windows_and_kept_on_unix() {
        let comma = |config, bin: &[&str]| fixture_with("\"src\", \"a,b\"", config, bin);
        let windows = comma(WORKER, &["_progres.exe"]);
        let refused = windows
            .launch(Platform::Windows, program(), None)
            .unwrap_err();
        assert!(matches!(refused, BuildError::Usage(_)), "{refused}");
        assert!(refused.to_string().contains("a,b"), "{refused}");
        assert!(!windows.workspace.settings.state_dir.join("run").exists());
        let unix = comma(
            "[build.workers]\ncommand = [\"_progres\", \"-b\", \"-p\", \"{program}\"]\n",
            &["_progres"],
        );
        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            let path = unix.dir.path().join("dlc/bin/_progres");
            fs::set_permissions(path, fs::Permissions::from_mode(0o755)).unwrap();
        }
        let launch = unix.launch(Platform::Unix, program(), None).unwrap();
        assert!(launch.propath.iter().any(|entry| entry.ends_with("a,b")));
    }

    #[test]
    fn a_windows_propath_entry_with_a_line_break_or_a_nul_is_refused() {
        for entry in ["a\rb", "a\nb", "a\0b"] {
            let refused = join_propath(&["src".to_string(), entry.to_string()], Platform::Windows)
                .unwrap_err();
            assert!(
                matches!(refused, BuildError::Usage(_)),
                "{entry:?}: {refused}"
            );
            let message = refused.to_string();
            assert!(message.contains("ini file"), "{entry:?}: {message}");
            assert!(!message.contains(entry), "{entry:?}: {message}");
        }
        let unix = join_propath(&["src".to_string(), "a\nb".to_string()], Platform::Unix).unwrap();
        assert_eq!(unix, "src:a\nb");
    }

    #[test]
    fn an_explicit_propath_is_split_at_the_comma_on_windows() {
        let fixture = fixture(
            &format!("{WORKER}env = {{ PROPATH = \"C:/lib,C:/other\" }}\n"),
            &["_progres.exe"],
        );
        let launch = fixture.launch(Platform::Windows, program(), None).unwrap();
        assert!(
            launch
                .propath
                .ends_with(&["C:/lib".to_string(), "C:/other".to_string()]),
            "{:?}",
            launch.propath
        );
    }
}
