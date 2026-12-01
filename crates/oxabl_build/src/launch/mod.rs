//! `oxabl run`: the command that starts an OpenEdge session for a person.
//!
//! The session reuses `[build.workers]`: its command (with the databases that
//! its `.pf` connects), its environment and its root. `[run]` adds what
//! differs: the kind of session, the startup procedure and extra parameters,
//! or a whole command of its own. The result is a [`Launch`]: an argument
//! list, the environment to add, the working directory. Nothing here starts a
//! process, so an editor can show the command and start it in its own terminal.

mod derive;
mod install;
mod propath;
mod tools;

use std::collections::BTreeMap;
use std::path::{Path, PathBuf};

use oxabl_workspace::RunMode;

pub use tools::Tool;

use crate::config::BuildWorkspace;
use crate::error::BuildError;
use crate::worker::command::expand_values;

/// The kind of system that the session starts on. It decides which clients
/// exist: Windows has the graphical client and tools, a Unix system the
/// character client.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Platform {
    Unix,
    Windows,
}

impl Platform {
    pub fn current() -> Self {
        match cfg!(windows) {
            true => Platform::Windows,
            false => Platform::Unix,
        }
    }

    /// The separator of the entries of a PROPATH.
    fn separator(self) -> char {
        match self {
            Platform::Unix => ':',
            Platform::Windows => ';',
        }
    }
}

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
                .map(|value| {
                    std::env::split_paths(&value)
                        .map(|entry| entry.to_string_lossy().into_owned())
                        .collect()
                })
                .unwrap_or_default(),
            cwd: std::env::current_dir().unwrap_or_default(),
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
    pub platform: Platform,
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
}

/// The command of the session that `request` asks for, in `workspace`.
pub fn resolve(workspace: &BuildWorkspace, request: &Request<'_>) -> Result<Launch, BuildError> {
    let settings = &workspace.settings;
    let workers = &workspace.config.build.workers;
    let mut env = workers.env.clone();
    if let Target::Tool(tool) = request.target
        && let Some(launch) = tools::standalone(tool, request, workspace, &env)?
    {
        return Ok(launch);
    }
    let (startup, mode) = startup_and_mode(workspace, request)?;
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
    let program = startup
        .as_deref()
        .map(|text| search.name(text, located.as_deref()));
    let entries = search.entries(workers.root.as_deref().unwrap_or(""));
    let command = command(workspace, request, program.as_deref(), mode, &entries)?;
    let separator = request.platform.separator().to_string();
    env.insert("PROPATH".to_string(), entries.join(&separator));
    install::check(&command, &env, request.environment, &settings.root)?;

    Ok(Launch {
        command,
        env,
        cwd: settings.root.clone(),
        mode,
        program,
        tool: tool_of(request),
        propath: entries,
    })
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
        Some(text) => text
            .split(request.platform.separator())
            .filter(|entry| !entry.is_empty())
            .map(str::to_string)
            .collect(),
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
            let (program, mode) = tools::program(tool, request.platform)?;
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

/// The argument list: `[run].command` with its placeholders, or the worker
/// command made into a session.
fn command(
    workspace: &BuildWorkspace,
    request: &Request<'_>,
    program: Option<&str>,
    mode: RunMode,
    entries: &[String],
) -> Result<Vec<String>, BuildError> {
    let run = &workspace.config.run;
    let workers = &workspace.config.build.workers;
    let root = workers
        .root
        .clone()
        .unwrap_or_else(|| workspace.settings.root.to_string_lossy().into_owned());
    if !run.command.is_empty() {
        let values = [
            ("root", root),
            (
                "propath",
                entries.join(&request.platform.separator().to_string()),
            ),
            ("program", program.unwrap_or_default().to_string()),
        ];
        return expand_values(&run.command, &values)
            .map_err(|error| BuildError::Usage(format!("[run].command: {error}")));
    }
    let base = match workers.command.is_empty() {
        true => vec![install::default_program(request.environment)],
        false => workers.command.clone(),
    };
    let session = derive::Session {
        root: &root,
        mode,
        platform: request.platform,
        program,
        parameters: &run.parameters,
    };
    session
        .command_from(&base)
        .map_err(|error| BuildError::Usage(format!("[build.workers].command: {error}")))
}
