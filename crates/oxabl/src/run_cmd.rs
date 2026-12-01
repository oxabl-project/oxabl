//! `oxabl run`: start an OpenEdge session with the settings of the project, or
//! print the command that would start it.

use std::os::unix::process::CommandExt;
use std::path::Path;
use std::process::{Command, ExitCode};

use oxabl_build::config::{BuildWorkspace, Overlay, OverlayOrigin};
use oxabl_build::error::BuildError;
use oxabl_build::launch::{Environment, Launch, Request, Target, Tool, resolve};
use oxabl_workspace::RunMode;
use serde_json::json;

/// What the command line asked `oxabl run` to do.
pub struct Options<'a> {
    pub root: Option<&'a Path>,
    pub config_overlay: Option<&'a Path>,
    pub mode: Option<&'a str>,
    pub tool: Option<&'a str>,
    pub print_command: bool,
    pub json: bool,
    pub program: Option<&'a str>,
}

fn fail(error: &BuildError) -> ExitCode {
    eprintln!("error: {error}");
    ExitCode::from(error.exit_code())
}

fn overlay(flag: Option<&Path>) -> Option<Overlay> {
    let named = std::env::var_os("OXABL_BUILD_OVERLAY").filter(|value| !value.is_empty());
    match (flag, named) {
        (Some(path), _) => Some(Overlay {
            path: path.to_path_buf(),
            origin: OverlayOrigin::Flag,
        }),
        (None, Some(path)) => Some(Overlay {
            path: path.into(),
            origin: OverlayOrigin::Environment,
        }),
        (None, None) => None,
    }
}

fn parse_mode(name: Option<&str>) -> Result<Option<RunMode>, BuildError> {
    match name {
        None => Ok(None),
        Some("batch") => Ok(Some(RunMode::Batch)),
        Some("character") => Ok(Some(RunMode::Character)),
        Some(other) => Err(BuildError::Usage(format!("unknown mode `{other}`"))),
    }
}

/// A character that a person cannot see as what it is: the Unicode
/// categories Cc, Cf, Zl and Zp, and the variation selectors. Std knows Cc
/// only, so the ranges of Cf are listed here; the table
/// `clients/vscode/test/hidden-characters.json` keeps them in step with the
/// extension's `HIDDEN`.
fn is_hidden(c: char) -> bool {
    c.is_control()
        || matches!(
            c,
            '\u{00AD}'
                | '\u{0600}'..='\u{0605}'
                | '\u{061C}'
                | '\u{06DD}'
                | '\u{070F}'
                | '\u{0890}'..='\u{0891}'
                | '\u{08E2}'
                | '\u{180B}'..='\u{180F}'
                | '\u{200B}'..='\u{200F}'
                | '\u{2028}'..='\u{202E}'
                | '\u{2060}'..='\u{2064}'
                | '\u{2066}'..='\u{206F}'
                | '\u{FE00}'..='\u{FE0F}'
                | '\u{FEFF}'
                | '\u{FFF9}'..='\u{FFFB}'
                | '\u{110BD}'
                | '\u{110CD}'
                | '\u{13430}'..='\u{1343F}'
                | '\u{1BCA0}'..='\u{1BCA3}'
                | '\u{1D173}'..='\u{1D17A}'
                | '\u{E0001}'
                | '\u{E0020}'..='\u{E007F}'
                | '\u{E0100}'..='\u{E01EF}'
        )
}

/// `word` as the text of a `$'...'` string, with each hidden character
/// written out.
fn escaped(word: &str) -> String {
    let mut out = String::new();
    for c in word.chars() {
        match c {
            '\\' => out.push_str("\\\\"),
            '\'' => out.push_str("\\'"),
            '\n' => out.push_str("\\n"),
            '\r' => out.push_str("\\r"),
            '\t' => out.push_str("\\t"),
            c if !is_hidden(c) => out.push(c),
            c if (c as u32) < 0x80 => out.push_str(&format!("\\x{:02x}", c as u32)),
            c if (c as u32) <= 0xFFFF => out.push_str(&format!("\\u{:04x}", c as u32)),
            c => out.push_str(&format!("\\U{:08x}", c as u32)),
        }
    }
    out
}

/// One word of a shell command line, quoted when it needs it. A hidden
/// character is written out, so the line shows what runs.
fn shell_word(word: &str) -> String {
    let plain = !word.is_empty()
        && word
            .chars()
            .all(|c| c.is_ascii_alphanumeric() || "_-./:=,@%+".contains(c));
    match (plain, word.chars().any(is_hidden)) {
        (true, _) => word.to_string(),
        (false, true) => format!("$'{}'", escaped(word)),
        (false, false) => format!("'{}'", word.replace('\'', "'\\''")),
    }
}

/// `NAME=value` for the environment of the command.
fn env_word(name: &str, value: &str) -> String {
    let valid = name
        .chars()
        .next()
        .is_some_and(|c| c.is_ascii_alphabetic() || c == '_')
        && name.chars().all(|c| c.is_ascii_alphanumeric() || c == '_');
    match valid {
        true => format!("{name}={}", shell_word(value)),
        false => shell_word(&format!("{name}={value}")),
    }
}

/// The command as a person copies it into a shell: the variables it adds, then
/// the program and its arguments.
fn render_text(launch: &Launch) -> String {
    let mut words: Vec<String> = launch
        .env
        .iter()
        .map(|(name, value)| env_word(name, value))
        .collect();
    words.extend(launch.command.iter().map(|word| shell_word(word)));
    format!("{}\n", words.join(" "))
}

fn render_json(launch: &Launch) -> String {
    let document = json!({
        "command": launch.command,
        "env": launch.env,
        "cwd": launch.cwd,
        "mode": launch.mode.name(),
        "program": launch.program,
        "tool": launch.tool.map(Tool::name),
        "propath": launch.propath,
        "program_at": launch.program_at,
        "parameter_files": launch.parameter_files,
        "warnings": launch.warnings,
    });
    format!("{document}\n")
}

/// Replaces this process with the session, so that the terminal, the signals
/// and the exit code are the session's own.
fn start(launch: &Launch) -> ExitCode {
    let Some((program, args)) = launch.command.split_first() else {
        return fail(&BuildError::Usage(
            "the session command is empty".to_string(),
        ));
    };
    let error = Command::new(program)
        .args(args)
        .envs(&launch.env)
        .current_dir(&launch.cwd)
        .exec();
    fail(&BuildError::Infrastructure(format!(
        "cannot start `{program}`: {error}"
    )))
}

pub fn run(options: Options<'_>) -> ExitCode {
    let Options {
        root,
        config_overlay,
        mode,
        tool,
        print_command,
        json,
        program,
    } = options;
    let workspace = match BuildWorkspace::open_with(root, overlay(config_overlay).as_ref()) {
        Ok(workspace) => workspace,
        Err(error) => return fail(&error),
    };
    let target = match tool {
        Some(name) => match Tool::parse(name) {
            Some(tool) => Target::Tool(tool),
            None => return fail(&BuildError::Usage(format!("unknown tool `{name}`"))),
        },
        None => Target::Program(program),
    };
    let mode = match parse_mode(mode) {
        Ok(mode) => mode,
        Err(error) => return fail(&error),
    };
    let environment = Environment::from_process();
    let request = Request {
        target,
        mode,
        environment: &environment,
    };
    let launch = match resolve(&workspace, &request) {
        Ok(launch) => launch,
        Err(error) => return fail(&error),
    };
    for warning in &launch.warnings {
        eprintln!("warning: {warning}");
    }
    if !print_command {
        return start(&launch);
    }
    let text = match json {
        true => render_json(&launch),
        false => render_text(&launch),
    };
    print!("{text}");
    ExitCode::SUCCESS
}
