//! The OpenEdge tools that a session can open.

use std::collections::BTreeMap;

use oxabl_workspace::RunMode;

use super::platform::Platform;
use super::{BuildWorkspace, Launch, Request};
use crate::error::BuildError;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Tool {
    Dictionary,
    Editor,
    Proenv,
    AppBuilder,
}

impl Tool {
    pub const ALL: [Tool; 4] = [
        Tool::Dictionary,
        Tool::Editor,
        Tool::Proenv,
        Tool::AppBuilder,
    ];

    pub fn name(self) -> &'static str {
        match self {
            Tool::Dictionary => "dictionary",
            Tool::Editor => "editor",
            Tool::Proenv => "proenv",
            Tool::AppBuilder => "appbuilder",
        }
    }

    pub fn parse(name: &str) -> Option<Tool> {
        Tool::ALL.into_iter().find(|tool| tool.name() == name)
    }
}

/// The procedure that starts the tool, and the kind of session it needs. On
/// Windows the Data Dictionary and the Procedure Editor are the graphical
/// tools of `prowin.exe`; elsewhere they are the character ones. The
/// AppBuilder is graphical, so it needs Windows.
pub fn program(tool: Tool, platform: Platform) -> Result<(&'static str, RunMode), BuildError> {
    let screen = match platform {
        Platform::Windows => RunMode::Gui,
        Platform::Unix => RunMode::Character,
    };
    match tool {
        Tool::Dictionary => Ok(("_dict.p", screen)),
        Tool::Editor => Ok(("_edit.p", screen)),
        Tool::AppBuilder => match platform {
            Platform::Windows => Ok(("_ab.p", RunMode::Gui)),
            Platform::Unix => Err(BuildError::Usage(
                "AppBuilder requires Windows: it is a graphical tool. The character tools are `--tool dictionary`, `--tool editor` and `--tool proenv`".to_string(),
            )),
        },
        Tool::Proenv => Err(BuildError::Usage("ProEnv is not a procedure".to_string())),
    }
}

/// The command that opens ProEnv: the shell script of the installation on
/// Unix, the batch file in a new `cmd.exe` that stays open on Windows.
fn proenv_command(dlc: &std::path::Path, platform: Platform) -> Vec<String> {
    let bin = dlc.join("bin");
    match platform {
        Platform::Unix => vec![bin.join("proenv").to_string_lossy().into_owned()],
        Platform::Windows => vec![
            "cmd.exe".to_string(),
            "/k".to_string(),
            bin.join("proenv.bat").to_string_lossy().into_owned(),
        ],
    }
}

/// The launch of a tool that is no procedure (ProEnv: the shell script or
/// batch file of the installation), or `None` for a tool that a session
/// starts with `-p`.
pub fn standalone(
    tool: Tool,
    request: &Request<'_>,
    workspace: &BuildWorkspace,
    env: &BTreeMap<String, String>,
) -> Result<Option<Launch>, BuildError> {
    if tool != Tool::Proenv {
        return Ok(None);
    }
    let dlc = request.environment.dlc.as_ref().ok_or_else(|| {
        BuildError::Infrastructure(
            "OpenEdge was not found: ProEnv comes with the installation and DLC is not set. Set DLC to the installation directory.".to_string(),
        )
    })?;
    let platform = request.environment.platform;
    let mut command = proenv_command(dlc, platform);
    let mut env = env.clone();
    env.insert("DLC".to_string(), dlc.to_string_lossy().into_owned());
    // `cmd.exe` is part of Windows. The file that must be there is the batch
    // file, which is the last word.
    let checked = command.len() - 1;
    super::install::check_word(
        &mut command,
        checked,
        &env,
        request.environment,
        &workspace.settings.root,
    )?;
    Ok(Some(Launch {
        command,
        env,
        cwd: workspace.settings.root.clone(),
        mode: RunMode::Character,
        program: None,
        tool: Some(Tool::Proenv),
        propath: Vec::new(),
        program_at: Vec::new(),
        parameter_files: Vec::new(),
        warnings: Vec::new(),
    }))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_tool_names_round_trip() {
        for tool in Tool::ALL {
            assert_eq!(Tool::parse(tool.name()), Some(tool));
        }
        assert_eq!(Tool::parse("appbuilder"), Some(Tool::AppBuilder));
    }

    #[test]
    fn on_windows_the_dictionary_and_the_editor_are_graphical() {
        assert_eq!(
            program(Tool::Dictionary, Platform::Windows).unwrap(),
            ("_dict.p", RunMode::Gui)
        );
        assert_eq!(
            program(Tool::Editor, Platform::Windows).unwrap(),
            ("_edit.p", RunMode::Gui)
        );
    }

    #[test]
    fn on_unix_the_dictionary_and_the_editor_stay_character_tools() {
        assert_eq!(
            program(Tool::Dictionary, Platform::Unix).unwrap(),
            ("_dict.p", RunMode::Character)
        );
        assert_eq!(
            program(Tool::Editor, Platform::Unix).unwrap(),
            ("_edit.p", RunMode::Character)
        );
    }

    #[test]
    fn the_appbuilder_runs_in_the_graphical_client_and_needs_windows() {
        assert_eq!(
            program(Tool::AppBuilder, Platform::Windows).unwrap(),
            ("_ab.p", RunMode::Gui)
        );
        let refused = program(Tool::AppBuilder, Platform::Unix).unwrap_err();
        assert!(matches!(refused, BuildError::Usage(_)));
        assert!(refused.to_string().contains("AppBuilder requires Windows"));
    }

    #[test]
    fn proenv_is_a_script_on_unix_and_a_batch_file_in_cmd_on_windows() {
        let dlc = std::path::Path::new("dlc");
        assert_eq!(
            proenv_command(dlc, Platform::Unix),
            [dlc.join("bin").join("proenv").to_string_lossy()]
        );
        assert_eq!(
            proenv_command(dlc, Platform::Windows),
            [
                "cmd.exe".to_string(),
                "/k".to_string(),
                dlc.join("bin")
                    .join("proenv.bat")
                    .to_string_lossy()
                    .into_owned()
            ]
        );
    }
}
