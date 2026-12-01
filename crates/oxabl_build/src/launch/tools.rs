//! The OpenEdge tools that a session can open.

use std::collections::BTreeMap;

use oxabl_workspace::RunMode;

use super::{BuildWorkspace, Launch, Platform, Request};
use crate::error::BuildError;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Tool {
    Dictionary,
    Editor,
    AppBuilder,
    Proenv,
}

impl Tool {
    pub const ALL: [Tool; 4] = [
        Tool::Dictionary,
        Tool::Editor,
        Tool::AppBuilder,
        Tool::Proenv,
    ];

    pub fn name(self) -> &'static str {
        match self {
            Tool::Dictionary => "dictionary",
            Tool::Editor => "editor",
            Tool::AppBuilder => "appbuilder",
            Tool::Proenv => "proenv",
        }
    }

    pub fn parse(name: &str) -> Option<Tool> {
        Tool::ALL.into_iter().find(|tool| tool.name() == name)
    }

    fn title(self) -> &'static str {
        match self {
            Tool::Dictionary => "the Data Dictionary",
            Tool::Editor => "the Procedure Editor",
            Tool::AppBuilder => "the AppBuilder",
            Tool::Proenv => "ProEnv",
        }
    }
}

/// The procedure that starts the tool, and the kind of session it needs. A
/// tool that this platform does not have is an error that says so.
pub fn program(tool: Tool, platform: Platform) -> Result<(&'static str, RunMode), BuildError> {
    match (tool, platform) {
        (Tool::Dictionary, Platform::Unix) => Ok(("_dict.p", RunMode::Character)),
        (Tool::Editor, Platform::Unix) => Ok(("_edit.p", RunMode::Character)),
        (Tool::Dictionary, Platform::Windows) => Ok(("_dict.p", RunMode::Gui)),
        (Tool::Editor, Platform::Windows) => Ok(("_edit.p", RunMode::Gui)),
        (Tool::AppBuilder, Platform::Windows) => Ok(("_ab.p", RunMode::Gui)),
        (Tool::AppBuilder, Platform::Unix) => Err(BuildError::Usage(format!(
            "cannot open {} here: it is a graphical tool, and this platform has the character client only",
            tool.title()
        ))),
        (Tool::Proenv, _) => Err(BuildError::Usage("ProEnv is not a procedure".to_string())),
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
    let script = dlc
        .join(match request.platform {
            Platform::Unix => "bin/proenv",
            Platform::Windows => "bin/proenv.bat",
        })
        .to_string_lossy()
        .into_owned();
    let command = match request.platform {
        Platform::Unix => vec![script],
        Platform::Windows => vec!["cmd".to_string(), "/k".to_string(), script],
    };
    let mut env = env.clone();
    env.insert("DLC".to_string(), dlc.to_string_lossy().into_owned());
    super::install::check(
        &command,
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
    }))
}
